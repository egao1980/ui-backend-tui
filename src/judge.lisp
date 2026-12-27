(in-package #:ui-backend-tui)

;;; The judgement: the mirror as facts, the rules' answers, the focus.
;;;
;;; The rules were compiled once (MAKE-UI-TUI-BACKEND). A judgement copies that
;;; program with the facts of the mirror (LOGIC:COPY-PROGRAM) and reads what
;;; the rules derive; it is cached until the mirror or the native state
;;; changes (INVALIDATE). A message is judged on the same copy, its own facts
;;; and the focus given as assumptions (LOGIC:QUERY :ASSUME). Nothing here
;;; decides what is on top, hidden, disabled, focusable or bound to a key.

(defstruct scene
  program           ; the rules with the mirror's facts
  window            ; the handle of the window on screen, or NIL
  top               ; the handle of the surface on top, or NIL
  (ranks '())       ; every surface: (handle . rank)
  (order '())       ; the handles that take the focus, in Tab order
  hidden off        ; hash sets of handles
  modal)            ; true when the surface on top is modal

(defun windows (backend)
  "The windows of the run, in tree order."
  (remove :window (child-natives backend (native backend 0))
          :key #'kind-of :test-not #'eq))

(defun current-window (backend)
  "The window on screen: the one that was, while it is mounted; else the first."
  (let ((windows (windows backend)))
    (or (find (b-window backend) windows :key #'native-handle)
        (first windows))))

(defun shortcut-chord (native)
  "The chord of NATIVE's :SHORTCUT prop, or NIL."
  (let ((shortcut (prop native :shortcut)))
    (and (stringp shortcut) (asked-chord shortcut))))

(defun sibling-of-key (backend native key)
  "The sibling of NATIVE with KEY, or NIL."
  (let ((parent (parent-native backend native)))
    (and key parent
         (find-if (lambda (sibling)
                    (and (not (eq sibling native))
                         (equal key (node-key (b-run backend) (native-handle sibling)))))
                  (child-natives backend parent)))))

(defun mode (native)
  "The mode of NATIVE that changes what its keys do, or NIL."
  (case (kind-of native)
    ((:listbox :tree :table)
     (and (member (prop native :selection-mode) '(:single :multiple)) :selecting))
    (:combobox (and (state native :list) :listing))))

(defun dismissal (native)
  "The :DISMISS of a popover or a dialog, its default filled in."
  (case (kind-of native)
    (:popover (prop native :dismiss :any))
    (:dialog (prop native :dismiss :request))))

(defun mirror-facts (backend window)
  "The facts of the mirror (src/rules.lisp, \"Facts the backend gives\"), but
the focus and the message."
  (let ((facts '())
        (position -1))
    (flet ((fact (&rest fact) (push fact facts)))
      (map-tree (lambda (native)
                  (let ((handle (native-handle native))
                        (chord (shortcut-chord native))
                        (mode (mode native)))
                    (fact :node handle (kind-of native))
                    (fact :child (native-parent native) handle)
                    (fact :position handle (incf position))
                    (when (prop native :enabled t) (fact :enabled handle))
                    (when (prop native :visible t) (fact :visible handle))
                    (when (prop native :read-only) (fact :read-only handle))
                    (when (or (prop native :open) (prop native :expanded))
                      (fact :expanded handle))
                    (when (state native :open) (fact :open handle))
                    (when chord (fact :shortcut handle chord))
                    (when mode (fact :mode handle mode))
                    (case (dismissal native)
                      (:any (fact :light handle))
                      (:none (fact :firm handle)))
                    (when (eq (kind-of native) :popover)
                      (let ((anchor (sibling-of-key backend native (prop native :anchor))))
                        (when anchor (fact :anchor handle (native-handle anchor)))))))
                backend)
      (when window (fact :current (native-handle window)))
      (dolist (entry (b-shortcuts backend))
        (fact :subscribed (car entry))))
    (nreverse facts)))

(defun answers (program pattern variable)
  "The values of VARIABLE in the answers to PATTERN, in logic-protocol's order."
  (mapcar (lambda (answer) (cdr (assoc variable answer)))
          (logic:query program pattern)))

(defun handle-set (handles)
  (let ((table (make-hash-table)))
    (dolist (handle handles table)
      (setf (gethash handle table) t))))

(defun scene (backend)
  "The judgement of the rules on the mirror as it is now."
  (or (b-scene backend)
      (let* ((window (current-window backend))
             (program (logic:copy-program (b-program backend)
                                          :facts (mirror-facts backend window)))
             (order (sort (copy-list (logic:query program '(:focus-order ?n ?h)))
                          #'< :key (lambda (answer) (cdr (assoc '?n answer)))))
             (scene (make-scene
                     :program program
                     :window (and window (native-handle window))
                     :top (first (answers program '(:top ?h) '?h))
                     :ranks (mapcar (lambda (answer)
                                      (cons (cdr (assoc '?h answer)) (cdr (assoc '?r answer))))
                                    (logic:query program '(:surface ?h ?r)))
                     :order (mapcar (lambda (answer) (cdr (assoc '?h answer))) order)
                     :hidden (handle-set (answers program '(:hidden ?h) '?h))
                     :off (handle-set (answers program '(:off ?h) '?h))
                     :modal (and (logic:query program '(:modal ?x)) t))))
        (setf (b-window backend) (scene-window scene)
              (b-scene backend) scene)
        (settle-focus backend scene)
        scene)))

(defun shown-window (backend)
  "The handle of the window on screen, or NIL."
  (scene-window (scene backend)))

(defun top-surface (backend)
  "The handle of the surface on top, or NIL."
  (scene-top (scene backend)))

(defun focus-order (backend)
  "The handles that take the focus now, in Tab order."
  (scene-order (scene backend)))

(defun hidden-p (backend native)
  (values (gethash (native-handle native) (scene-hidden (scene backend)))))

(defun off-p (backend native)
  (values (gethash (native-handle native) (scene-off (scene backend)))))

(defun focused-p (backend native)
  (eql (native-handle native) (b-focus backend)))

;;; ---- the focus ----

(defun set-focus (backend handle &key reveal)
  "HANDLE has the focus. REVEAL: the next layout scrolls it into view."
  (unless (eql handle (b-focus backend))
    (let ((before (and (b-focus backend) (native backend (b-focus backend)))))
      ;; the list of a combobox closes when the focus leaves it
      (when (and before (state before :list))
        (setf (state before :list) nil
              (b-scene backend) nil)))
    (setf (b-focus backend) handle
          (b-frame backend) nil))
  (when reveal
    (setf (b-reveal backend) t
          (b-frame backend) nil)))

(defun popover-focus (backend scene focus)
  "The focus after the popovers that went up and came down since the last
judgement, FOCUS before: into one that went up, back when it is gone."
  (let ((up '())
        (order (scene-order scene)))
    (map-tree (lambda (native)
                (when (and (eq (kind-of native) :popover)
                           (not (gethash (native-handle native) (scene-hidden scene))))
                  (push native up)))
              backend)
    (dolist (entry (b-popovers backend))
      (unless (or (find (car entry) up :key #'native-handle)
                  (member focus order))
        (setf focus (cdr entry))))
    (setf (b-popovers backend)
          (loop for native in (nreverse up)
                for handle = (native-handle native)
                for first = (find-if (lambda (handle)
                                       (member native (ancestors backend (native backend handle))))
                                     order)
                collect (or (assoc handle (b-popovers backend))
                            (prog1 (cons handle focus)
                              (when first
                                (setf focus first
                                      (b-reveal backend) t))))))
    focus))

(defun settle-focus (backend scene)
  "Brief, \"Focus\": the focus stays while it is in the order; a surface that
went on top takes the first of the order, and the surface under it gets back
what it had when it is on top again."
  (let ((top (scene-top scene))
        (focus (b-focus backend))
        (memory (b-focus-memory backend)))
    (unless (eql top (b-last-top backend))
      (when (b-last-top backend)
        (setf memory (acons (b-last-top backend) focus
                            (remove (b-last-top backend) memory :key #'car))))
      (setf focus (cdr (assoc top memory))
            (b-last-top backend) top))
    ;; only a surface that is still there keeps what it had
    (setf (b-focus-memory backend)
          (remove-if-not (lambda (entry) (assoc (car entry) (scene-ranks scene)))
                         memory))
    (setf focus (popover-focus backend scene focus))
    (unless (member focus (scene-order scene))
      (setf focus (first (scene-order scene))))
    (set-focus backend focus)))

;;; ---- the question on the screen ----
;;;
;;; In a loop a key may have been typed before the alert that takes it was drawn: for
;;; the question before it, or while the program was busy. A frame that shows an alert
;;; for the first time sends a message to its own loop. The loop hands over what the
;;; terminal has sent by then first, so what comes before that message is no answer.
;;; Without a loop there is no frame to wait for.

(defstruct (drawn-message (:include tui:message))
  "Sent to the loop by NOTE-DRAWN.")

(defun question (backend)
  "The alert on top, a NATIVE, or NIL."
  (let* ((handle (top-surface backend))
         (native (and handle (native backend handle))))
    (and native (eq (kind-of native) :alert) native)))

(defun unread-question-p (backend)
  "True while the person at the terminal cannot have read the alert on top."
  (let ((question (and (b-tui backend) (question backend))))
    (and question
         (not (and (eq question (b-question backend)) (eq (state question :read) t))))))

(defun note-drawn (backend)
  "The screen of BACKEND was drawn in its loop."
  (let ((question (question backend)))
    (unless (and (eq question (b-question backend))
                 (or (null question) (state question :read)))
      (setf (b-question backend) question)
      (when question
        (setf (state question :read) :drawn)
        (tui:tui-send (make-drawn-message) (b-tui backend))))))

(defun note-read (backend)
  (let ((question (b-question backend)))
    (when (and question (state question :read))
      (setf (state question :read) t))))

;;; ---- a message ----

(defun judge (backend facts)
  "The intent of the message whose facts are FACTS: the answer of the lowest
rank, the first in logic-protocol's order among equals -> action, handle; or
NIL when the rules have no answer."
  (let* ((scene (scene backend))
         (focus (b-focus backend))
         (best nil))
    (dolist (answer (logic:query (scene-program scene) '(:intent ?rank ?action ?handle)
                                 :assume (if focus
                                             (cons (list :focus focus) facts)
                                             facts)))
      (when (or (null best)
                (< (cdr (assoc '?rank answer)) (cdr (assoc '?rank best))))
        (setf best answer)))
    (and best
         (values (cdr (assoc '?action best)) (cdr (assoc '?handle best))))))

(defun dismissed (backend facts)
  "The natives that the press whose facts are FACTS closes by being outside."
  (mapcar (lambda (handle) (native backend handle))
          (delete-duplicates
           (mapcar (lambda (answer) (cdr (assoc '?h answer)))
                   (logic:query (scene-program (scene backend)) '(:dismissed ?h)
                                :assume facts)))))
