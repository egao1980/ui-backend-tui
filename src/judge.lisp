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
  "The chord of NATIVE's :SHORTCUT prop as KEY-CHORD writes it, or NIL."
  (let ((shortcut (prop native :shortcut)))
    (and (stringp shortcut)
         (handler-case (canvas:key-chord shortcut)
           (canvas:canvas-error () nil)))))

(defun mirror-facts (backend window)
  "The facts of the mirror (src/rules.lisp, \"Facts the backend gives\"), but
the focus and the message."
  (let ((facts '())
        (position -1))
    (flet ((fact (&rest fact) (push fact facts)))
      (map-tree (lambda (native)
                  (let ((handle (native-handle native)))
                    (fact :node handle (kind-of native))
                    (fact :child (native-parent native) handle)
                    (fact :position handle (incf position))
                    (when (prop native :enabled t) (fact :enabled handle))
                    (when (prop native :visible t) (fact :visible handle))
                    (when (prop native :read-only) (fact :read-only handle))
                    (when (prop native :open) (fact :expanded handle))
                    (when (state native :open) (fact :open handle))
                    (let ((chord (shortcut-chord native)))
                      (when chord (fact :shortcut handle chord)))))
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
    (setf (b-focus backend) handle
          (b-frame backend) nil))
  (when reveal
    (setf (b-reveal backend) t
          (b-frame backend) nil)))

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
    (unless (member focus (scene-order scene))
      (setf focus (first (scene-order scene))))
    (set-focus backend focus)))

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
