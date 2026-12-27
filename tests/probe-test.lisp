(in-package #:ui-backend-tui/tests)

;;; The gallery probes (brief: "Probes", as U2 did for the webview backend):
;;; every program of ui-protocol/gallery, driven by its agent script on the
;;; terminal backend and on the headless backend; after the first batch and
;;; after every step the terminal backend's native tree, the commit number and
;;; the agent tree equal the headless ones. Nodes with no terminal form take
;;; USE-PLACEHOLDER on both.

(defun advance (run seconds)
  "Let SECONDS pass on RUN's virtual clock, each due timer and its batch in
order: what the headless UI-ADVANCE does, through BACKEND-WAIT."
  (let* ((backend (ui:ui-run-backend run))
         (target (+ (ui:backend-clock backend) seconds)))
    (loop while (ui:backend-wait backend run (- target (ui:backend-clock backend)))
          do (ui:ui-run-step run))))

(defun script-step (run step headless-p)
  "One step of a gallery agent script on RUN."
  (destructuring-bind (op &rest arguments) step
    (ecase op
      (:act
       (destructuring-bind (key-path action &optional (value nil value-p)) arguments
         ;; a script may act on a node that is disabled at that point: skipped,
         ;; on both backends
         (handler-bind ((ui:ui-not-actionable
                          (lambda (c) (invoke-restart (find-restart 'ui:skip-action c)))))
           (if value-p
               (ui:ui-act key-path action :value value :run run)
               (ui:ui-act key-path action :run run)))))
      (:fire
       ;; an event no agent action covers: dispatched as a backend does
       (destructuring-bind (key-path event &rest payload) arguments
         (apply #'ui:ui-dispatch run (if key-path (ui:ui-handle run key-path) 0) event payload)
         (ui:ui-run-step run)))
      (:advance
       (if headless-p
           (headless:ui-advance run (first arguments))
           (advance run (first arguments)))))))

(defun same-state-p (run reference)
  (and (equal (uit:ui-tui-snapshot run) (headless:ui-snapshot reference))
       (eql (ui:ui-run-commit run) (ui:ui-run-commit reference))
       (equal (ui:ui-tree-text (ui:ui-tree :run run))
              (ui:ui-tree-text (ui:ui-tree :run reference)))))

(defun gallery-check-p (run check)
  "CHECK of GALLERY-CHECKS against the terminal backend's own tree."
  (labels ((find-node (nodes key-path)
             (let ((node (find (first key-path) nodes :key #'second :test #'equal)))
               (cond ((null node) nil)
                     ((rest key-path) (find-node (fourth node) (rest key-path)))
                     (t node)))))
    (let ((snapshot (uit:ui-tui-snapshot run)))
      (destructuring-bind (kind &rest arguments) check
        (ecase kind
          (:prop (destructuring-bind (key-path prop value) arguments
                   (let ((node (find-node snapshot key-path)))
                     (and node (equal (cdr (assoc prop (third node))) value)))))
          (:children (destructuring-bind (key-path keys) arguments
                       (let ((node (find-node snapshot key-path)))
                         (and node (equal (mapcar #'second (fourth node)) keys)))))
          (:absent (null (find-node snapshot (first arguments))))
          (:quit-p (eq (not (ui:ui-run-live-p run)) (first arguments))))))))

(defun shown-strings-p (run checks)
  "Every :STRING or :LABEL a check names, of a node that has a rectangle on
the screen, is on the screen."
  (let ((rows (length (screen run))))
    (every (lambda (check)
             (or (not (eq (first check) :prop))
                 (destructuring-bind (key-path prop value) (rest check)
                   (let ((rect (uit:ui-tui-rect run key-path)))
                     (or (not (member prop '(:string :label)))
                         (null rect)
                         (not (< -1 (second rect) rows))
                         (shows-p run value))))))
           checks)))

(deftest gallery-probes
  (let ((programs 0)
        (programs-ok 0)
        (commits 0)
        (commits-ok 0)
        (names (append (gallery:gallery-names) '(:vocabulary :selection))))
    (ok (>= (length names) 7) "the gallery has at least the seven programs of ui-protocol 0.4.0")
    (dolist (name names)
         (incf programs)
         (testing (format nil "gallery program ~(~A~)" name)
           (call-with-placeholders
            (lambda
                ()
              (let* ((run (start (gallery:gallery-program name) :cols 100 :rows 40
                                                                :agent-access :act))
                     (reference (headless:make-headless-ui
                                 (gallery:gallery-program name)
                                 :agent-access :act
                                 :backend (make-instance 'headless:headless-backend
                                                         :refuse '(ui:chart ui:drawing-view))))
                     (all-same t))
                (flet ((compare (what)
                         (incf commits)
                         (let ((same (same-state-p run reference)))
                           (if same (incf commits-ok) (setf all-same nil))
                           (ok same what))))
                  (compare "after the first batch")
                  (loop for step in (gallery:gallery-agent-script name)
                   for i from 1
                   do (script-step run step nil)
                   (script-step reference step t)
                   (compare (format nil "after step ~D ~S" i step))))
                (let ((checks (gallery:gallery-checks name)))
                  (ok (every (lambda (check) (gallery-check-p run check)) checks)
                      "the gallery's own checks hold on the terminal backend's tree")
                  (ok (shown-strings-p run checks) "and what they name is on the screen"))
                (ok (= (length (screen run)) 40) "the screen draws")
                (when all-same (incf programs-ok)))))))
    (format t "~&gallery probes: ~D of ~D programs, ~D of ~D commits equal the headless snapshot~%"
            programs-ok programs commits-ok commits)
    (ok (= programs-ok programs))
    (ok (= commits-ok commits))))

(deftest gallery-on-a-small-screen
  ;; nothing in the layout may depend on room: 20 x 6 still draws every program
  (call-with-placeholders
   (lambda ()
     (dolist (name (append (gallery:gallery-names) '(:vocabulary :selection)))
       (let ((run (start (gallery:gallery-program name) :cols 20 :rows 6 :agent-access :act)))
         (dolist (step (gallery:gallery-agent-script name))
           (script-step run step nil))
         (ok (= (length (screen run)) 6) (format nil "~(~A~) on 20 x 6" name))
         (ok (every (lambda (row) (<= (length row) 20)) (screen run))))))))

(deftest every-key-everywhere
  ;; each key on each node that takes the focus, a press on each cell of a grid
  (dolist (name '(:vocabulary :selection))
    (dolist (size '((60 24) (18 7) (2 2)))
      (destructuring-bind (cols rows) size
        (let* ((run (start (gallery:gallery-program name) :cols cols :rows rows))
               (steady t))
          (flet ((look ()
                   (unless (and (= (length (screen run)) rows)
                                (member (uit:ui-tui-focus run)
                                        (cons nil (uit:ui-tui-focus-order run))
                                        :test #'equal))
                     (setf steady nil))))
            (loop repeat (length (uit:ui-tui-focus-order run))
                  do (dolist (key '(:arrow-down :arrow-right :end :home :arrow-left :arrow-up
                                    :page-down :page-up :f8 :escape :escape :enter :escape))
                       (press run key)
                       (look))
                     (press run :space :text " ")
                     (press run :arrow-down :modifiers '(:shift))
                     (press run :a :modifiers '(:ctrl))
                     (press run :tab)
                     (look))
            (loop for y from 0 below rows by 2
                  do (loop for x from 0 below cols by 3
                           do (dolist (button '(:left :right :left :wheel-down :wheel-up))
                                (click run x y button))
                              (look))))
          (ok steady (format nil "~(~A~) on ~D x ~D" name cols rows)))))))
