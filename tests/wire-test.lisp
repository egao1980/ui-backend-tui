(in-package #:ui-backend-tui/tests)

;;; Two terminals on one run: the first is the display of a hosted run, the
;;; second a UI-TUI-VIEW at the other end of a wire. Both loops are real, on
;;; in-memory terminals.

(defclass shared-desk ()
  ((last-model :initform '() :accessor last-model))
  (:documentation "Fields two people fill in."))

(defmethod ui:ui-init ((program shared-desk))
  (list :name "" :word "" :presses 0))

(defmethod ui:ui-update ((program shared-desk) model message)
  (let ((model (copy-list model)))
    (case message
      (:stop)
      (:press (incf (getf model :presses)))
      (t (setf (getf model (first message)) (second message))))
    (setf (last-model program) model)
    (if (eq message :stop)
        (values model :quit)
        model)))

(defun desk-window (model title)
  (ui:window
   (list (ui:heading title :key "title")
         (ui:text-input "name" :key "name" :label "Name" :value (getf model :name)
                               :on-change '(:name))
         (ui:text-input "word" :key "word" :label "Word" :value (getf model :word)
                               :on-change '(:word) :a11y '(:secret t))
         (ui:button "Press" :key "press" :on-click :press)
         (ui:text (format nil "~a pressed ~d" (getf model :name) (getf model :presses))
                  :key "told"))
   :key "main" :title "Desk"))

(defmethod ui:ui-view ((program shared-desk) model)
  (desk-window model "Everyone"))

(defclass classed-desk (shared-desk) ())

(defmethod ui:ui-view-classes ((program classed-desk)) '(:text))

(defmethod ui:ui-view-as ((program classed-desk) model (class (eql :text)))
  (desk-window model "Terminals"))

(defstruct second-terminal tui view program endpoint)

(defun attach-terminal (endpoint &key (cols 40) (rows 10) back)
  "Another terminal on the run of ENDPOINT; BACK: a UI-TUI-VIEW that comes back."
  (multiple-value-bind (ours theirs) (wire:make-memory-channel-pair)
    (wire:wire-serve (wire:wire-accept endpoint ours))
    (when back
      (setf (uitw:ui-tui-view-channel back) theirs))
    (let ((program (or back (uitw:make-ui-tui-view (wire:make-wire-view :class :text :reports t)
                                                   theirs))))
      (make-second-terminal
       :view (uitw:ui-tui-view-wire-view program) :program program :endpoint endpoint
       :tui (tt:make-headless-tui program :cols cols :rows rows :mouse t
                                          :terminal-backend
                                  (make-instance 'terminal-backend-lisp:lisp-backend))))))

(defun call-with-two (thunk &rest options &key (program (make-instance 'shared-desk))
                      &allow-other-keys)
  "Call THUNK with the first tui, the SECOND-TERMINAL and the run."
  (let ((options (loop for (k v) on options by #'cddr
                       unless (eq k :program) append (list k v))))
    (apply #'call-with-hosted program
           (lambda (first host)
             (wait-until (lambda () (uit:ui-tui-program-run host)))
             (let* ((run (uit:ui-tui-program-run host))
                    (second (attach-terminal (wire:make-wire-endpoint run))))
               (unwind-protect (funcall thunk first second run)
                 (tt:tui-stop (second-terminal-tui second) :timeout 5))))
           :audience-rules (ui:ui-audience-rules :echo :per-view)
           options)))

(defmacro with-two ((first second run &rest options) &body body)
  `(call-with-two (lambda (,first ,second ,run)
                    (declare (ignorable ,first ,run))
                    (let ((,second (second-terminal-tui ,second)))
                      (declare (ignorable ,second))
                      ,@body))
                  ,@options))

(defun same-screen (first second)
  (wait-until (lambda () (equal (tt:tui-screen first) (tt:tui-screen second))) +patience+))

(deftest two-terminals-on-one-run
  (with-two (first second run)
    (ok (on-screen first "pressed 0"))
    (ok (on-screen second "pressed 0"))
    (ok (same-screen first second))
    (testing "what one types the other shows"
      (tt:tui-type first "Zoé")
      (ok (on-screen second "Name: Zoé"))
      (ok (on-screen second "Zoé pressed 0")))
    (testing "and the other way round"
      (tt:tui-type second " 机")
      (ok (on-screen first "Name: Zoé 机"))
      (ok (on-screen first "Zoé 机 pressed 0")))
    (testing "each has its own focus"
      (tt:tui-press second :tab)
      (tt:tui-press second :tab)
      (tt:tui-press second :enter)
      (ok (on-screen first "pressed 1"))
      (ok (on-screen second "pressed 1"))
      (tt:tui-type first "!")
      (ok (on-screen second "Name: Zoé 机!")))
    (testing "and its own size"
      (tt:tui-resize second 60 20)
      (tt:tui-type first "?")
      (ok (on-screen second "Name: Zoé 机!?"))
      (ok (= (length (tt:tui-screen first)) 10)))))

(deftest the-caret-while-another-types
  (with-two (first second run)
    (tt:tui-type first "abcd")
    (ok (on-screen second "Name: abcd"))
    ;; the caret of the second goes between b and c, of the first to the front
    (tt:tui-press second :end)
    (tt:tui-press second :arrow-left)
    (tt:tui-press second :arrow-left)
    (tt:tui-press first :home)
    (tt:tui-type first "XY")
    (ok (on-screen second "Name: XYabcd"))
    (tt:tui-type second "-")
    (ok (on-screen first "Name: XYab-cd") "what comes before the caret moves it")
    (tt:tui-press first :end)
    (tt:tui-type first "Z")
    (ok (on-screen second "Name: XYab-cdZ"))
    (tt:tui-type second "+")
    (ok (on-screen first "Name: XYab-+cdZ") "what comes after it does not")))

(deftest a-secret-between-two-terminals
  (let ((program (make-instance 'shared-desk)))
    (flet ((run-has-p (word)
             (wait-until (lambda () (equal (getf (last-model program) :word) word)) +patience+)))
      (with-two (first second run :program program)
        (ok (on-screen second "Word:"))
        (tt:tui-press first :tab)
        (tt:tui-type first "hunter2")
        (ok (run-has-p "hunter2"))
        (tt:tui-press second :tab)
        (tt:tui-type second "open")
        (ok (run-has-p "open"))
        (tt:tui-press first :tab)
        (tt:tui-press first :enter)
        (ok (on-screen second "pressed 1"))
        (dolist (screen (list (tt:tui-screen first) (tt:tui-screen second)))
          (ok (notany (lambda (row) (or (search "hunter2" row) (search "open" row))) screen)))
        (ok (on-screen second
                       (format nil "Word: ~a" (make-string 4 :initial-element #\•))))))))

(deftest a-view-class-for-terminals
  (with-two (first second run :program (make-instance 'classed-desk))
    (ok (on-screen first "Everyone"))
    (ok (on-screen second "Terminals"))
    (tt:tui-type second "Bo")
    (ok (on-screen first "Name: Bo")))
  (testing "the display may be of that class"
    (let ((run (start (make-instance 'classed-desk) :view-class :text)))
      (ok (shows-p run "Terminals"))
      (ok (not (shows-p run "Everyone")))
      (ui:ui-stop run)
      (ui:ui-run-step run))))

(deftest a-view-that-may-only-read
  (with-two (first second run :view-access :read)
    (tt:tui-type first "Ada")
    (ok (on-screen second "Name: Ada"))
    (tt:tui-type second "xyz")
    (flet ((name-row (tui)
             (find "Name:" (tt:tui-screen tui) :test #'search)))
      (ok (wait-until (lambda () (equal (name-row second) "Name: Ada")) +patience+)
          "the field shows what the run has")
      (ok (equal (name-row first) "Name: Ada")))))

(deftest how-a-second-terminal-ends
  (testing "the run ends"
    (call-with-two
     (lambda (first second run)
       (declare (ignore first))
       (ok (on-screen (second-terminal-tui second) "pressed 0"))
       (ui:ui-send :stop run)
       (ok (loop-ended-p (second-terminal-tui second)))
       (ok (eq (wire:wire-view-link (second-terminal-view second)) :detached)))))
  (testing "the user leaves"
    (call-with-two
     (lambda (first second run)
       (ok (on-screen (second-terminal-tui second) "pressed 0"))
       (tt:tui-press (second-terminal-tui second) :q :modifiers '(:ctrl))
       (ok (loop-ended-p (second-terminal-tui second)))
       (ok (eq (wire:wire-view-link (second-terminal-view second)) :detached))
       (tt:tui-type first "on")
       (ok (on-screen first "Name: on"))
       (ok (wait-until (lambda () (null (ui:ui-call (lambda () (ui:ui-views run)) :run run :wait t)))
                       +patience+)
           "the run has no view left"))))
  (testing "the channel goes and the view comes back"
    (call-with-two
     (lambda (first second run)
       (declare (ignore run))
       (let ((view (second-terminal-view second))
             (endpoint (second-terminal-endpoint second)))
         (ok (on-screen (second-terminal-tui second) "pressed 0"))
         (wire:wire-connection-close (first (wire:wire-endpoint-connections endpoint)))
         (ok (loop-ended-p (second-terminal-tui second)))
         (ok (eq (wire:wire-view-link view) :away))
         (tt:tui-type first "later")
         (ok (on-screen first "Name: later"))
         (let* ((program (second-terminal-program second))
                (back (attach-terminal endpoint :back program)))
           (ok (signals (uitw:make-ui-tui-view view (uitw:ui-tui-view-channel program)) 'ui:ui-error)
               "only the program that has the tree goes on")
           (unwind-protect
                (progn
                  (ok (on-screen (second-terminal-tui back) "Name: later"))
                  (tt:tui-type (second-terminal-tui back) "!")
                  (ok (on-screen first "Name: later!")))
             (tt:tui-stop (second-terminal-tui back) :timeout 5))))))))

(deftest the-gallery-on-a-second-terminal
  (dolist (name '(:counter :form :todo :browser :windows :vocabulary :selection))
    (let* ((run (start (gallery:gallery-program name) :cols 100 :rows 40))
           (expected (screen run)))
      (ui:ui-stop run)
      (ui:ui-run-step run)
      (call-with-hosted
       (gallery:gallery-program name)
       (lambda (first host)
         (declare (ignore first))
         (wait-until (lambda () (uit:ui-tui-program-run host)))
         (let* ((second (attach-terminal
                         (wire:make-wire-endpoint (uit:ui-tui-program-run host))
                         :cols 100 :rows 40))
                (tui (second-terminal-tui second)))
           (unwind-protect
                (progn
                  (wait-until (lambda () (equal expected (tt:tui-screen tui))) +patience+)
                  (ok (equal expected (tt:tui-screen tui)) (string-downcase name)))
             (tt:tui-stop tui :timeout 5))))
       :cols 100 :rows 40))))
