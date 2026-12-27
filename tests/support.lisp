(in-package #:ui-backend-tui/tests)

;;; Shared by the test files. Only exported names of every system are used.
;;;
;;; Most tests drive a run with no loop: MAKE-UI-RUN + UI-RUN-START on the
;;; test's own thread, UI-TUI-INPUT + UI-RUN-STEP per message, UI-TUI-SCREEN to
;;; read. No terminal, no bytes, no timing. loop-test.lisp runs real loops on
;;; the in-memory terminal of tui-backend-terminal, each wait bounded.

(defclass fn-program ()
  ((init :initarg :init :initform nil)
   (view :initarg :view)
   (update :initarg :update :initform nil)
   (subscriptions :initarg :subscriptions :initform nil)
   (lock :initform (bt:make-lock "fn-program"))
   (log :initform '()))
  (:documentation "A ui program from functions. VIEW: model -> nodes. UPDATE:
(model message) -> model, or (values model command); NIL keeps the model.
SUBSCRIPTIONS: model -> list. Every message UI-UPDATE gets is logged."))

(defun program-log (program)
  "The messages PROGRAM's UI-UPDATE got, oldest first. Any thread."
  (with-slots (lock log) program
    (bt:with-lock-held (lock) (reverse log))))

(defmethod ui:ui-init ((p fn-program))
  (values (slot-value p 'init) nil))

(defmethod ui:ui-update ((p fn-program) model message)
  (with-slots (lock log update) p
    (bt:with-lock-held (lock) (push message log))
    (if update (funcall update model message) (values model nil))))

(defmethod ui:ui-view ((p fn-program) model)
  (funcall (slot-value p 'view) model))

(defmethod ui:ui-subscriptions ((p fn-program) model)
  (let ((f (slot-value p 'subscriptions)))
    (and f (funcall f model))))

(defun program (view &key init update subscriptions)
  (make-instance 'fn-program :view view :init init :update update
                             :subscriptions subscriptions))

(defun static (&rest nodes)
  "A program whose view is always NODES."
  (program (lambda (model) (declare (ignore model)) nodes)))

(defun window-of (&rest children)
  "A program of one window, key \"main\", title \"T\", with CHILDREN."
  (static (ui:window children :key "main" :title "T")))

(defun set-update (model message)
  "UPDATE for a plist model: (:set KEY VALUE) stores VALUE under KEY."
  (if (and (consp message) (eq (first message) :set))
      (let ((model (copy-list model)))
        (setf (getf model (second message)) (third message))
        model)
      model))

(defun people-table (&rest options)
  "A table of two rows (index 0 Ada 36, index 1 Bob 25); Name is sortable."
  (apply #'ui:table '(("Ada" 36) ("Bob" 25))
         (list (canvas:column "Name" #'first :name "name" :sortable t)
               (canvas:column "Age" #'second :name "age"))
         :key "people" options))

(defun counter ()
  "Count: N and an Inc button. :INC adds one, :STOP quits."
  (program (lambda (n)
             (ui:window (list (ui:text (format nil "Count: ~D" n) :key "count")
                              (ui:button "Inc" :key "inc" :on-click :inc))
                        :key "main" :title "Counter"))
           :init 0
           :update (lambda (n message)
                     (case message
                       (:inc (1+ n))
                       (:stop (values n :quit))
                       (t n)))))

(defun call-with-placeholders (thunk)
  "Run THUNK; every UI-UNSUPPORTED-NODE takes the USE-PLACEHOLDER restart."
  (handler-bind ((ui:ui-unsupported-node
                   (lambda (c) (invoke-restart (find-restart 'ui:use-placeholder c)))))
    (funcall thunk)))

(defun start (program &rest options &key (cols 80) (rows 24) (rules nil rules-p)
              &allow-other-keys)
  "A started run of PROGRAM on a UI-TUI-BACKEND with a virtual clock, on the
calling thread, the first batch run. The other OPTIONS are MAKE-UI-RUN's."
  (let* ((backend (if rules-p
                      (uit:make-ui-tui-backend :cols cols :rows rows :clock :virtual
                                               :rules rules)
                      (uit:make-ui-tui-backend :cols cols :rows rows :clock :virtual)))
         (run (apply #'ui:make-ui-run program backend
                     (loop for (k v) on options by #'cddr
                           unless (member k '(:cols :rows :rules))
                             append (list k v)))))
    (ui:ui-run-start run)
    (ui:ui-run-step run)
    run))

(defun headless-with-caret (&rest options)
  "A headless backend with OPTIONS that, as the terminal backend, says where the
caret of a text field is."
  (apply #'make-instance 'headless:headless-backend
         :capabilities (list* :text-selection t
                              (ui:backend-capabilities
                               (make-instance 'headless:headless-backend)))
         options))

(defun key (key &key text modifiers (action :press))
  (tui:make-key-message :key key :text text :modifiers modifiers :action action))

(defun input (run message)
  "MESSAGE as user input, then the batch -> what UI-TUI-INPUT returned."
  (prog1 (uit:ui-tui-input run message)
    (ui:ui-run-step run)))

(defun press (run key &rest options)
  (input run (apply #'key key options)))

(defun type-text (run string)
  "Each character of STRING as a plain key press -> the events of all of them."
  (loop for ch across string
        append (input run (tui:make-key-message
                           :key (cond ((char= ch #\Space) :space)
                                      ((alpha-char-p ch)
                                       (intern (string (char-upcase ch)) :keyword))
                                      ((digit-char-p ch)
                                       (intern (format nil "DIGIT-~A" ch) :keyword))
                                      (t :unidentified))
                           :text (string ch)
                           :modifiers (if (upper-case-p ch) '(:shift) '())))))

(defun click (run x y &optional (button :left))
  (input run (tui:make-mouse-message :button button :action :press :x x :y y)))

(defun screen (run)
  (uit:ui-tui-screen run))

(defun screen-text (run)
  (format nil "~{~A~%~}" (screen run)))

(defun shows-p (run string)
  "True when STRING is on RUN's screen (within one row)."
  (and (some (lambda (row) (search string row)) (screen run)) t))

(defun find-on-screen (run string)
  "-> (X Y) of the first cell of STRING on RUN's screen, or NIL."
  (loop for row in (screen run)
        for y from 0
        for x = (search string row)
        when x return (list x y)))

(defun row-of (run string)
  "The screen row that holds STRING, or NIL."
  (find-if (lambda (row) (search string row)) (screen run)))

(defun wait-until (predicate &optional (timeout 10))
  "Poll PREDICATE until it is true or TIMEOUT seconds passed -> its value."
  (loop with deadline = (+ (get-internal-real-time)
                           (* timeout internal-time-units-per-second))
        for value = (funcall predicate)
        when value return value
        when (> (get-internal-real-time) deadline) return nil
        do (sleep 0.01)))

(defun call-with-watchdog (seconds thunk)
  "Run THUNK on a thread -> its values, or :TIMEOUT when it has not returned
after SECONDS (the thread is destroyed). An error in THUNK is returned as the
values :ERROR and the condition."
  (let* ((done nil)
         (result nil)
         (thread (bt:make-thread
                  (lambda ()
                    (setf result (multiple-value-list
                                  (handler-case (funcall thunk)
                                    (error (c) (values :error c))))
                          done t))
                  :name "ui-backend-tui test")))
    (cond ((wait-until (lambda () done) seconds)
           (bt:join-thread thread)
           (values-list result))
          (t (ignore-errors (bt:destroy-thread thread))
             :timeout))))

(defmacro with-watchdog ((seconds) &body body)
  `(call-with-watchdog ,seconds (lambda () ,@body)))
