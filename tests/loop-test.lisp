(in-package #:ui-backend-tui/tests)

;;; Real loops (brief: "Loop and threads"): a run hosted in a tui-protocol
;;; loop on the in-memory terminal of tui-backend-terminal, driven by bytes
;;; and by a second thread; and RUN-UI on a scripted terminal, with every way
;;; out. No console is needed on any OS. Every wait is bounded.

(defparameter +patience+ 20 "Seconds a loop test waits before it fails.")

;;; ---- hosted: UI-TUI-PROGRAM under MAKE-HEADLESS-TUI ----

(defun call-with-hosted (ui-program thunk &rest options &key (cols 40) (rows 10)
                         &allow-other-keys)
  "Host UI-PROGRAM in a loop on the in-memory terminal; call THUNK with the
headless tui and the UI-TUI-PROGRAM; stop both whatever happens."
  (let* ((host (apply #'uit:make-ui-tui-program ui-program
                      (loop for (k v) on options by #'cddr
                            unless (member k '(:cols :rows)) append (list k v))))
         (tui (tt:make-headless-tui host :cols cols :rows rows :mouse t
                                         :terminal-backend
                                         (make-instance 'terminal-backend-lisp:lisp-backend))))
    (unwind-protect (funcall thunk tui host)
      (let ((run (uit:ui-tui-program-run host)))
        (when (and run (ui:ui-run-live-p run))
          (ignore-errors (ui:ui-stop run))))
      (ignore-errors (tt:tui-stop tui :timeout 5)))))

(defun on-screen (tui string)
  "True when STRING comes on TUI's screen within the patience."
  (handler-case (and (tt:tui-wait-for tui string :timeout +patience+) t)
    (error () nil)))

(defun loop-ended-p (tui)
  (wait-until (lambda () (not (tt:tui-running-p tui))) +patience+))

(deftest a-hosted-run
  (call-with-hosted
   (counter)
   (lambda (tui host)
     (ok (on-screen tui "Count: 0"))
     (let ((run (uit:ui-tui-program-run host)))
       (ok (typep run 'ui:ui-run))
       (ok (typep (uit:ui-tui-program-backend host) 'uit:ui-tui-backend))
       (ok (eq (ui:ui-run-backend run) (uit:ui-tui-program-backend host)))
       (ok (eq (ui:find-ui-run "hosted") run) "MAKE-UI-RUN's options pass through")
       (ok (not (eq (ui:ui-run-ui-thread run) (bt:current-thread)))
           "the loop's thread is the UI thread")
       (testing "a key from the terminal"
         (tt:tui-press tui :enter)
         (ok (on-screen tui "Count: 1")))
       (testing "a mouse press from the terminal"
         (tt:tui-click tui 2 2)
         (ok (on-screen tui "Count: 2")))
       (testing "UI-ACT from another thread"
         (ok (equal (ui:ui-act '("main" "inc") :click :run run)
                    '(:ops 1 :changed (("main" "count")) :closed nil)))
         (ok (on-screen tui "Count: 3")))
       (testing "UI-SEND and UI-WAIT-FOR from another thread"
         (ui:ui-send :inc run)
         (ok (ui:ui-wait-for '(:name "Count: 4") :run run :timeout +patience+))
         (ok (on-screen tui "Count: 4")))
       (testing "UI-TREE and UI-CAPTURE from another thread"
         (ok (search "button \"Inc\" [main inc]" (ui:ui-tree-text (ui:ui-tree :run run))))
         (ok (equal (ui:ui-capture '("main" "inc") :run run) '("[ Inc ]"))))
       (testing "the UI-thread functions refuse another thread"
         (ok (signals (uit:ui-tui-screen run) 'ui:ui-wrong-thread)))
       (testing "UI-STOP from another thread ends the run and the loop"
         (ui:ui-stop run)
         (ok (loop-ended-p tui))
         (ok (eq (ui:ui-run-state run) :done))
         (ok (not (ui:ui-run-live-p run))))))
   :agent-access :act :name "hosted"))

(deftest a-hosted-run-before-the-loop
  (let ((host (uit:make-ui-tui-program (counter))))
    (ok (typep host 'uit:ui-tui-program))
    (ok (null (uit:ui-tui-program-run host)) "no run until TUI-INIT")
    (ok (typep (uit:ui-tui-program-backend host) 'uit:ui-tui-backend) "a backend of its own"))
  (let* ((backend (uit:make-ui-tui-backend :clock :virtual))
         (host (uit:make-ui-tui-program (counter) :backend backend)))
    (ok (eq (uit:ui-tui-program-backend host) backend))))

(deftest a-hosted-run-takes-typed-text
  (let ((program (program (lambda (model)
                            (ui:window (list (ui:text-input "name" :key "name" :label "Name"
                                                                   :value (getf model :name)
                                                                   :on-change '(:set :name))
                                             (ui:text (format nil "Hello, ~A." (getf model :name "?"))
                                                      :key "hello"))
                                       :key "main" :title "Typing"))
                          :init '()
                          :update #'set-update)))
    (call-with-hosted
     program
     (lambda (tui host)
       (declare (ignore host))
       (ok (on-screen tui "Hello, ?."))
       (tt:tui-type tui "Ada")
       (ok (on-screen tui "Hello, Ada."))
       (ok (on-screen tui "Name: Ada"))
       (tt:tui-press tui :backspace)
       (ok (on-screen tui "Hello, Ad."))
       (tt:tui-paste tui "a L")
       (ok (on-screen tui "Hello, Ada L.") "a bracketed paste")))))

(deftest a-hosted-run-is-resized
  (let ((program (program (lambda (size)
                            (ui:window (list (ui:text (format nil "size ~A" size) :key "size"))
                                       :key "main" :title "Resize" :on-resize '(:resized)))
                          :init :unknown
                          :update (lambda (size message)
                                    (if (and (consp message) (eq (first message) :resized))
                                        (rest message)
                                        size)))))
    (call-with-hosted
     program
     (lambda (tui host)
       (ok (on-screen tui "size UNKNOWN") "the first size is not an event")
       (tt:tui-resize tui 60 12)
       (ok (on-screen tui "size (480 192)"))
       (ok (wait-until (lambda ()
                         (= (uit:ui-tui-backend-cols (uit:ui-tui-program-backend host)) 60))
                       +patience+))
       (ok (equal (program-log program) '((:resized 480 192))))))))

(deftest a-hosted-run-ticks-in-real-time
  (let ((program (program (lambda (n)
                            (ui:window (list (ui:text (format nil "Ticks: ~D" n) :key "ticks"))
                                       :key "main" :title "Ticker"))
                          :init 0
                          :update (lambda (n message)
                                    (if (and (consp message) (eq (first message) :tick))
                                        (1+ n)
                                        n))
                          :subscriptions (lambda (n)
                                           (and (< n 3) (list (ui:every 0.05 :tick)))))))
    (call-with-hosted
     program
     (lambda (tui host)
       (declare (ignore host))
       (ok (on-screen tui "Ticks: 3") "timers fire with no input")
       (sleep 0.3)
       (ok (equal (length (program-log program)) 3) "and stop with the subscription")))))

(deftest-parametrize a-hosted-run-ends
    ((title end)
     ("the program's :QUIT"
      (lambda (tui run) (declare (ignore tui)) (ui:ui-send :stop run)))
     ("Ctrl+c on a window with no :on-close"
      (lambda (tui run) (declare (ignore run)) (tt:tui-press tui :c :modifiers '(:ctrl))))
     ("UI-STOP"
      (lambda (tui run) (declare (ignore tui)) (ui:ui-stop run))))
  (testing title
    (call-with-hosted
     (counter)
     (lambda (tui host)
       (ok (on-screen tui "Count: 0"))
       (let ((run (uit:ui-tui-program-run host)))
         (funcall end tui run)
         (ok (loop-ended-p tui) "the loop ends by itself")
         (ok (eq (ui:ui-run-state run) :done)))))))

;;; ---- RUN-UI on a scripted terminal ----

(defclass script-terminal (tui:tui-backend)
  ((cols :initarg :cols :initform 60)
   (rows :initarg :rows :initform 16)
   (lock :initform (bt:make-lock "script-terminal"))
   (input :initform '())
   (closed :initform nil)
   (written :initform 0)
   (starts :initform '())
   (stops :initform 0))
  (:documentation "A tui-protocol backend for tests: the input is octets the
test feeds; HANG-UP ends it; what is written is counted."))

(defmethod tui:backend-start ((terminal script-terminal) &key alt-screen mouse)
  (with-slots (lock starts cols rows) terminal
    (bt:with-lock-held (lock)
      (push (list :alt-screen alt-screen :mouse mouse) starts))
    (values cols rows)))

(defmethod tui:backend-stop ((terminal script-terminal))
  (with-slots (lock stops) terminal
    (bt:with-lock-held (lock) (incf stops))))

(defmethod tui:backend-size ((terminal script-terminal))
  (with-slots (cols rows) terminal (values cols rows)))

(defmethod tui:backend-write ((terminal script-terminal) octets)
  (with-slots (lock written) terminal
    (bt:with-lock-held (lock) (incf written (length octets)))))

(defmethod tui:backend-read ((terminal script-terminal) &key timeout)
  (with-slots (lock input closed) terminal
    (let ((deadline (+ (get-internal-real-time)
                       (* (or timeout 0.05) internal-time-units-per-second))))
      (loop
        (bt:with-lock-held (lock)
          (cond (input (return (pop input)))
                (closed (return nil))))
        (when (>= (get-internal-real-time) deadline)
          (return (make-array 0 :element-type '(unsigned-byte 8))))
        (sleep 0.005)))))

(defun feed (terminal &rest octets)
  "OCTETS as one read of TERMINAL's input."
  (with-slots (lock input) terminal
    (bt:with-lock-held (lock)
      (setf input (append input
                          (list (coerce octets '(simple-array (unsigned-byte 8) (*)))))))))

(defun hang-up (terminal)
  "TERMINAL's input is gone."
  (with-slots (lock closed) terminal
    (bt:with-lock-held (lock) (setf closed t))))

(defun terminal-slot (terminal slot)
  (with-slots (lock) terminal
    (bt:with-lock-held (lock) (slot-value terminal slot))))

(defvar *scripted-runs* 0)

(defun run-on-terminal (program terminal act &rest backend-options)
  "RUN-UI PROGRAM on TERMINAL on a thread, under a name of its own; call ACT
with the run once it is registered and the terminal taken -> what RUN-UI
returned, or :TIMEOUT."
  (let* ((name (format nil "scripted-~D" (incf *scripted-runs*)))
         (result :running)
         (thread (bt:make-thread
                  (lambda ()
                    (setf result
                          (handler-case
                              (ui:run-ui program
                                         :backend (apply #'uit:make-ui-tui-backend
                                                         :terminal terminal backend-options)
                                         :name name :agent-access :act)
                            (error (c) (list :error c)))))
                  :name "run-ui on a scripted terminal")))
    (unwind-protect
         (let ((run (and (wait-until (lambda ()
                                       (or (ui:find-ui-run name) (not (eq result :running))))
                                     +patience+)
                         (ui:find-ui-run name))))
           (when (and run
                      (wait-until (lambda ()
                                    (or (terminal-slot terminal 'starts)
                                        (not (eq result :running))))
                                  +patience+)
                      (terminal-slot terminal 'starts))
             (funcall act run))
           (if (wait-until (lambda () (not (eq result :running))) +patience+)
               result
               :timeout))
      (hang-up terminal)
      (unless (wait-until (lambda () (not (bt:thread-alive-p thread))) 5)
        (ignore-errors (bt:destroy-thread thread))))))

(deftest run-ui-on-a-terminal
  (let* ((terminal (make-instance 'script-terminal))
         (program (counter))
         (result (run-on-terminal program terminal
                                  (lambda (run)
                                    (declare (ignore run))
                                    ;; Enter twice: the Inc button has the focus
                                    (feed terminal 13)
                                    (feed terminal 13)
                                    (wait-until (lambda () (= (length (program-log program)) 2))
                                                +patience+)
                                    (hang-up terminal)))))
    (ok (equal (program-log program) '(:inc :inc)) "bytes from the terminal are keys")
    (ok (eql result 2) "RUN-UI returns the model")
    (ok (equal (terminal-slot terminal 'starts) '((:alt-screen t :mouse t)))
        "the terminal was taken once, alt screen and mouse on by default")
    (ok (= (terminal-slot terminal 'stops) 1) "and given back once")
    (ok (plusp (terminal-slot terminal 'written)) "frames were written")))

(deftest run-ui-passes-the-terminal-options
  (let ((terminal (make-instance 'script-terminal)))
    (run-on-terminal (counter) terminal
                     (lambda (run) (declare (ignore run)) (hang-up terminal))
                     :mouse nil :alt-screen nil)
    (ok (equal (terminal-slot terminal 'starts) '((:alt-screen nil :mouse nil))))))

(deftest-parametrize every-way-out-of-run-ui
    ((title end)
     ("the input ends (hang-up): the run ends as :QUIT does"
      (lambda (terminal run) (declare (ignore run)) (hang-up terminal)))
     ("the program's :QUIT"
      (lambda (terminal run) (declare (ignore terminal)) (ui:ui-send :stop run)))
     ("Ctrl+c on a window with no :on-close"
      (lambda (terminal run) (declare (ignore run)) (feed terminal 3)))
     ("UI-STOP from another thread"
      (lambda (terminal run) (declare (ignore terminal)) (ui:ui-stop run))))
  (testing title
    (let* ((terminal (make-instance 'script-terminal))
           (seen nil)
           (result (run-on-terminal (counter) terminal
                                    (lambda (run)
                                      (setf seen run)
                                      (ui:ui-act '("main" "inc") :click :run run)
                                      (funcall end terminal run)))))
      (ok (eql result 1) "RUN-UI returns the model")
      (ok (and seen (eq (ui:ui-run-state seen) :done)))
      (ok (= (length (terminal-slot terminal 'starts)) 1))
      (ok (= (terminal-slot terminal 'stops) 1) "the terminal is given back"))))

(defun no-view ()
  "A program whose view signals an error once its model is :BAD."
  (program (lambda (model)
             (when (eq model :bad) (error "no view"))
             (list (ui:window (list (ui:text "hi")) :key "main" :title "T")))
           :update (lambda (model message) (declare (ignore model)) message)))

(defun host-on-terminal (program terminal act)
  "RUN-TUI a hosted PROGRAM on TERMINAL on a thread and call ACT with its ui run
-> what RUN-TUI ended with (the condition it signalled, else :RETURNED) and the run."
  (let* ((host (uit:make-ui-tui-program program))
         (result :running)
         (thread (bt:make-thread
                  (lambda ()
                    (setf result (handler-case (progn (tui:run-tui host :backend terminal) :returned)
                                   (error (c) c))))
                  :name "a hosted run on a scripted terminal")))
    (unwind-protect
         (progn
           (wait-until (lambda () (uit:ui-tui-program-run host)) +patience+)
           (funcall act (uit:ui-tui-program-run host))
           (wait-until (lambda () (not (eq result :running))) +patience+)
           (values result (uit:ui-tui-program-run host)))
      (hang-up terminal)
      (unless (wait-until (lambda () (not (bt:thread-alive-p thread))) 5)
        (ignore-errors (bt:destroy-thread thread))))))

(deftest a-run-ends-with-its-loop
  ;; TUI-END: nobody would step the run again
  (testing "hosted, the input ends"
    (let ((terminal (make-instance 'script-terminal)))
      (multiple-value-bind (result run)
          (host-on-terminal (counter) terminal
                            (lambda (run) (declare (ignore run)) (hang-up terminal)))
        (ok (eq :returned result))
        (ok (eq :done (ui:ui-run-state run)) "as :QUIT does"))))
  (testing "hosted, an error of the program goes through the loop"
    (multiple-value-bind (result run)
        (host-on-terminal (no-view) (make-instance 'script-terminal)
                          (lambda (run) (ui:ui-send :bad run)))
      (ok (typep result 'ui:ui-view-error))
      (ok (not (ui:ui-run-live-p run)))))
  (testing "under RUN-UI, which ends a failed run itself"
    (let* ((seen nil)
           (result (run-on-terminal (no-view) (make-instance 'script-terminal)
                                    (lambda (run) (setf seen run) (ui:ui-send :bad run)))))
      (ok (typep (second result) 'ui:ui-view-error))
      (ok (eq :aborted (ui:ui-run-state seen))))))

(deftest run-ui-uses-the-default-terminal
  (let* ((terminal (make-instance 'script-terminal))
         (result (with-watchdog (+patience+)
                   (let ((tui:*tui-backend* terminal))
                     (hang-up terminal)
                     (ui:run-ui (counter) :backend (uit:make-ui-tui-backend))))))
    (ok (eql result 0) "with no :TERMINAL, TUI-PROTOCOL:*TUI-BACKEND*")
    (ok (= (terminal-slot terminal 'stops) 1))))

(deftest run-ui-with-no-terminal
  (let ((outcome (with-watchdog (+patience+)
                   (let ((tui:*tui-backend* nil)
                         (backend (uit:make-ui-tui-backend)))
                     (handler-case (progn (ui:run-ui (counter) :backend backend) :returned)
                       (ui:ui-backend-error (c)
                         (list (eq (ui:ui-error-backend c) backend)
                               (ui:ui-error-operation c)
                               (typep (ui:ui-error-cause c) 'condition))))))))
    (ok (equal outcome '(t ui:backend-run-loop t))
        "a UI-BACKEND-ERROR that names the backend and the operation")))
