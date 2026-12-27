(in-package #:ui-backend-tui/tests)

;;; Agent access (UI-TREE, UI-ACT, UI-WAIT-FOR, UI-CAPTURE), capabilities, the
;;; clock and timers, the clipboard, conditions (brief: "Agent access",
;;; "Capabilities", "Clock, timers, clipboard", "Conditions").

(deftest capabilities
  (let ((capabilities (ui:backend-capabilities (uit:make-ui-tui-backend))))
    (ok (eq (getf capabilities :multiple-windows) t))
    (ok (eq (getf capabilities :tray) t))
    (ok (eq (getf capabilities :capture) :text) "true, and says what a capture is")
    (ok (eq (getf capabilities :text-selection) t))
    (ok (null (getf capabilities :native-alert)))
    (ok (null (getf capabilities :native-file-dialog)))
    (ok (null (getf capabilities :raw-html)))))

(deftest the-agent-tree-is-the-protocols
  (dolist (make (list #'controls #'surfaces (lambda () (surfaces :alert))
                      (lambda () (surfaces :dialog))))
    (let ((run (start (funcall make)))
          (reference (headless:make-headless-ui (funcall make) :backend (headless-with-caret))))
      (ok (equal (ui:ui-tree-text (ui:ui-tree :run run))
                 (ui:ui-tree-text (ui:ui-tree :run reference)))))))

(defun act-on-both (make key-path action &optional (value nil value-p))
  "The same UI-ACT on the terminal backend and on the headless one ->
(values same-p run program): same report, same messages to the program, same
native tree."
  (let* ((program (funcall make))
         (reference-program (funcall make))
         (run (start program :agent-access :act))
         (reference (headless:make-headless-ui reference-program :agent-access :act)))
    (flet ((act (run)
             (if value-p
                 (ui:ui-act key-path action :value value :run run)
                 (ui:ui-act key-path action :run run))))
      (values (and (equal (act run) (act reference))
                   (equal (program-log program) (program-log reference-program))
                   (equal (uit:ui-tui-snapshot run) (headless:ui-snapshot reference)))
              run
              program))))

(deftest-parametrize an-agent-action
    ((title make key-path action value expected-log)
     ("click" #'controls '("main" "go") :click nil '(:go))
     ("check" #'controls '("main" "news") :change t '((:set :news t)))
     ("type" #'controls '("main" "name") :change "Ada" '((:set :name "Ada")))
     ("choose an option" #'controls '("main" "color") :change "b" '((:set :color "b")))
     ("open a details" #'controls '("main" "more") :toggle t '((:set :more t)))
     ("select a tab" #'controls '("main" "tabs") :select "about" '((:set :tab "about")))
     ("sort" #'controls '("main" "tabs" "people") :sort "-age" '((:set :sort "-age")))
     ("page" #'controls '("main" "tabs" "people") :page 2 '((:page 2)))
     ("activate a row" #'controls '("main" "tabs" "people") :activate 1 '((:picked 1)))
     ("a menu item, its menu closed" #'surfaces '("main" "bar" "file" "about") :click nil
      '((:set :show :dialog)))
     ("a tray menu item" #'surfaces '("tray" "tray-menu" "quit") :click nil '(:tray-quit))
     ("dismiss an alert with a button" (lambda () (surfaces :alert))
      '("main" "confirm") :dismiss "No" '((:set :show :no)))
     ("close an alert" (lambda () (surfaces :alert))
      '("main" "confirm") :close nil '((:set :show :closed)))
     ("close a dialog" (lambda () (surfaces :dialog))
      '("main" "about-dialog") :close nil '((:set :show nil)))
     ("choose files: several paths only an agent can give" (lambda () (surfaces :chooser))
      '("main" "chooser") :choose '("/tmp/a.lisp" "/tmp/b.asd")
      '((:chosen ("/tmp/a.lisp" "/tmp/b.asd"))))
     ("cancel the chooser" (lambda () (surfaces :chooser))
      '("main" "chooser") :cancel nil '((:set :show nil))))
  (testing title
    (multiple-value-bind (same run program)
        (if value
            (act-on-both make key-path action value)
            (act-on-both make key-path action))
      (declare (ignore run))
      (ok same "as on the headless backend")
      (ok (equal (program-log program) expected-log)))))

(deftest an-agent-action-shows
  (testing "what an agent typed is on the screen"
    (multiple-value-bind (same run) (act-on-both #'controls '("main" "name") :change "Ada")
      (ok same)
      (ok (shows-p run "Name: Ada"))))
  (testing "what it checked too"
    (multiple-value-bind (same run) (act-on-both #'controls '("main" "news") :change t)
      (ok same)
      (ok (shows-p run "[x] News"))))
  (testing "submit sends the native text"
    (let* ((program (controls))
           (run (start program :agent-access :act)))
      (focus-on run '("main" "name"))
      (type-text run "Al")
      (ui:ui-act '("main" "name") :submit :run run)
      (ok (equal (car (last (program-log program))) '(:sent "Al")))))
  (testing ":focus moves the keyboard focus"
    (let ((run (start (controls) :agent-access :act)))
      (ui:ui-act '("main" "color") :focus :run run)
      (ok (equal (uit:ui-tui-focus run) '("main" "color")))
      (ok (equal (press run :arrow-down) '((("main" "color") :change "g"))))))
  (testing "a click on an item of an open menu closes the menu"
    (let ((run (start (surfaces) :agent-access :act)))
      (press run :f10)
      (ok (equal (uit:ui-tui-surface run) '("main" "bar" "file")))
      (ui:ui-act '("main" "bar" "file" "ask") :click :run run)
      (ok (equal (uit:ui-tui-surface run) '("main" "confirm")))))
  (testing "a disabled node is not actionable, as everywhere"
    (let ((run (start (controls) :agent-access :act)))
      (ok (signals (ui:ui-act '("main" "off") :click :run run) 'ui:ui-not-actionable)))))

(deftest capture-is-text
  (let ((run (start (window-of (ui:text "Hello" :key "t")
                               (ui:button "Go" :key "go")
                               (ui:card (list (ui:text "in" :key "i")) :title "Card" :key "card")
                               (ui:text "hidden" :key "h" :visible nil))
                    :cols 20 :rows 8)))
    (ok (equal (ui:ui-capture '("main" "go") :run run) '("[ Go ]"))
        "the rows of the node's rectangle, as strings")
    (ok (equal (ui:ui-capture '("main" "t") :run run) '("Hello")) "trailing blanks trimmed")
    (ok (equal (ui:ui-capture '("main" "card") :run run)
               '("┌─Card─────────────┐" "│in                │" "└──────────────────┘")))
    (ok (equal (ui:ui-capture '("main" "card" "i") :run run) '("in")))
    (ok (equal (ui:ui-capture '("main") :run run) (screen run)) "a window is the screen")
    (ok (null (ui:ui-capture '("main" "h") :run run)) "a node that is not shown has none")))

(deftest capture-is-what-is-on-screen
  (let ((run (start (tall) :cols 20 :rows 6)))
    (ok (equal (ui:ui-capture '("main" 3) :run run) '("line 3")))
    (ok (null (ui:ui-capture '("main" 9) :run run)) "scrolled out of view")
    (press run :page-down)
    (ok (null (ui:ui-capture '("main" 0) :run run)))
    (ok (equal (ui:ui-capture '("main" 6) :run run) '("line 6"))))
  (testing "an overlay is part of it"
    (let ((run (start (surfaces :alert) :cols 50 :rows 12)))
      (ok (equal (first (ui:ui-capture '("main" "confirm") :run run))
                 "┌─Confirm────────────────────┐"))
      (ok (= (length (ui:ui-capture '("main" "confirm") :run run)) 5)))))

(defun ticker ()
  "Ticks: N, one more each second."
  (program (lambda (n)
             (ui:window (list (ui:text (format nil "Ticks: ~D" n) :key "ticks"))
                        :key "main" :title "Ticker"))
           :init 0
           :update (lambda (n message)
                     (if (and (consp message) (eq (first message) :tick)) (1+ n) n))
           :subscriptions (lambda (n)
                            (declare (ignore n))
                            (list (ui:every 1 :tick)))))

(deftest the-virtual-clock
  (let* ((program (ticker))
         (run (start program))
         (backend (ui:ui-run-backend run)))
    (ok (eql (ui:backend-clock backend) 0) "starts at 0")
    (testing "BACKEND-WAIT runs the next timer due, the clock at its due time"
      (ok (ui:backend-wait backend run 5))
      (ok (= (ui:backend-clock backend) 1))
      (ui:ui-run-step run)
      (ok (equal (program-log program) '((:tick 1))))
      (ok (shows-p run "Ticks: 1")))
    (testing "with nothing due it lets the time pass"
      (ok (null (ui:backend-wait backend run 0.5)))
      (ok (= (ui:backend-clock backend) 1.5)))
    (testing "nothing passes while something is queued"
      (ui:ui-send :poke run)
      (ok (ui:backend-wait backend run 5))
      (ok (= (ui:backend-clock backend) 1.5))
      (ui:ui-run-step run))
    (testing "UI-WAIT-FOR needs no real time"
      (let ((before (get-internal-real-time)))
        (ok (ui:ui-wait-for '(:name "Ticks: 4") :run run :timeout 60))
        (ok (= (ui:backend-clock backend) 4))
        (ok (< (- (get-internal-real-time) before) (* 5 internal-time-units-per-second)))))))

(deftest timers
  (let* ((run (start (counter)))
         (backend (ui:ui-run-backend run))
         (fired '()))
    (let ((late (ui:backend-schedule backend 3 (lambda () (push :late fired))))
          (early (ui:backend-schedule backend 1 (lambda () (push :early fired)))))
      (declare (ignorable early))
      (ok (ui:backend-wait backend run 2))
      (ok (equal fired '(:early)) "the earliest first")
      (ok (= (ui:backend-clock backend) 1))
      (ui:backend-cancel-scheduled backend late)
      (ok (null (ui:backend-wait backend run 10)))
      (ok (equal fired '(:early)) "a cancelled timer never runs")
      (ok (= (ui:backend-clock backend) 11)))))

(deftest the-real-clock
  (let* ((backend (uit:make-ui-tui-backend))
         (run (ui:make-ui-run (counter) backend)))
    (ui:ui-run-start run)
    (ui:ui-run-step run)
    (let ((before (ui:backend-clock backend))
          (fired nil))
      (ok (realp before))
      (ui:backend-schedule backend 0.05 (lambda () (setf fired t)))
      (ok (ui:backend-wait backend run 5) "a timer due ends the wait early")
      (ok fired)
      (let ((passed (- (ui:backend-clock backend) before)))
        (ok (<= 0.04 passed 2) "seconds of real time")))))

(deftest a-timer-that-arms-itself-again-at-once
  ;; on the real clock it is due again at once: one turn runs it once
  (let* ((backend (uit:make-ui-tui-backend))
         (run (ui:make-ui-run (counter) backend))
         (fired 0)
         (other 0))
    (ui:ui-run-start run)
    (ui:ui-run-step run)
    (labels ((again ()
               ;; the bound ends the loop this test is about
               (when (< (incf fired) 1000)
                 (ui:backend-schedule backend 0 #'again))))
      (ui:backend-schedule backend 0 #'again)
      (ui:backend-schedule backend 0 (lambda () (incf other)))
      (ok (ui:backend-wait backend run 1))
      (ok (= fired 1))
      (ok (= other 1) "the other timer that was due ran in the same turn")
      (ok (ui:backend-wait backend run 1))
      (ok (= fired 2) "the next turn runs it again"))))

(deftest the-clipboard
  (let ((backend (uit:make-ui-tui-backend)))
    (ok (null (ui:backend-clipboard-read backend)) "empty at first")
    (ui:backend-clipboard-write backend "copied")
    (ok (equal (ui:backend-clipboard-read backend) "copied"))
    (ok (equal (uit:ui-tui-backend-clipboard backend) "copied"))
    (setf (uit:ui-tui-backend-clipboard backend) "set")
    (ok (equal (ui:backend-clipboard-read backend) "set"))
    (ok (null (ui:backend-clipboard-read (uit:make-ui-tui-backend))) "one per backend")))

(deftest making-a-backend
  (let ((backend (uit:make-ui-tui-backend)))
    (ok (typep backend 'uit:ui-tui-backend))
    (ok (typep backend 'ui:ui-backend))
    (ok (= (uit:ui-tui-backend-cols backend) 80))
    (ok (= (uit:ui-tui-backend-rows backend) 24))
    (ok (null (uit:ui-tui-backend-terminal backend))))
  (let* ((terminal (make-instance 'tui:tui-backend))
         (backend (uit:make-ui-tui-backend :terminal terminal :cols 100 :rows 40)))
    (ok (eq (uit:ui-tui-backend-terminal backend) terminal))
    (ok (= (uit:ui-tui-backend-cols backend) 100))
    (ok (= (uit:ui-tui-backend-rows backend) 40)))
  (ok (signals (uit:make-ui-tui-backend :cols 0) 'type-error))
  (ok (signals (uit:make-ui-tui-backend :rows -1) 'type-error))
  (ok (signals (uit:make-ui-tui-backend :cols "80") 'type-error))
  (ok (signals (uit:make-ui-tui-backend :clock :sometimes) 'type-error)))

(deftest a-rule-logic-protocol-rejects
  ;; the rules are compiled once, when the backend is made: a bad rule is
  ;; logic-protocol's error there, with logic-protocol's restart
  (let ((rules (append (list '(bogus rule)) (uit:ui-tui-rules))))
    (ok (signals (uit:make-ui-tui-backend :rules rules) 'logic:logic-syntax-error))
    (testing "DROP-RULE makes the backend without it"
      (let* ((dropped 0)
             (backend (handler-bind ((logic:logic-syntax-error
                                       (lambda (c)
                                         (incf dropped)
                                         (invoke-restart (find-restart 'logic:drop-rule c)))))
                        (uit:make-ui-tui-backend :rules rules :clock :virtual)))
             (run (ui:make-ui-run (one-button) backend)))
        (ok (= dropped 1))
        (ok (typep backend 'uit:ui-tui-backend))
        (ui:ui-run-start run)
        (ui:ui-run-step run)
        (ok (equal (uit:ui-tui-focus run) '("main" "q")) "and the run works: no second error")
        (press run :tab)
        (ok (equal (uit:ui-tui-focus run) '("main" "go")))
        (ok (equal (press run :enter) '((("main" "go") :click))))))))

(deftest-parametrize ui-thread-only
    ((name call)
     ('uit:ui-tui-input (lambda (run) (uit:ui-tui-input run (key :tab))))
     ('uit:ui-tui-draw (lambda (run) (uit:ui-tui-draw run (tui:make-canvas 10 4))))
     ('uit:ui-tui-screen #'uit:ui-tui-screen)
     ('uit:ui-tui-rect (lambda (run) (uit:ui-tui-rect run '("main"))))
     ('uit:ui-tui-snapshot #'uit:ui-tui-snapshot)
     ('uit:ui-tui-focus #'uit:ui-tui-focus)
     ('uit:ui-tui-focus-order #'uit:ui-tui-focus-order)
     ('uit:ui-tui-surface #'uit:ui-tui-surface)
     ('uit:ui-tui-window #'uit:ui-tui-window))
  (let* ((run (start (counter)))
         (outcome (with-watchdog (10)
                    (handler-case (progn (funcall call run) :returned)
                      (ui:ui-wrong-thread (c)
                        (list :wrong-thread (ui:ui-error-operation c)))))))
    (ok (equal outcome (list :wrong-thread name))
        "off the UI thread: UI-WRONG-THREAD, the function's name as the operation")
    (ok (equal (uit:ui-tui-focus run) '("main" "inc")) "and nothing happened")))
