(in-package #:ui-backend-tui/tests)

;;; Which button of an alert Enter presses can be seen (#29). An approval is an alert
;;; whose first button is the safe answer: only the chosen button is inverse, and
;;; a mark stands before it for who sees no inverse.

(defun asking (&key (text "rm -rf build") (title "Run?")
                    (buttons '(("Do not run" . :no) ("Run" . :yes))) a11y window-a11y)
  "A program with one question on the screen; (:set KEY VALUE) changes it."
  (program (lambda (model)
             (list (ui:window
                    (list (ui:button "Below" :key "below" :on-click :below)
                          (ui:alert (getf model :text) :key "ask" :title (getf model :title)
                                                       :buttons (getf model :buttons)
                                                       :a11y a11y :on-close :closed))
                    :key "main" :title "T" :a11y window-a11y)))
           :init (list :text text :title title :buttons buttons)
           :update #'set-update))

(defun inverse-text (run &key (cols 50) (rows 12))
  "What is drawn inverse, a string for each stretch of cells, top down."
  (let ((canvas (tui:make-canvas cols rows))
        (found '()))
    (uit:ui-tui-draw run canvas)
    (dotimes (y rows (nreverse found))
      (let ((stretch nil))
        (flet ((end ()
                 (when stretch
                   (push (format nil "~{~A~}" (nreverse stretch)) found)
                   (setf stretch nil))))
          (dotimes (x cols (end))
            (let ((cell (tui:canvas-cell canvas x y)))
              (if (tp:style-inverse (tp:cell-style cell))
                  (push (tp:cell-text cell) stretch)
                  (end)))))))))

(defun ask-row (run)
  "The row of the buttons, without the edges of the box."
  (string-trim "│ " (or (find-if (lambda (row) (and (search "│" row) (search "[ " row)))
                                 (screen run))
                        "")))

(defun tell (run message)
  (ui:ui-send message run)
  (ui:ui-run-step run))

(deftest only-the-chosen-button-is-inverse
  (let ((run (start (asking) :cols 50 :rows 12)))
    (ok (equal (inverse-text run) '("[ Do not run ]")) "at first the first one")
    (loop for (key modifiers chosen) in '((:tab () "[ Run ]")
                                          (:tab (:shift) "[ Do not run ]")
                                          (:arrow-right () "[ Run ]")
                                          (:arrow-right () "[ Run ]")
                                          (:arrow-left () "[ Do not run ]")
                                          (:arrow-left () "[ Do not run ]"))
          do (press run key :modifiers modifiers)
             (ok (equal (inverse-text run) (list chosen)) (format nil "~S ~S" key modifiers)))
    (press run :tab)
    (ok (equal (press run :enter) '((("main" "ask") :button "Run")))
        "Enter presses the one that is drawn")))

(deftest the-chosen-button-has-a-mark
  ;; read as text: no colour, no inverse
  (let ((run (start (asking) :cols 50 :rows 12)))
    (ok (equal (ask-row run) "> [ Do not run ]   [ Run ]"))
    (press run :tab)
    (ok (equal (ask-row run) "[ Do not run ] > [ Run ]"))
    (destructuring-bind (x y) (find-on-screen run "[ Run ]")
      (press run :tab :modifiers '(:shift))
      (ok (equal (find-on-screen run "[ Run ]") (list x y)) "the buttons stay where they are")
      (ok (null (click run (1- x) y)) "the gap is no button")
      (ok (equal (click run x y) '((("main" "ask") :button "Run"))))))
  (testing "the one button of an alert with none"
    (let ((run (start (asking :buttons nil) :cols 50 :rows 12)))
      (ok (equal (ask-row run) "> [ OK ]"))
      (ok (equal (inverse-text run) '("[ OK ]"))))))

(deftest-parametrize another-question-starts-at-the-first-button
    ((change) :ids ("text" "title" "buttons")
     ('(:set :text "rm -rf /"))
     ('(:set :title "Really run?"))
     ('(:set :buttons (("Do not run" . (:no 2)) ("Run" . (:yes 2))))))
  (let ((run (start (asking) :cols 50 :rows 12)))
    (press run :tab)
    (tell run change)
    (ok (equal (inverse-text run) '("[ Do not run ]")))
    (ok (equal (press run :enter) '((("main" "ask") :button "Do not run"))))))

(deftest the-same-question-keeps-the-choice
  (let ((run (start (asking) :cols 50 :rows 12)))
    (press run :tab)
    (tell run '(:set :other 1))
    (tell run '(:set :text "rm -rf build"))
    (ok (equal (inverse-text run) '("[ Run ]")))))

(deftest buttons-that-do-not-fit-in-a-row
  (let* ((buttons '(("Do not run this command" . :a) ("Run it only this time" . :b)
                    ("Always run it" . :c)))
         (run (start (asking :buttons buttons) :cols 40 :rows 14)))
    (loop for (label) in buttons
          for face = (format nil "[ ~A ]" label)
          do (ok (equal (inverse-text run :cols 40 :rows 14) (list face)))
             (ok (shows-p run (format nil "> ~A" face)))
             (press run :tab))
    (testing "a press names the button in its row"
      (destructuring-bind (x y) (find-on-screen run "[ Run it")
        (ok (equal (click run x y) '((("main" "ask") :button "Run it only this time"))))))
    (testing "a wide screen has them side by side"
      (let ((run (start (asking :buttons buttons) :cols 100 :rows 14)))
        (ok (equal (ask-row run)
                   "> [ Do not run this command ]   [ Run it only this time ]   [ Always run it ]"))))))

(deftest a-long-question-leaves-room-for-the-buttons
  (let* ((text (format nil "~{line ~D~^~%~}" (loop for i from 1 to 30 collect i)))
         (run (start (asking :text text) :cols 50 :rows 12)))
    (ok (equal (inverse-text run) '("[ Do not run ]")))
    (ok (shows-p run "line 1 "))
    (ok (shows-p run "… 23 more lines") "and says what is not shown")
    (ok (shows-p run "└"))))

(deftest what-an-agent-sees-of-the-choice
  (flet ((rows (run) (ui:ui-capture '("main" "ask") :run run)))
    (testing "a public question: what is on the screen"
      (let ((run (start (asking) :cols 50 :rows 12)))
        (press run :tab)
        (ok (some (lambda (row) (search "> [ Run ]" row)) (rows run)))))
    (loop for (what . options) in '(("a secret one" :a11y (:secret t))
                                    ("one below a secret" :window-a11y (:secret t)))
          do (testing what
               (let* ((run (start (apply #'asking options) :cols 50 :rows 12))
                      (before (rows run)))
                 (ok before)
                 (press run :tab)
                 (ok (equal (rows run) before) "the choice is not told")
                 (ok (shows-p run "> [ ") "the person sees it"))))))

(deftest the-choice-on-a-second-terminal
  (with-two (first second run :program (asking) :cols 50 :rows 12)
    (ok (on-screen first "> [ Do not run ]   [ Run ]"))
    (ok (on-screen second "> [ Do not run ]"))
    (tt:tui-press second :tab)
    (ok (on-screen second "[ Do not run ] > [ Run ]"))
    (ok (on-screen first "> [ Do not run ]") "each person has a choice of their own")
    (testing "another question"
      (ui:ui-send '(:set :text "rm -rf /") run)
      (ok (on-screen second "rm -rf /"))
      (ok (on-screen second "> [ Do not run ]")))))

;;; ---- an answer to a question nobody has seen ----

(defun queue-program (&rest questions)
  "Shows QUESTIONS, (id text) lists, one after the other in an alert of one key, as the
approvals of ui-protocol/commands do. (:ask ID TEXT) adds one, (:slow-ask ID TEXT)
after a while."
  (program (lambda (model)
             (list (ui:window
                    (cons (ui:button "Below" :key "below" :on-click :below)
                          (when model
                            (destructuring-bind (id text) (first model)
                              (list (ui:alert text :key "ask" :title "Run?"
                                                   :buttons `(("Do not run" . (:answer ,id :no))
                                                              ("Run" . (:answer ,id :yes)))
                                                   :on-close `(:answer ,id :closed))))))
                    :key "main" :title "T")))
           :init questions
           :update (lambda (model message)
                     (case (if (consp message) (first message) message)
                       (:answer (remove (second message) model :key #'first))
                       (:ask (append model (list (rest message))))
                       (:slow-ask (sleep 0.4)
                                  (append model (list (rest message))))
                       (t model)))))

(defun given-answers (program)
  (loop for message in (program-log program)
        when (and (consp message) (eq :answer (first message)))
          collect (rest message)))

(defun call-on-a-terminal (program function)
  "Call FUNCTION with the run of PROGRAM in a loop and a function that feeds octets as
one read and waits until they are handled."
  (let ((terminal (make-instance 'script-terminal)))
    (host-on-terminal program terminal
                      (lambda (run)
                        (sleep 0.2)
                        (funcall function run (lambda (&rest octets)
                                                (apply #'feed terminal octets)
                                                (sleep 0.2)))
                        (hang-up terminal)))))

(deftest two-equal-questions-need-two-answers
  ;; the second and the third Enter were typed for the first question
  (let ((program (queue-program '(1 "rm x") '(2 "rm x") '(3 "rm x"))))
    (call-on-a-terminal program
                        (lambda (run feed)
                          (declare (ignore run))
                          (funcall feed 9)
                          (funcall feed 13 13 13)
                          (ok (equal (given-answers program) '((1 :yes))))
                          (funcall feed 13)
                          (ok (equal (given-answers program) '((1 :yes) (2 :no)))
                              "the next one starts at the first button")))))

(deftest-parametrize what-is-typed-before-a-question-is-drawn
    ((octets) :ids ("enter" "space" "tab" "tab-enter")
     ('(13)) ('(32)) ('(9)) ('(9 13)))
  (let ((program (queue-program)))
    (call-on-a-terminal program
                        (lambda (run feed)
                          (ui:ui-send '(:slow-ask 1 "rm x") run)
                          (sleep 0.1)
                          (apply feed octets)
                          (sleep 0.5)
                          (ok (null (given-answers program)) "is no answer to it")
                          (funcall feed 13)
                          (ok (equal (given-answers program) '((1 :no))))))))

(deftest a-question-under-another
  (let ((program (program (lambda (model)
                            (list (ui:window
                                   (loop for id in model
                                         collect (ui:alert (format nil "~D" id) :key id
                                                                                :buttons `(("OK" . (:answer ,id)))))
                                   :key "main" :title "T")))
                          :init '(1 2)
                          :update (lambda (model message) (remove (second message) model)))))
    (call-on-a-terminal program
                        (lambda (run feed)
                          (declare (ignore run))
                          (funcall feed 13 13)
                          (ok (equal (given-answers program) '((2))))
                          (funcall feed 13)
                          (ok (equal (given-answers program) '((2) (1))))))))

(deftest an-equal-question-on-a-second-terminal
  (let ((program (queue-program '(1 "rm x") '(2 "rm x"))))
    (with-two (first second run :program program :cols 50 :rows 12)
      (ok (on-screen second "> [ Do not run ]"))
      (tt:tui-press second :tab)
      (ok (on-screen second "> [ Run ]"))
      (ok (on-screen first "> [ Do not run ]"))
      (tt:tui-press first :enter)
      (ok (wait-until (lambda () (given-answers program))))
      (ok (on-screen second "> [ Do not run ]") "the first person answered the other one"))))
