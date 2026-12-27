(in-package #:ui-backend-tui/tests)

;;; :READ-ONLY fields (ui-protocol#92): the program changes them, a person does not.

(defun fields-view (model)
  (destructuring-bind (&key (read-only t) (text "ab") (note "n") (age 36) (day "2026-12-27")
                         (news t) (color "r") &allow-other-keys)
      model
    (ui:window
     (list (ui:text-input "text" :key "text" :label "Text" :value text :read-only read-only
                                 :on-change '(:set :text) :on-submit '(:sent))
           (ui:textarea "note" :key "note" :label "Note" :value note :read-only read-only
                               :on-change '(:set :note))
           (ui:number-input "age" :key "age" :label "Age" :value age :read-only read-only
                                  :on-change '(:set :age))
           (ui:date-input "day" :key "day" :label "Day" :value day :read-only read-only
                                :on-change '(:set :day))
           (ui:checkbox "news" :key "news" :label "News" :checked news :read-only read-only
                               :on-change '(:set :news))
           (ui:select-input "color" '(("r" . "Red") ("g" . "Green")) :key "color" :label "Color"
                                    :value color :read-only read-only :on-change '(:set :color)))
     :key "main" :title "Fields")))

(defun put (run key value)
  "The program changes its model."
  (ui:ui-send (list :set key value) run)
  (ui:ui-run-step run))

(deftest-parametrize a-key-on-a-read-only-field
    ((name key options)
     ("text" :x '(:text "x"))
     ("text" :backspace '())
     ("text" :u '(:modifiers (:ctrl)))
     ("text" :w '(:modifiers (:ctrl)))
     ("note" :enter '())
     ("note" :x '(:text "x"))
     ("age" :digit-3 '(:text "3"))
     ("day" :backspace '())
     ("news" :space '(:text " "))
     ("color" :arrow-down '()))
  (let* ((program (program #'fields-view :init '() :update #'set-update))
         (run (start program))
         (before (screen-text run)))
    (ok (focus-on run (list "main" name)) "it takes the focus")
    (ok (null (apply #'press run key options)) "no event")
    (ok (null (program-log program)) "the program hears nothing")
    (ok (equal before (screen-text run)) "the screen shows the same")
    (put run :read-only nil)
    (ok (apply #'press run key options) "editable again")))

(deftest a-press-and-a-paste-on-a-read-only-field
  (let ((run (start (program #'fields-view :init '() :update #'set-update))))
    (destructuring-bind (x y) (find-on-screen run "[x] News")
      (ok (null (click run x y)))
      (ok (equal '("main" "news") (uit:ui-tui-focus run)) "the press gives it the focus")
      (ok (shows-p run "[x] News")))
    (focus-on run '("main" "text"))
    (ok (null (input run (tui:make-paste-message :text "zz"))))
    (ok (shows-p run "Text: ab"))
    (ok (null (press run :arrow-left)) "the cursor moves")
    (ok (equal '((("main" "text") :submit "ab")) (press run :enter)) "Enter sends it as it is")
    (put run :read-only nil)
    (type-text run "X")
    (ok (shows-p run "Text: aXb") "where the cursor was moved to")))

(deftest the-program-changes-a-read-only-field
  (let ((run (start (program #'fields-view :init '() :update #'set-update))))
    ;; the widgets exist: they were used
    (dolist (name '("text" "note" "age" "day"))
      (focus-on run (list "main" name))
      (press run :arrow-left))
    (loop for (key value shown) in '((:text "new" "Text: new") (:note "lines" "lines")
                                     (:age 41 "41") (:day "2027-01-01" "2027-01-01")
                                     (:news nil "[ ] News") (:color "g" "Green"))
          do (put run key value)
             (ok (shows-p run shown) shown))))
