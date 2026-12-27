(in-package #:ui-backend-tui/tests)

(deftest typing-before-the-next-frame
  ;; keys that arrive together are taken with no frame between them
  (let ((run (start (window-of (ui:text-input "a" :key "a" :on-change :a)
                               (ui:text-input "b" :key "b" :on-change :b)
                               (ui:textarea "c" :key "c" :on-change :c)
                               (ui:combobox "d" '() :key "d" :on-search :d))
                    :cols 30 :rows 9)))
    (dolist (key '("b" "c"))
      (screen run)
      (press run :tab)
      (ok (equal (type-text run "x") (list (list (list "main" key) :change "x")))
          "a field that was drawn without the focus takes the key"))
    (screen run)
    (press run :tab)
    (ok (equal (type-text run "x") '((("main" "d") :search "x"))))))

;;; Keys, pastes and mouse presses become node events (brief: "Keys and
;;; mouse", "Echo", "Shortcuts").

(defun controls ()
  "One of each control, each with its handler; the model is a plist the
handlers write to ((:set KEY VALUE))."
  (program
   (lambda (model)
     (ui:window
      (list (ui:button "Go" :key "go" :on-click :go)
            (ui:button "Off" :key "off" :on-click :off :enabled nil)
            (ui:checkbox "news" :key "news" :label "News" :checked (getf model :news)
                                :on-change '(:set :news))
            (ui:text-input "name" :key "name" :label "Name" :value (getf model :name)
                                  :on-change '(:set :name) :on-submit '(:sent))
            (ui:number-input "age" :key "age" :label "Age" :value (getf model :age)
                                   :on-change '(:set :age))
            (ui:select-input "color" '(("r" . "Red") ("g" . "Green") ("b" . "Blue"))
                             :key "color" :label "Color" :value (getf model :color "r")
                             :on-change '(:set :color))
            (ui:details "More" (list (ui:text "inside" :key "inside"))
                        :key "more" :open (getf model :more) :on-toggle '(:set :more))
            (ui:tabs '(("people" . "People") ("about" . "About"))
                     :key "tabs" :active (getf model :tab "people") :on-select '(:set :tab)
                     :content (list (people-table :sort (getf model :sort) :page 1 :page-size 2
                                                  :on-sort '(:set :sort) :on-page '(:page)
                                                  :on-activate '(:picked))))
            (ui:textarea "notes" :key "notes" :label "Notes" :value (getf model :notes)
                                 :rows 2 :on-change '(:set :notes)))
      :key "main" :title "Controls"))
   :init '()
   :update #'set-update))

(defun focus-on (run key-path)
  "Give the node at KEY-PATH the focus as an agent's :FOCUS does."
  (ui:backend-focus (ui:ui-run-backend run) (ui:ui-handle run key-path)))

(deftest focus-order
  (let ((run (start (controls))))
    (ok (equal (uit:ui-tui-focus-order run)
               '(("main" "go") ("main" "news") ("main" "name") ("main" "age")
                 ("main" "color") ("main" "more") ("main" "tabs")
                 ("main" "tabs" "people") ("main" "notes")))
        "tree order; the disabled button is not in it")
    (ok (equal (uit:ui-tui-focus run) '("main" "go")) "the first has the focus")
    (ok (null (press run :tab)) "moving the focus is not an event")
    (ok (equal (uit:ui-tui-focus run) '("main" "news")))
    (press run :tab :modifiers '(:shift))
    (ok (equal (uit:ui-tui-focus run) '("main" "go")))
    (press run :tab :modifiers '(:shift))
    (ok (equal (uit:ui-tui-focus run) '("main" "notes")) "Shift+Tab wraps")
    (press run :tab)
    (ok (equal (uit:ui-tui-focus run) '("main" "go")) "Tab wraps")
    (ok (focus-on run '("main" "color")) "BACKEND-FOCUS on a focusable node")
    (ok (equal (uit:ui-tui-focus run) '("main" "color")))
    (ok (not (focus-on run '("main" "off"))) "not on a disabled one")
    (ok (equal (uit:ui-tui-focus run) '("main" "color")))))

(deftest-parametrize a-key-on-the-focused-node
    ((title path keys expected)
     ("Enter clicks a button" '("main" "go") '((:enter))
      '((("main" "go") :click)))
     ("Space clicks a button" '("main" "go") '((:space :text " "))
      '((("main" "go") :click)))
     ("a letter on a button is nothing" '("main" "go") '((:x :text "x")) '())
     ("a key release is nothing" '("main" "go") '((:enter :action :release)) '())
     ("a key repeat is a press" '("main" "go") '((:enter :action :repeat))
      '((("main" "go") :click)))
     ("a key with no chord is nothing" '("main" "go") '((:unidentified)) '())
     ("Space checks a checkbox" '("main" "news") '((:space :text " "))
      '((("main" "news") :change t)))
     ("and again unchecks it" '("main" "news") '((:space :text " ") (:space :text " "))
      '((("main" "news") :change t) (("main" "news") :change nil)))
     ("Enter on a checkbox is nothing" '("main" "news") '((:enter)) '())
     ("typing changes a text input, a key at a time" '("main" "name")
      '((:a :text "A" :modifiers (:shift)) (:d :text "d") (:a :text "a"))
      '((("main" "name") :change "A") (("main" "name") :change "Ad")
        (("main" "name") :change "Ada")))
     ("Backspace deletes" '("main" "name") '((:a :text "a") (:b :text "b") (:backspace))
      '((("main" "name") :change "a") (("main" "name") :change "ab")
        (("main" "name") :change "a")))
     ("a space is typed" '("main" "name") '((:a :text "a") (:space :text " "))
      '((("main" "name") :change "a") (("main" "name") :change "a ")))
     ("Enter submits a text input with its text" '("main" "name") '((:h :text "h") (:enter))
      '((("main" "name") :change "h") (("main" "name") :submit "h")))
     ("Enter on an empty text input submits the empty string" '("main" "name") '((:enter))
      '((("main" "name") :submit "")))
     ("an arrow in a text input moves the cursor: no event" '("main" "name")
      '((:a :text "a") (:arrow-left)) '((("main" "name") :change "a")))
     ("a number input reports its text" '("main" "age") '((:digit-3 :text "3") (:digit-6 :text "6"))
      '((("main" "age") :change "3") (("main" "age") :change "36")))
     ("ArrowDown takes the next option" '("main" "color") '((:arrow-down))
      '((("main" "color") :change "g")))
     ("ArrowDown twice" '("main" "color") '((:arrow-down) (:arrow-down))
      '((("main" "color") :change "g") (("main" "color") :change "b")))
     ("ArrowUp at the first option is nothing" '("main" "color") '((:arrow-up)) '())
     ("ArrowDown stops at the last option" '("main" "color")
      '((:arrow-down) (:arrow-down) (:arrow-down))
      '((("main" "color") :change "g") (("main" "color") :change "b")))
     ("Enter opens a details" '("main" "more") '((:enter))
      '((("main" "more") :toggle t)))
     ("Space closes it again" '("main" "more") '((:enter) (:space :text " "))
      '((("main" "more") :toggle t) (("main" "more") :toggle nil)))
     ("ArrowRight selects the next tab" '("main" "tabs") '((:arrow-right))
      '((("main" "tabs") :select "about")))
     ("ArrowLeft at the first tab is nothing" '("main" "tabs") '((:arrow-left)) '())
     ("ArrowRight then ArrowLeft" '("main" "tabs") '((:arrow-right) (:arrow-left))
      '((("main" "tabs") :select "about") (("main" "tabs") :select "people")))
     ("Enter activates the table's cursor row: its index" '("main" "tabs" "people")
      '((:enter)) '((("main" "tabs" "people") :activate 0)))
     ("ArrowDown moves the row cursor" '("main" "tabs" "people") '((:arrow-down) (:enter))
      '((("main" "tabs" "people") :activate 1)))
     ("the row cursor stops at the last row" '("main" "tabs" "people")
      '((:arrow-down) (:arrow-down) (:arrow-up) (:arrow-up) (:arrow-up) (:enter))
      '((("main" "tabs" "people") :activate 0)))
     ("Space sorts by the cursor column" '("main" "tabs" "people") '((:space :text " "))
      '((("main" "tabs" "people") :sort "name")))
     ("and again sorts it downwards" '("main" "tabs" "people")
      '((:space :text " ") (:space :text " "))
      '((("main" "tabs" "people") :sort "name") (("main" "tabs" "people") :sort "-name")))
     ("a column that is not sortable does not sort" '("main" "tabs" "people")
      '((:arrow-right) (:space :text " ")) '())
     ("Enter in a textarea is a new line" '("main" "notes")
      '((:a :text "a") (:enter) (:b :text "b"))
      (list '(("main" "notes") :change "a")
            (list '("main" "notes") :change (format nil "a~%"))
            (list '("main" "notes") :change (format nil "a~%b")))))
  (testing title
    (let ((run (start (controls))))
      (ok (focus-on run path))
      (ok (equal (loop for arguments in keys append (apply #'press run arguments))
                 expected)))))

(deftest events-reach-the-program
  (let* ((program (controls))
         (run (start program)))
    (press run :enter)
    (focus-on run '("main" "name"))
    (type-text run "Al")
    (press run :enter)
    (focus-on run '("main" "tabs" "people"))
    (press run :arrow-down)
    (press run :enter)
    (ok (equal (program-log program)
               '(:go (:set :name "A") (:set :name "Al") (:sent "Al") (:picked 1))))
    (ok (shows-p run "Name: Al"))))

(deftest table-pages
  (let* ((program (window-of (people-table :page 1 :page-size 1 :on-page '(:page))))
         (run (start program)))
    (ok (equal (press run :page-down) '((("main" "people") :page 2))))
    (ok (null (press run :page-up)) "already on the first page (the view still says 1)"))
  (let ((run (start (window-of (people-table :page 2 :page-size 1 :on-page '(:page))))))
    (ok (null (press run :page-down)) "no page after the last")
    (ok (equal (press run :page-up) '((("main" "people") :page 1))))))

(deftest a-node-with-no-handler
  ;; the native state follows, as on a native control; the run takes no event
  (let ((run (start (window-of (ui:checkbox "c" :key "c" :label "C")
                               (ui:button "B" :key "b")))))
    (ok (null (press run :space :text " ")))
    (ok (shows-p run "[x] C"))
    (press run :tab)
    (ok (null (press run :enter)))))

(deftest a-paste
  (let ((run (start (controls))))
    (focus-on run '("main" "name"))
    (ok (equal (input run (tui:make-paste-message :text "Grace"))
               '((("main" "name") :change "Grace"))))
    (ok (shows-p run "Name: Grace"))
    (focus-on run '("main" "go"))
    (ok (null (input run (tui:make-paste-message :text "x"))) "a paste on a button is nothing")))

(deftest a-paste-of-lines
  (let ((lines (format nil "Grace~%Hopper~%"))
        (run (start (window-of (list (ui:text-input "one" :key "one" :on-change '(:one))
                                     (ui:textarea "many" :key "many" :on-change '(:many)))))))
    (focus-on run '("main" "one"))
    (ok (equal (input run (tui:make-paste-message :text lines))
               '((("main" "one") :change "GraceHopper")))
        "a field of one line takes no line break, as in a browser")
    (focus-on run '("main" "many"))
    (ok (equal (input run (tui:make-paste-message :text lines))
               `((("main" "many") :change ,lines))))))

(defun form-program (&key on-submit input-submit button-click)
  (program (lambda (model)
             (ui:window
              (list (ui:form (list (ui:text-input "name" :key "name" :label "Name"
                                                         :value (getf model :name)
                                                         :on-change '(:set :name)
                                                         :on-submit input-submit)
                                   (ui:checkbox "news" :key "news" :label "News"
                                                       :checked (getf model :news)
                                                       :on-change '(:set :news))
                                   (ui:submit-button "Save" :key "save" :on-click button-click))
                             :key "f" :on-submit on-submit))
              :key "main" :title "Form"))
           :init '()
           :update #'set-update))

(deftest submitting-a-form
  (testing "Enter in a field with no :on-submit submits the form with its fields"
    (let* ((program (form-program :on-submit '(:saved)))
           (run (start program)))
      (type-text run "Al")
      (ok (equal (press run :enter) '((("main" "f") :submit (:name "Al")))))
      (ok (equal (car (last (program-log program))) '(:saved (:name "Al"))))))
  (testing "a field with its own :on-submit keeps the Enter"
    (let ((run (start (form-program :on-submit '(:saved) :input-submit '(:sent)))))
      (type-text run "Al")
      (ok (equal (press run :enter) '((("main" "f" "name") :submit "Al"))))))
  (testing "the submit button submits the form; a checked checkbox is a field"
    (let ((run (start (form-program :on-submit '(:saved)))))
      (type-text run "Al")
      (press run :tab)
      (press run :space :text " ")
      (press run :tab)
      (ok (equal (uit:ui-tui-focus run) '("main" "f" "save")))
      (ok (equal (press run :enter) '((("main" "f") :submit (:name "Al" :news "on")))))))
  (testing "its own click comes first"
    (let ((run (start (form-program :on-submit '(:saved) :button-click :clicked))))
      (focus-on run '("main" "f" "save"))
      (ok (equal (press run :enter)
                 '((("main" "f" "save") :click) (("main" "f") :submit (:name ""))))))))

(defun every-kind-of-field ()
  "A form with an input of every kind, at several depths; its submit is logged."
  (program (lambda (model)
             (declare (ignore model))
             (ui:window
              (list
               (ui:form
                (list (ui:text-input "name" :key "name" :value "Grace")
                      (ui:stack (list (ui:number-input "Age" :key "age" :value 36)
                                      (ui:fieldset
                                       (list (ui:date-input "born" :key "born" :value "1906-12-09"))
                                       :key "set"))
                                :key "inner")
                      (ui:text-input "empty" :key "empty" :value nil)
                      (ui:textarea "note" :key "note" :value "two words")
                      (ui:select-input "rank" '(("Captain" . "cpt") ("Admiral" . "adm"))
                                       :key "rank" :value "adm")
                      (ui:radio-group "side" '(("Left" . "l") ("Right" . "r"))
                                      :key "side" :value "r")
                      (ui:slider "loud" :key "loud" :value 3 :min 0 :max 10)
                      (ui:combobox "city" nil :label "City" :key "city")
                      (ui:checkbox "on" :key "on" :value "yes" :checked t)
                      (ui:checkbox "off" :key "off" :checked nil)
                      (ui:switch "lit" :key "lit" :checked t)
                      (ui:switch "dark" :key "dark" :checked nil)
                      (ui:submit-button "Send" :key "send"))
                :key "f" :on-submit '(:saved)))
              :key "main" :title "Form"))
           :init '()
           :update #'set-update))

(deftest a-submit-carries-what-the-protocol-says
  ;; the rule is UI-FORM-FIELDS of ui-protocol (#30), as in the headless backend
  (let* ((program (every-kind-of-field))
         (run (start program))
         (other (every-kind-of-field))
         (reference (headless:make-headless-ui other)))
    (focus-on run '("main" "f" "send"))
    (press run :enter)
    (headless:ui-fire reference '("main" "f") :submit)
    (headless:ui-step reference)
    (let ((fields (second (car (last (program-log program))))))
      (ok (equal fields (second (car (last (program-log other))))) "as the headless backend's")
      (ok (equal (subseq fields 0 8)
                 '(:name "Grace" :age 36 :born "1906-12-09" :empty "")))
      (ok (equal '(:on "yes" :lit "on") (last fields 4)) "only what is checked"))))

(deftest the-mouse
  (let ((run (start (controls))))
    (testing "a press on a button clicks it"
      (destructuring-bind (x y w h) (uit:ui-tui-rect run '("main" "go"))
        (declare (ignore h))
        (ok (equal (click run x y) '((("main" "go") :click))))
        (ok (equal (click run (+ x w -1) y) '((("main" "go") :click))) "its last cell too")
        (ok (null (click run (+ x w) y)) "not the cell after it")
        (ok (null (click run x y :right)) "only the left button")
        (ok (null (input run (tui:make-mouse-message :button :left :action :release :x x :y y)))
            "a release is nothing")
        (ok (null (input run (tui:make-mouse-message :button :left :action :motion :x x :y y)))
            "nor a motion")))
    (testing "a press on a disabled button is nothing"
      (destructuring-bind (x y &rest size) (uit:ui-tui-rect run '("main" "off"))
        (declare (ignore size))
        (ok (null (click run x y)))))
    (testing "a press on a checkbox checks it"
      (destructuring-bind (x y &rest size) (uit:ui-tui-rect run '("main" "news"))
        (declare (ignore size))
        (ok (equal (click run x y) '((("main" "news") :change t))))))
    (testing "a press on a text input focuses it"
      (destructuring-bind (x y &rest size) (uit:ui-tui-rect run '("main" "name"))
        (declare (ignore size))
        (ok (null (click run (+ x 8) y)))
        (ok (equal (uit:ui-tui-focus run) '("main" "name")))))
    (testing "a press on a details toggles it"
      (destructuring-bind (x y &rest size) (uit:ui-tui-rect run '("main" "more"))
        (declare (ignore size))
        (ok (equal (click run x y) '((("main" "more") :toggle t))))))
    (testing "a press on a tab label selects that tab"
      (destructuring-bind (x y) (find-on-screen run "About")
        (ok (equal (click run x y) '((("main" "tabs") :select "about"))))
        (ok (equal (uit:ui-tui-focus run) '("main" "tabs")))))
    (testing "a press on the active tab's label only focuses"
      (destructuring-bind (x y) (find-on-screen run "About")
        (ok (null (click run x y)))))
    (testing "a press on nothing is nothing"
      (ok (null (click run 70 20))))))

(deftest the-mouse-on-a-table
  (let ((run (start (window-of (people-table :on-activate '(:picked))))))
    (destructuring-bind (x y) (find-on-screen run "Bob")
      (ok (equal (click run x y) '((("main" "people") :activate 1)))
          "a press on a row activates it"))
    (destructuring-bind (x y) (find-on-screen run "Name")
      (ok (null (click run x y)) "the header row is not a row"))))

(deftest echo
  ;; what the user did is in the native state before the program answers, and
  ;; the run's echo rule is the protocol's: the same script on the headless
  ;; backend leaves the same native tree
  (flet ((same (make-program)
           (let ((run (start (funcall make-program)))
                 (reference (headless:make-headless-ui (funcall make-program))))
             (focus-on run '("main" "name"))
             (type-text run "Al")
             (headless:ui-fire reference '("main" "name") :change "A")
             (headless:ui-step reference)
             (headless:ui-fire reference '("main" "name") :change "Al")
             (headless:ui-step reference)
             (focus-on run '("main" "news"))
             (press run :space :text " ")
             (headless:ui-fire reference '("main" "news") :change t)
             (headless:ui-step reference)
             (values (equal (uit:ui-tui-snapshot run) (headless:ui-snapshot reference))
                     run))))
    (testing "a program that keeps what it is told"
      (multiple-value-bind (same run) (same #'controls)
        (ok same)
        (ok (shows-p run "Name: Al"))
        (ok (shows-p run "[x] News"))))
    (testing "a program that ignores it"
      (ok (same (lambda ()
                  (window-of (ui:text-input "name" :key "name" :label "Name" :on-change :changed)
                             (ui:checkbox "news" :key "news" :label "News"
                                                 :on-change :changed))))))))

(deftest snapshot-is-the-native-tree
  (let ((run (start (controls)))
        (reference (headless:make-headless-ui (controls))))
    (ok (equal (uit:ui-tui-snapshot run) (headless:ui-snapshot reference)))
    (ok (equal (first (first (uit:ui-tui-snapshot run))) 'ui:window))
    (ok (equal (second (first (uit:ui-tui-snapshot run))) "main"))))

(defun shortcuts ()
  (program (lambda (model)
             (declare (ignore model))
             (ui:window
              (list (ui:menu-bar (list (ui:menu "File"
                                                (list (ui:menu-item "Open" :key "open"
                                                                           :shortcut "ctrl+o"
                                                                           :on-click :open)
                                                      (ui:menu-item "Quiet" :key "quiet"
                                                                            :shortcut "Ctrl+q"
                                                                            :on-click :quiet
                                                                            :enabled nil))
                                                :key "file"))
                                 :key "bar")
                    (ui:button "Go" :key "go" :on-click :go)
                    (ui:text-input "q" :key "q" :label "Q" :on-change '(:typed)))
              :key "main" :title "Shortcuts"))
           :subscriptions (lambda (model)
                            (declare (ignore model))
                            (list (ui:shortcut "ctrl+s" :saved)
                                  (ui:shortcut "s" :plain-s)))))

(deftest shortcuts
  (let* ((program (shortcuts))
         (run (start program)))
    (testing "a menu item's chord clicks it, its menu closed"
      (ok (equal (press run :o :modifiers '(:ctrl))
                 '((("main" "bar" "file" "open") :click))))
      (ok (equal (uit:ui-tui-surface run) '("main")) "no menu was opened"))
    (testing "not a disabled item's"
      (ok (null (press run :q :modifiers '(:ctrl)))))
    (testing "a subscribed chord goes to the app"
      (ok (equal (press run :s :modifiers '(:ctrl)) '((nil :shortcut "Ctrl+s"))))
      (ok (equal (press run :s :text "s") '((nil :shortcut "s")))
          "a plain key too, while no text field has the focus"))
    (testing "typing in a text field is not a shortcut"
      (focus-on run '("main" "q"))
      (ok (equal (press run :s :text "s") '((("main" "q") :change "s"))))
      (ok (equal (press run :s :modifiers '(:ctrl)) '((nil :shortcut "Ctrl+s")))
          "a chord with Ctrl still is"))
    (ok (equal (program-log program)
               '(:open :saved :plain-s (:typed "s") :saved)))))

(deftest a-subscription-that-ends
  (let* ((program (program (lambda (model)
                             (declare (ignore model))
                             (ui:window (list (ui:button "Go" :key "go" :on-click :go))
                                        :key "main" :title "T"))
                           :init t
                           :update (lambda (model message)
                                     (declare (ignore model))
                                     (not (eq message :saved)))
                           :subscriptions (lambda (model)
                                            (and model (list (ui:shortcut "Ctrl+s" :saved))))))
         (run (start program)))
    (ok (equal (press run :s :modifiers '(:ctrl)) '((nil :shortcut "Ctrl+s"))))
    (ok (null (press run :s :modifiers '(:ctrl))) "unsubscribed: the chord is free again")
    (ok (equal (program-log program) '(:saved)))))
