(in-package #:ui-backend-tui/tests)

;;; The wider vocabulary of ui-protocol 0.8.0 (slice UN) in a terminal: what
;;; each new node and each new prop looks like, and what keys and mouse do.

(defun arrow (run direction &rest modifiers)
  (press run (ecase direction
               (:down :arrow-down) (:up :arrow-up) (:left :arrow-left) (:right :arrow-right))
         :modifiers modifiers))

(defun press-space (run)
  (press run :space :text " "))

(defun press-on (run string &optional (button :left) (offset 0))
  "A press on the first cell of STRING on the screen, OFFSET cells further."
  (destructuring-bind (x y) (find-on-screen run string)
    (click run (+ x offset) y button)))

(defun prop-of (run key-path prop)
  "PROP of the backend's own native at KEY-PATH."
  (labels ((walk (nodes path)
             (let ((node (find (first path) nodes :key #'second :test #'equal)))
               (if (rest path) (walk (fourth node) (rest path)) node))))
    (cdr (assoc prop (third (walk (uit:ui-tui-snapshot run) key-path))))))

(defun files (&rest options)
  "A list of four rows whose selection is the view's (no program is in the way)."
  (apply #'ui:listbox (list (ui:option "Apple" :key "a" :description "red")
                            (ui:option "Pear" :key "b")
                            (ui:option "Plum" :key "c" :enabled nil)
                            (ui:option "Fig" :key "d"))
         :key "l" (append options '(:initial-selected ()))))

(deftest every-class-is-supported
  (let ((backend (uit:make-ui-tui-backend)))
    (dolist (class '(ui:heading ui:separator ui:progress ui:image ui:icon ui:link
                     ui:item-list ui:toolbar ui:status-bar ui:scroll ui:split ui:slider
                     ui:switch ui:radio-group ui:popover ui:listbox ui:option ui:tree
                     ui:tree-item ui:combobox))
      (ok (ui:backend-supports-p backend class) (princ-to-string class)))
    (let ((capabilities (ui:backend-capabilities backend)))
      (dolist (key '(:tooltip :context-menu :popover))
        (ok (eq t (getf capabilities key))))
      (ok (null (getf capabilities :drag-and-drop))
          "no gesture of a terminal drags a node"))))

(deftest leaves
  (let ((run (start (window-of (ui:heading "Fruit" :key "h" :level 1)
                               (ui:separator :key "s")
                               (ui:progress :key "p" :label "Copy" :value 3 :max 10)
                               (ui:progress :key "q")
                               (ui:image "logo.png" :alt "Logo" :key "i")
                               (ui:icon "save" :label "Saved" :key "c")
                               (ui:item-list (list (ui:text "one") (ui:text "two"))
                                             :ordered t :key "o"))
                    :cols 20 :rows 11)))
    (ok (equal (subseq (screen run) 1 9)
               (list "Fruit"
                     (make-string 20 :initial-element #\─)
                     "Copy: ███░░░░░░░ 30%"
                     "░░░░░░░░░░ …"
                     "▢ Logo" "Saved" "1. one" "2. two")))
    (ok (null (uit:ui-tui-focus-order run)) "none of them takes the focus")))

(deftest a-link
  (let ((run (start (window-of (ui:link "Docs" :key "d" :href "https://example.org/"
                                               :on-click :docs))
                    :cols 40 :rows 5)))
    (ok (equal (screen run) '("T" "Docs" "" "" "https://example.org/"))
        "the address of the focused link is on the status row")
    (ok (equal (press run :enter) '((("main" "d") :click))))
    (ok (equal (press-on run "Docs") '((("main" "d") :click))))))

(deftest bars-wrap
  (let ((run (start (window-of (ui:toolbar (list (ui:button "Open" :key "a")
                                                 (ui:button "Save" :key "b")
                                                 (ui:button "Close" :key "c"))
                                           :key "t")
                               (ui:status-bar (list (ui:text "Ready") (ui:text "UTF-8"))
                                              :key "s"))
                    :cols 20 :rows 6)))
    (ok (equal (subseq (screen run) 1 4)
               '("[ Open ] [ Save ]" "[ Close ]" "Ready  UTF-8")))))

(deftest a-slider
  (let* ((program (program (lambda (model)
                             (list (ui:window
                                    (list (ui:slider "v" :key "v" :label "Volume"
                                                         :value (getf model :v) :min 0 :max 10
                                                         :on-change '(:set :v)))
                                    :key "main" :title "T")))
                           :init '(:v 5) :update #'set-update))
         (run (start program :cols 40 :rows 5)))
    (ok (equal (second (screen run)) "Volume: ━━━━●───── 5"))
    (ok (equal (arrow run :right) '((("main" "v") :change 6))))
    (ok (equal (arrow run :down) '((("main" "v") :change 5))))
    (ok (equal (press run :end) '((("main" "v") :change 10))))
    (ok (null (arrow run :up)) "no event at the end")
    (ok (equal (press run :home) '((("main" "v") :change 0))))
    (ok (equal (click run 17 1) '((("main" "v") :change 10))) "a press on the bar")
    (ok (equal (second (screen run)) "Volume: ━━━━━━━━━● 10"))))

(deftest a-switch-and-a-mixed-checkbox
  (let ((run (start (window-of (ui:switch "d" :key "d" :label "Dark" :initial-checked nil :on-change :dark)
                               (ui:checkbox "m" :key "m" :label "All" :initial-checked :mixed
                                                :on-change :all))
                    :cols 30 :rows 5)))
    (ok (equal (subseq (screen run) 1 3) '("[off] Dark" "[-] All")))
    (ok (equal (press-space run) '((("main" "d") :change t))))
    (ok (shows-p run "[on ] Dark"))
    (ok (equal (press-on run "Dark") '((("main" "d") :change nil))))
    (press run :tab)
    (ok (equal (press-space run) '((("main" "m") :change t))))
    (ok (shows-p run "[x] All"))))

(deftest a-radio-group
  (let ((run (start (window-of (ui:radio-group "s" '(("s" . "Small") ("l" . "Large"))
                                               :key "s" :legend "Size" :initial-value "s"
                                               :on-change :size))
                    :cols 30 :rows 6)))
    (ok (equal (subseq (screen run) 1 4) '("Size" "(•) Small" "( ) Large")))
    (ok (equal (arrow run :down) '((("main" "s") :change "l"))))
    (ok (equal (subseq (screen run) 2 4) '("( ) Small" "(•) Large")))
    (ok (null (arrow run :right)))
    (ok (equal (press-on run "Small") '((("main" "s") :change "s"))))))

(deftest a-split
  (flet ((split (direction)
           (start (window-of (ui:split (list (ui:text "left" :key "a") (ui:text "right" :key "b"))
                                       :key "p" :direction direction :initial-position 50
                                       :on-change :moved))
                  :cols 21 :rows 7)))
    (let ((run (split :horizontal)))
      (ok (equal (second (screen run)) "left      │right"))
      (ok (equal (arrow run :right) '((("main" "p") :change 55))))
      (ok (equal (second (screen run)) "left       │right")))
    (let ((run (split :vertical)))
      (ok (equal (subseq (screen run) 1 4) '("left" "─── 50% ─────────────" "right")))
      (ok (equal (arrow run :up) '((("main" "p") :change 45)))))))

(deftest a-scroll-pane
  (let ((run (start (window-of (ui:scroll (append (loop for i from 1 to 8
                                                        collect (ui:text (format nil "line ~D" i)))
                                                  (list (ui:button "Deep" :key "deep")))
                                          :key "log" :label "Log")
                               (ui:button "After" :key "after"))
                    :cols 20 :rows 12)))
    (flet ((lines () (mapcar (lambda (line) (string-right-trim " │█▲▼" line))
                             (subseq (screen run) 2 7))))
      (ok (equal (lines) '("line 1" "line 2" "line 3" "line 4" "line 5"))
          "half of the content rows")
      (ok (eql (second (find-on-screen run "After")) 7))
      (arrow run :down)
      (ok (equal (first (lines)) "line 2"))
      (press run :end)
      (ok (equal (lines) '("line 5" "line 6" "line 7" "line 8" "[ Deep ]")))
      (press run :home)
      (press run :page-down)
      (ok (equal (first (lines)) "line 5"))
      (press run :home)
      (click run 2 3 :wheel-down)
      (ok (equal (first (lines)) "line 4") "the wheel over it")
      (press run :home)
      (ok (null (find-on-screen run "Deep")))
      (press run :tab)
      (ok (equal (uit:ui-tui-focus run) '("main" "log" "deep")))
      (ok (shows-p run "[ Deep ]") "the focus is scrolled into view")
      (press run :tab)
      (ok (equal (uit:ui-tui-focus run) '("main" "after"))))
    (testing "what is scrolled out takes no press"
      (press run :tab)
      (press run :home)
      (ok (null (click run 2 9))))))

;;; ---- the status of a field ----

(deftest what-is-said-about-a-node
  (let ((run (start (window-of (ui:text-input "c" :key "c" :label "Code" :value "x"
                                                  :error "Too short"
                                                  :description "Six letters")
                               (ui:button "Save" :key "s" :busy t)
                               (ui:text "Loading" :key "t" :busy t))
                    :cols 30 :rows 9)))
    (ok (equal (subseq (screen run) 1 7)
               '("Code: x" "! Too short" "Six letters" "[ Save ] …" "Loading" "…")))
    (ok (equal (press run :tab) '()))
    (ok (equal (uit:ui-tui-focus run) '("main" "s")) "a busy node keeps its actions")))

(deftest a-tooltip
  (let ((run (start (window-of (ui:button "One" :key "a" :tooltip "The first")
                               (files :tooltip "Fruit"))
                    :cols 30 :rows 9)))
    (ok (equal (car (last (screen run))) "The first"))
    (press run :tab)
    (ok (equal (car (last (screen run))) "Fruit") "a row shows that of its list")))

;;; ---- lists ----

(deftest a-listbox
  (let ((run (start (window-of (files :label "Fruit" :on-select :picked :on-activate :opened))
                    :cols 30 :rows 8)))
    (ok (equal (subseq (screen run) 1 6)
               '("Fruit:" "  Apple  red" "  Pear" "  Plum" "  Fig")))
    (ok (null (arrow run :down)) "the cursor is not the selection")
    (ok (equal (press-space run) '((("main" "l") :select ("b")))))
    (ok (shows-p run "✓ Pear"))
    (ok (equal (press run :enter) '((("main" "l") :activate "b"))))
    (arrow run :down)
    (ok (null (press-space run)) "a disabled row is not chosen")
    (ok (null (press run :enter)))
    (press run :end)
    (ok (equal (press-space run) '((("main" "l") :select ("d")))) ":single replaces")
    (press run :home)
    (ok (equal (press run :enter) '((("main" "l") :activate "a"))))
    (testing "the mouse"
      (ok (equal (press-on run "Pear") '((("main" "l") :select ("b")))))
      (ok (equal (press-on run "Pear") '((("main" "l") :activate "b")))
          "a press on the chosen row")
      (ok (null (press-on run "Plum"))))))

(deftest several-rows
  (let ((run (start (window-of (files :selection-mode :multiple :on-select :picked))
                    :cols 30 :rows 8)))
    (ok (equal (press-space run) '((("main" "l") :select ("a")))))
    (press run :end)
    (ok (equal (press-space run) '((("main" "l") :select ("a" "d")))) "in the order of choosing")
    (ok (equal (press-space run) '((("main" "l") :select ("a")))) "and out again")
    (press run :home)
    (press-space run)
    (press-space run)
    (ok (equal (arrow run :down :shift) '((("main" "l") :select ("a" "b")))))
    (ok (null (arrow run :down :shift)) "the disabled row adds nothing")
    (ok (equal (arrow run :down :shift) '((("main" "l") :select ("a" "b" "d")))))
    (press run :home)
    (press-space run)
    (ok (equal (press run :a :modifiers '(:ctrl)) '((("main" "l") :select ("a" "b" "d")))))))

(deftest no-selection
  (let ((run (start (window-of (files :selection-mode :none :on-activate :opened))
                    :cols 30 :rows 8)))
    (ok (equal (second (screen run)) "Apple  red") "no column for the choice")
    (ok (null (press-space run)))
    (ok (equal (press-on run "Pear") '((("main" "l") :activate "b"))))))

(deftest a-refused-selection
  (let ((run (start (window-of (files :on-select :picked))
                    :cols 30 :rows 8
                    :event-rules (append (ui:ui-event-rules)
                                         '((logic:rule (:refused ?e 45 :selection)
                                            :- (:selects-key ?e "b")))))))
    (press-space run)
    (arrow run :down)
    (ok (null (press-space run)))
    (ok (shows-p run "✓ Apple") "the choice is what it was")
    (ok (not (shows-p run "✓ Pear")))))

(defun numbers (model)
  (list (ui:window
         (list (ui:listbox (loop for i from (getf model :offset) below (+ 3 (getf model :offset))
                                                collect (ui:option (format nil "row ~D" i) :key i))
                           :key "l" :total 8 :offset (getf model :offset) :on-range :range
                           :on-select :picked))
         :key "main" :title "T")))

(deftest a-window-of-rows
  (let ((run (start (program #'numbers
                             :init '(:offset 0)
                             :update (lambda (model message)
                                       (if (eq (first message) :range)
                                           (list :offset (second message))
                                           model)))
                    :cols 30 :rows 8)))
    (ok (shows-p run "rows 1-3 of 8"))
    (arrow run :down)
    (arrow run :down)
    (ok (equal (arrow run :down) '((("main" "l") :range 2 3))) "past the edge: the rows beyond")
    (ok (shows-p run "rows 3-5 of 8"))
    (ok (equal (press-space run) '((("main" "l") :select (3)))) "and the cursor is on the next one")
    (arrow run :up)
    (ok (equal (arrow run :up) '((("main" "l") :range 0 3))))
    (ok (equal (press-space run) '((("main" "l") :select (1)))))))

(deftest a-tree
  (let* ((program
           (program
            (lambda (model)
              (list (ui:window
                     (list (ui:tree
                            (list (ui:tree-item "src" (list (ui:tree-item "a.lisp" nil :key "a")
                                                            (ui:tree-item "b.lisp" nil :key "b"))
                                                :key "src" :initial-expanded nil)
                                  (ui:tree-item "lazy"
                                                (loop for i below (getf model :lazy)
                                                      collect (ui:tree-item "kid" nil :key i))
                                                :key "lazy" :total nil
                                                :expanded (getf model :open)
                                                :on-toggle '(:set :open)
                                                :on-range :kids))
                            :key "t" :on-select :picked :on-activate :opened :initial-selected '()))
                     :key "main" :title "T")))
            :init '(:lazy 0 :open nil)
            :update (lambda (model message)
                      (if (eq (first message) :kids)
                          (list :lazy 2 :open t)
                          (set-update model message)))))
         (run (start program :cols 30 :rows 9)))
    (ok (equal (subseq (screen run) 1 3) '("  ▸ src" "  ▸ lazy")))
    (arrow run :right)
    (ok (equal (subseq (screen run) 1 5)
               '("  ▾ src" "      a.lisp" "      b.lisp" "  ▸ lazy"))
        "the view owns it: no handler is needed")
    (arrow run :right)
    (ok (equal (press-space run) '((("main" "t") :select (("src" "a"))))))
    (ok (shows-p run "✓     a.lisp"))
    (ok (equal (press run :enter) '((("main" "t") :activate ("src" "a")))))
    (arrow run :left)
    (ok (equal (press run :enter) '((("main" "t") :activate ("src")))) "to the parent")
    (arrow run :left)
    (ok (equal (subseq (screen run) 1 4) '("  ▸ src" "  ▸ lazy" "")))
    (testing "a lazy item asks for its children"
      (arrow run :down)
      (ok (equal (arrow run :right) '((("main" "t" "lazy") :toggle t)
                                      (("main" "t" "lazy") :range 0 20))))
      (ok (equal (subseq (screen run) 1 5)
                 '("  ▸ src" "  ▾ lazy" "      kid" "      kid"))))
    (testing "the mouse"
      (press-on run "▸ src")
      (ok (shows-p run "a.lisp"))
      (ok (equal (press-on run "b.lisp") '((("main" "t") :select (("src" "b")))))))))

(deftest a-table-with-a-selection
  (let ((run (start (window-of (people-table :selection-mode :multiple :initial-selected '()
                                             :on-select :picked :on-activate :opened
                                             :on-sort :sorted))
                    :cols 30 :rows 8)))
    (arrow run :down)
    (ok (equal (press-space run) '((("main" "people") :select (1)))))
    (ok (eql 0 (search "✓  Bob" (row-of run "Bob"))))
    (ok (equal (press run :enter) '((("main" "people") :activate 1))))
    (ok (equal (press-on run "Ada") '((("main" "people") :select (1 0)))))
    (ok (eq :sort (second (first (press run :s :text "s")))) "s sorts")))

;;; ---- the combobox ----

(defun fruit (model)
  (list (ui:window
         (list (ui:combobox "f" (loop for name in '("Apple" "Apricot" "Fig")
                                      when (search (string-downcase (getf model :text))
                                                   (string-downcase name))
                                        collect (ui:option name :key (string-downcase name)))
                            :key "f" :label "Fruit" :value (getf model :value)
                            :text (getf model :text) :free (getf model :free)
                            :on-change '(:set :value) :on-search '(:set :text))
               (ui:button "Next" :key "n"))
         :key "main" :title "T")))

(defun fruit-field (text)
  (format nil "Fruit: ~12A ▾" text))

(deftest a-combobox
  (let ((run (start (program #'fruit :init '(:text "" :value nil) :update #'set-update)
                    :cols 30 :rows 9)))
    (ok (equal (subseq (screen run) 1 3) (list (fruit-field "") "[ Next ]")))
    (testing "typing opens the list and searches"
      (ok (equal (type-text run "ap") '((("main" "f") :search "a") (("main" "f") :search "ap"))))
      (ok (shows-p run "│  Apple"))
      (ok (not (shows-p run "Fig"))))
    (testing "the arrows and Enter choose"
      (arrow run :down)
      (ok (equal (press run :enter) '((("main" "f") :change "apricot"))))
      (ok (equal (second (screen run)) (fruit-field "Apricot")))
      (ok (shows-p run "[ Next ]") "the list is closed"))
    (testing "ArrowDown opens it on the chosen one, Escape closes it"
      (ok (null (arrow run :down)))
      (ok (shows-p run "✓ Apricot"))
      (ok (null (press run :escape)))
      (ok (not (shows-p run "✓ Apricot"))))
    (testing "the mouse"
      (press-on run "Fruit")
      (ok (equal (press-on run "Apple") '((("main" "f") :change "apple")))))
    (testing "the focus that leaves closes it"
      (arrow run :down)
      (press run :tab)
      (ok (equal (uit:ui-tui-focus run) '("main" "n")))
      (ok (not (shows-p run "✓"))))))

(deftest a-free-combobox
  (let ((run (start (program #'fruit :init '(:text "" :value nil :free t) :update #'set-update)
                    :cols 30 :rows 9)))
    (type-text run "kiwi")
    (ok (equal (press run :enter) '((("main" "f") :change "kiwi"))))
    (ok (equal (second (screen run)) (fruit-field "kiwi")))))

;;; ---- what floats ----

(defun with-popover (&rest options)
  (program (lambda (model)
             (list (ui:window
                    (list* (ui:button "Info" :key "i" :on-click '(:set :up t))
                           (ui:button "Other" :key "o" :on-click :other)
                           (when (getf model :up)
                             (list (apply #'ui:popover (list (ui:button "Inside" :key "in"))
                                          :key "pop" :on-close '(:set :up nil) options))))
                    :key "main" :title "T")))
           :init '(:up nil) :update #'set-update))

(deftest a-popover
  (let ((run (start (with-popover :anchor "i") :cols 30 :rows 9)))
    (press run :enter)
    (ok (equal (subseq (screen run) 1 5)
               '("[ Info ]" "┌──────────┐" "│[ Inside ]│" "└──────────┘"))
        "under its anchor, over the flow")
    (ok (equal (uit:ui-tui-focus run) '("main" "pop" "in")) "the focus goes in")
    (press run :tab)
    (ok (equal (uit:ui-tui-focus run) '("main" "i")) "and is not held")
    (ok (equal (press run :escape) '((("main" "pop") :close))))
    (ok (not (shows-p run "Inside")))
    (press run :enter)
    (press run :escape)
    (ok (equal (uit:ui-tui-focus run) '("main" "i")) "back where it was")
    (testing "a press outside closes it and goes on; one on the anchor does not close it"
      (press run :enter)
      (ok (equal (press-on run "Info") '((("main" "i") :click))))
      (ok (equal (mapcar #'second (click run 20 6)) '(:close))))))

(deftest how-a-popover-is-dismissed
  (flet ((up (dismiss)
           (let ((run (start (with-popover :anchor "i" :dismiss dismiss) :cols 30 :rows 9)))
             (press run :enter)
             run)))
    (ok (null (click (up :request) 20 6)))
    (ok (press (up :request) :escape))
    (ok (null (click (up :none) 20 6)))
    (ok (null (press (up :none) :escape)))))

(deftest how-a-dialog-is-dismissed
  (flet ((up (dismiss)
           (start (window-of (ui:dialog (list (ui:button "Ok" :key "ok"))
                                        :key "d" :title "Sure?" :on-close :closed
                                        :dismiss dismiss))
                  :cols 40 :rows 9)))
    (ok (press (up :request) :escape))
    (ok (null (click (up :request) 0 0)))
    (ok (null (press (up :none) :escape)))
    (ok (click (up :any) 0 0))))

(deftest a-context-menu
  (let* ((program (window-of (ui:button "One" :key "a" :context-menu "ctx")
                             (files :context-menu "ctx")
                             (ui:text "plain" :key "p")
                             (ui:menu "Row" (list (ui:menu-item "Small" :key "s" :kind :radio
                                                                         :checked t)
                                                  (ui:menu-item "Bold" :key "b" :kind :check
                                                                        :checked t
                                                                        :on-click :bold))
                                      :key "ctx" :on-open :opened)))
         (run (start program :cols 40 :rows 14)))
    (ok (not (shows-p run "Small")))
    (ok (equal (press run :f10 :modifiers '(:shift)) '((("main" "ctx") :open ("main" "a"))))
        "the program is told the node")
    (ok (equal (mapcar (lambda (line) (subseq line 0 9)) (subseq (screen run) 2 6))
               '("┌───────┐" "│• Small│" "│✓ Bold │" "└───────┘")))
    (arrow run :down)
    (ok (equal (press run :enter) '((("main" "ctx" "b") :click))))
    (ok (equal (uit:ui-tui-surface run) '("main")) "and it is closed")
    (testing "the right button, on a row of the list: the list has the menu"
      (ok (equal (press-on run "Pear" :right) '((("main" "ctx") :open ("main" "l")))))
      (press run :escape)
      (ok (not (shows-p run "Small"))))
    (testing "a press elsewhere only closes it"
      (press-on run "One" :right)
      (ok (null (click run 30 1)))
      (ok (not (shows-p run "Small"))))
    (ok (null (press-on run "plain" :right)) "no menu, nothing")
    (ok (equal (press run :f8) '((("main" "ctx") :open ("main" "a")))) "F8 is the other key")))

;;; ---- what the view owns ----

(deftest a-form-with-the-new-fields
  (let ((run (start (window-of (ui:form (list (ui:switch "off")
                                              (ui:switch "on" :initial-checked t)
                                              (ui:slider "n" :value 3)
                                              (ui:radio-group "r" '("a" "b") :value "b")
                                              (ui:submit-button "Go" :key "go"))
                                        :key "f" :on-submit :sent))
                    :cols 40 :rows 12)))
    (ok (equal (press-on run "Go") '((("main" "f") :submit (:on "on" :n 3 :r "b"))))
        "a switch that is off is left out, as a checkbox is")))

(deftest floats-in-a-dialog
  (let ((run (start (window-of (ui:dialog (list (ui:text "Pick" :key "t")
                                                (ui:combobox "c" (list (ui:option "Red" :key "r")
                                                                       (ui:option "Blue" :key "b"))
                                                             :key "c" :on-change :colour))
                                          :key "d" :title "Colour" :on-close :closed))
                    :cols 40 :rows 7)))
    (arrow run :down)
    (ok (shows-p run "│  Red") "the list has a place where the screen ends")
    (ok (shows-p run "│  Blue"))
    (ok (null (press run :escape)) "Escape closes the list first")
    (ok (not (shows-p run "Blue")))
    (ok (equal (press run :escape) '((("main" "d") :close))))))

(deftest view-owned-values
  (let* ((program (program (lambda (model)
                             (list (ui:window
                                    (unless (getf model :gone)
                                      (list (ui:slider "v" :key "v" :initial-value 5 :max 10)
                                            (files :initial-selected '("b"))
                                            (ui:text-input "n" :key "n" :initial-value "Ada")))
                                    :key "main" :title "T")))
                           :init '(:gone nil) :update #'set-update))
         (run (start program :cols 40 :rows 9)))
    (ok (eql (prop-of run '("main" "v") :value) 5))
    (ok (shows-p run "✓ Pear"))
    (ok (shows-p run "Ada"))
    (arrow run :right)
    (ok (equal (ui:ui-node-state '("main" "v") :run run) '(:value 6)) "with no handler")
    (testing "a node built again gets the value of the record"
      (dolist (gone '(t nil))
        (ui:ui-send (list :set :gone gone) run)
        (ui:ui-run-step run))
      (ok (eql (prop-of run '("main" "v") :value) 6)))))

;;; ---- an agent, and read-only ----

(deftest an-agent-works-the-new-nodes
  (let ((run (start (program #'fruit :init '(:text "" :value nil) :update #'set-update)
                    :cols 30 :rows 9 :agent-access :act)))
    (ui:ui-act '("main" "f") :search :value "fi" :run run)
    (ok (shows-p run "Fruit: fi"))
    (ui:ui-act '("main" "f") :change :value "fig" :run run)
    (ok (shows-p run "Fruit: Fig"))))

(defun drop-run (&rest rules)
  (start (program (lambda (model)
                    (list (ui:window
                           (append (unless (getf model :gone)
                                     (list (ui:text "a.txt" :key "a" :drag '(:file "a"))))
                                   (list (ui:text "b.txt" :key "b" :drag '(:file "b") :on-drop :dropped)
                                         (ui:card (list (ui:text "Archive")) :key "to"
                                                                             :on-drop :dropped)))
                           :key "main" :title "T")))
                  :init '(:gone nil) :update #'set-update)
         :cols 30 :rows 9 :agent-access :act
         :event-rules (append (ui:ui-event-rules) rules)))

(defun agent-drop (run key)
  "The agent drops the node KEY on the card -> :DROPPED, or why it may not."
  (handler-case (progn (ui:ui-act '("main" "to") :drop :value `(("main" ,key) :on) :run run)
                  :dropped)
    (ui:ui-not-actionable (condition) (ui:ui-error-reason condition))))

(deftest an-agent-drops
  ;; no key and no mouse gesture drags a node here: only an agent's drop comes
  (testing "a program with no rule of its own"
    (ok (eq (agent-drop (drop-run) "a") :dropped)))
  (testing "a rule on the source"
    (let ((run (drop-run '(logic:rule (:refused ?e 45 :locked)
                           :- (:drop ?e ?source ?position) (:handler ?source :drop)))))
      (ok (eq (agent-drop run "a") :dropped) "lets one through")
      (ok (not (eq (agent-drop run "b") :dropped)) "and refuses the other")))
  (testing "a source that is gone"
    (let ((run (drop-run)))
      (ui:ui-send '(:set :gone t) run)
      (ui:ui-run-step run)
      (ok (eq (agent-drop run "a") :not-draggable)))))

(deftest read-only-controls
  (let ((run (start (window-of (ui:slider "v" :key "v" :value 5 :read-only t :on-change :v)
                               (ui:switch "d" :key "d" :read-only t :on-change :d)
                               (ui:radio-group "r" '("a" "b") :key "r" :value "a" :read-only t
                                                              :on-change :r)
                               (ui:combobox "c" (list (ui:option "A" :key "a")) :key "c"
                                                                               :read-only t
                                                                               :on-change :c
                                                                               :on-search :s))
                    :cols 30 :rows 12)))
    (ok (null (arrow run :right)))
    (press run :tab)
    (ok (null (press-space run)))
    (press run :tab)
    (ok (null (arrow run :down)))
    (press run :tab)
    (ok (equal (uit:ui-tui-focus run) '("main" "c")) "they take the focus")
    (ok (null (type-text run "x")))
    (arrow run :down)
    (ok (null (press run :enter)))))

;;; ---- secrets ----

(deftest secret-controls-tell-nothing
  (flet ((shown (value chosen)
           (let ((run (start (window-of
                              (ui:stack (list (ui:slider "v" :key "v" :label "Level" :value value
                                                             :max 10)
                                              (ui:switch "s" :key "s" :checked (> value 5))
                                              (ui:progress :key "p" :value value :max 10)
                                              (ui:radio-group "r" '(("a" . "No") ("b" . "Ok"))
                                                              :key "r" :value chosen)
                                              (ui:listbox (list (ui:option "No" :key "a")
                                                                (ui:option "Ok" :key "b"))
                                                          :key "l" :selected (list chosen))
                                              (ui:link "go" :key "k" :href "https://secret.example/"))
                                        :key "st" :a11y '(:secret t)))
                             :cols 40 :rows 20 :agent-access :act)))
             (loop repeat 5 do (press run :tab))
             (list (screen run)
                   (ui:ui-capture '("main") :run run)))))
    (let ((one (shown 2 "a"))
          (other (shown 9 "b")))
      (ok (equal one other) "neither the value nor the choice shows")
      (ok (notany (lambda (line) (search "secret.example" line)) (first one))))))

(deftest a-capture-does-not-scroll-a-pane
  (let ((run (start (window-of (ui:scroll (list (ui:listbox (loop for i below 20
                                                                  collect (ui:option (format nil "row ~D" i)
                                                                                     :key i))
                                                            :key "l" :a11y '(:secret t))
                                                (ui:text "End" :key "e"))
                                          :key "p"))
                    :cols 20 :rows 12 :agent-access :act)))
    (press run :end)
    (let ((before (screen run)))
      (ok (shows-p run "End"))
      (ui:ui-capture '("main") :run run)
      (press run :tab :modifiers '(:shift))
      (press run :tab :modifiers '(:shift))
      (ok (equal (screen run) before)))))
