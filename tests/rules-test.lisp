(in-package #:ui-backend-tui/tests)

;;; The rule set as data (brief: "Rules"), the chord of a key message, and a
;;; backend made with other rules.

(defparameter +scene+
  '((:node 1 :window) (:child 0 1) (:position 1 0) (:enabled 1) (:visible 1) (:current 1)
    (:node 2 :text) (:child 1 2) (:position 2 1) (:enabled 2) (:visible 2)
    (:node 3 :button) (:child 1 3) (:position 3 2) (:enabled 3) (:visible 3)
    ;; a disabled button
    (:node 4 :button) (:child 1 4) (:position 4 3) (:visible 4)
    (:node 5 :text-input) (:child 1 5) (:position 5 4) (:enabled 5) (:visible 5)
    ;; a closed details with a button inside
    (:node 6 :details) (:child 1 6) (:position 6 5) (:enabled 6) (:visible 6)
    (:node 7 :button) (:child 6 7) (:position 7 6) (:enabled 7) (:visible 7)
    ;; a menu bar with one menu and one item with a shortcut
    (:node 8 :menu-bar) (:child 1 8) (:position 8 7) (:enabled 8) (:visible 8)
    (:node 9 :menu) (:child 8 9) (:position 9 8) (:enabled 9) (:visible 9)
    (:node 10 :menu-item) (:child 9 10) (:position 10 9) (:enabled 10) (:visible 10)
    (:shortcut 10 "Ctrl+o")
    (:subscribed "Ctrl+s"))
  "Facts as the backend gives them: one window on screen.")

(defparameter +alert-facts+
  '((:node 11 :alert) (:child 1 11) (:position 11 10) (:enabled 11) (:visible 11)))

(defun answers (pattern facts &optional assume)
  (logic:query (logic:make-program :rules (uit:ui-tui-rules) :facts facts) pattern
               :assume assume))

(defun values-of (variable pattern facts &optional assume)
  (sort (mapcar (lambda (answer) (cdr (assoc variable answer)))
                (answers pattern facts assume))
        #'<))

(defun judged (facts assume)
  "-> (ACTION HANDLE) of the intent of the lowest rank, or NIL."
  (let ((best nil))
    (dolist (answer (answers '(:intent ?rank ?action ?handle) facts assume))
      (when (or (null best) (< (cdr (assoc '?rank answer)) (cdr (assoc '?rank best))))
        (setf best answer)))
    (and best (list (cdr (assoc '?action best)) (cdr (assoc '?handle best))))))

(deftest rules-are-data
  (let ((rules (uit:ui-tui-rules)))
    (ok (consp rules))
    (ok (every (lambda (rule) (and (consp rule) (eq (first rule) 'logic:rule))) rules))
    (ok (equal rules (uit:ui-tui-rules)))
    (ok (not (eq rules (uit:ui-tui-rules))) "a fresh list each time")
    (ok (not (eq (first rules) (first (uit:ui-tui-rules)))) "fresh rule forms too")))

(deftest rules-derive-surface-and-focus-order
  (ok (equal (values-of '?h '(:top ?h) +scene+) '(1)))
  (ok (equal (values-of '?h '(:focus-order ?n ?h) +scene+) '(3 5 6))
      "focusable kinds only; not the disabled button, not under the closed details, not in the closed menu")
  (ok (equal (values-of '?h '(:focus-order ?n ?h) (append '((:expanded 6)) +scene+))
             '(3 5 6 7))
      "an open details shows its children")
  (ok (equal (values-of '?h '(:top ?h) (append '((:open 9)) +scene+)) '(9))
      "an open menu is on top")
  (ok (equal (values-of '?h '(:focus-order ?n ?h) (append '((:open 9)) +scene+)) '(10))
      "an open menu holds the focus order")
  (ok (equal (values-of '?h '(:top ?h) (append +alert-facts+ +scene+)) '(11)))
  (ok (equal (values-of '?h '(:focus-order ?n ?h) (append +alert-facts+ +scene+)) '(11))
      "an alert on top is its own only entry")
  (ok (equal (values-of '?h '(:top ?h) (append '((:open 9)) +alert-facts+ +scene+)) '(9))
      "rank 50 beats rank 40"))

(deftest-parametrize rules-judge-a-message
    ((title extra assume expected)
     :rows
     (quote
      (("Enter on the focused button clicks it"
        () ((:focus 3) (:key "Enter")) (:click 3))
       ("Space too"
        () ((:focus 3) (:key "Space") (:plain 1)) (:click 3))
       ("Tab is global"
        () ((:focus 3) (:key "Tab")) (:focus-next 0))
       ("Shift+Tab"
        () ((:focus 3) (:key "Shift+Tab")) (:focus-previous 0))
       ("a plain key on a text field edits it"
        () ((:focus 5) (:key "x") (:plain 1)) (:edit 5))
       ("Enter on a text field submits"
        () ((:focus 5) (:key "Enter")) (:submit 5))
       ("a plain key on a button does nothing"
        () ((:focus 3) (:key "x") (:plain 1)) nil)
       ("a menu item's shortcut clicks it"
        () ((:focus 3) (:key "Ctrl+o")) (:click 10))
       ("a subscribed shortcut goes to the app"
        () ((:focus 3) (:key "Ctrl+s")) (:shortcut 0))
       ("a paste goes to the focused text field"
        () ((:focus 5) (:paste 1)) (:edit 5))
       ("a paste on a button does nothing"
        () ((:focus 3) (:paste 1)) nil)
       ("a left press on a button clicks it"
        () ((:focus 5) (:mouse :left 3)) (:click 3))
       ("a left press on a disabled button does nothing"
        () ((:focus 5) (:mouse :left 4)) nil)
       ("a left press on a text field focuses it"
        () ((:focus 3) (:mouse :left 5)) (:focus 5))
       ("the wheel scrolls wherever it is"
        () ((:focus 3) (:mouse :wheel-down 2)) (:scroll-down 0))
       ("F10 goes to the menu bar"
        () ((:focus 3) (:key "F10")) (:menu-bar 0))
       ("F6 switches windows"
        () ((:focus 3) (:key "F6")) (:window-next 0))
       ("Ctrl+c closes the window"
        () ((:focus 3) (:key "Ctrl+c")) (:close-window 0))
       ("Escape closes an open menu"
        ((:open 9)) ((:focus 10) (:key "Escape")) (:close-menu 9))
       ("Enter in an open menu clicks the item"
        ((:open 9)) ((:focus 10) (:key "Enter")) (:click 10))
       ("ArrowDown in an open menu moves the focus"
        ((:open 9)) ((:focus 10) (:key "ArrowDown")) (:focus-next 9))
       ("Enter on an alert dismisses it"
        ((:node 11 :alert) (:child 1 11) (:position 11 10) (:enabled 11) (:visible 11))
        ((:focus 11) (:key "Enter")) (:dismiss 11))
       ("Escape on an alert closes it"
        ((:node 11 :alert) (:child 1 11) (:position 11 10) (:enabled 11) (:visible 11))
        ((:focus 11) (:key "Escape")) (:close 11))
       ("a modal surface stops menu shortcuts"
        ((:node 11 :alert) (:child 1 11) (:position 11 10) (:enabled 11) (:visible 11))
        ((:focus 11) (:key "Ctrl+o")) nil)
       ("but not Ctrl+c"
        ((:node 11 :alert) (:child 1 11) (:position 11 10) (:enabled 11) (:visible 11))
        ((:focus 11) (:key "Ctrl+c")) (:close-window 0))
       ("and the menu bar, the tray and the window switch"
        ((:node 11 :alert) (:child 1 11) (:position 11 10) (:enabled 11) (:visible 11))
        ((:focus 11) (:key "F10")) nil))))
  (testing title
    (ok (equal (judged (append extra +scene+) assume) expected))))

(deftest-parametrize chord-of-a-key-message
    ((key-arguments expected)
     :rows
     (quote
      (((:enter) "Enter")
       ((:escape) "Escape")
       ((:backspace) "Backspace")
       ((:tab) "Tab")
       ((:tab :modifiers (:shift)) "Shift+Tab")
       ((:space :text " ") "Space")
       ((:arrow-up) "ArrowUp")
       ((:arrow-left) "ArrowLeft")
       ((:page-up) "PageUp")
       ((:page-down) "PageDown")
       ((:home) "Home")
       ((:end) "End")
       ((:insert) "Insert")
       ((:delete) "Delete")
       ((:f1) "F1")
       ((:f12) "F12")
       ((:f6 :modifiers (:shift)) "Shift+F6")
       ((:a :text "a") "a")
       ((:a :text "A" :modifiers (:shift)) "Shift+a")
       ((:o :modifiers (:ctrl)) "Ctrl+o")
       ((:z :modifiers (:ctrl :alt)) "Ctrl+Alt+z")
       ((:s :modifiers (:super :alt)) "Alt+Meta+s")
       ((:enter :modifiers (:shift :alt :ctrl)) "Ctrl+Alt+Shift+Enter")
       ((:digit-0 :text "0") "0")
       ((:digit-1 :text "1") "1")
       ((:equal :text "+") "Plus")
       ((:minus :text "-") "-")
       ((:slash :text "/") "/")
       ((:comma :text "," :modifiers (:ctrl)) "Ctrl+,")
       ((:f13) nil)
       ((:unidentified) nil))))
  (ok (equal (uit:ui-tui-chord (apply #'key key-arguments)) expected)))

(deftest chords-are-canonical
  ;; what UI-TUI-CHORD gives is a fixed point of CANVAS:KEY-CHORD, so a
  ;; program's shortcut strings and the terminal's keys meet
  (dolist (arguments '((:o :modifiers (:ctrl)) (:tab :modifiers (:shift))
                       (:enter :modifiers (:shift :alt :ctrl)) (:f6) (:space :text " ")))
    (let ((chord (uit:ui-tui-chord (apply #'key arguments))))
      (ok (equal chord (canvas:key-chord chord))))))

(defun one-button ()
  (static (ui:window (list (ui:text-input "q" :key "q" :label "Q")
                           (ui:button "Go" :key "go" :on-click :go))
                     :key "main" :title "Rules")))

(deftest backend-keeps-its-rules
  (ok (equal (uit:ui-tui-backend-rules (uit:make-ui-tui-backend)) (uit:ui-tui-rules)))
  (let ((rules (list '(logic:rule (:global "F2" :focus-next)))))
    (ok (eq (uit:ui-tui-backend-rules (uit:make-ui-tui-backend :rules rules)) rules))))

(deftest a-backend-with-other-rules
  (testing "the default rules"
    (let ((run (start (one-button))))
      (ok (equal (uit:ui-tui-focus run) '("main" "q")))
      (ok (null (press run :f2)))
      (press run :tab)
      (ok (equal (uit:ui-tui-focus run) '("main" "go")))))
  (testing "a rule added below the default ranks wins"
    (let ((run (start (one-button)
                      :rules (append (uit:ui-tui-rules)
                                     (list '(logic:rule (:intent 5 :click ?h)
                                             :- (:key "F2") (:node ?h :button)))))))
      (ok (equal (press run :f2) '((("main" "go") :click))))
      (ok (equal (uit:ui-tui-focus run) '("main" "q")))))
  (testing "a rule taken out is gone"
    (let ((run (start (one-button)
                      :rules (remove '(logic:rule (:global "Tab" :focus-next))
                                     (uit:ui-tui-rules) :test #'equal))))
      (ok (null (press run :tab)))
      (ok (equal (uit:ui-tui-focus run) '("main" "q")) "Tab is no longer bound")
      (press run :tab :modifiers '(:shift))
      (ok (equal (uit:ui-tui-focus run) '("main" "go")) "Shift+Tab still is"))))
