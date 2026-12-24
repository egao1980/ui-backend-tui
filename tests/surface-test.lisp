(in-package #:ui-backend-tui/tests)

;;; Surfaces on top of the window: dialogs, alerts, the file chooser, menus,
;;; the tray; and nodes the terminal has no form for (brief: "Surfaces",
;;; "Nodes with no terminal form").

(defun surfaces (&optional show)
  "A window with a menu bar and a tray with a menu. The model's :SHOW opens a
dialog, an alert or a file chooser; the menu items set it."
  (program
   (lambda (model)
     (list
      (ui:window
       (append
        (list (ui:menu-bar
               (list (ui:menu "File"
                              (list (ui:menu-item "Open" :key "open" :shortcut "Ctrl+o"
                                                         :on-click '(:set :show :chooser))
                                    (ui:menu-item "About" :key "about"
                                                          :on-click '(:set :show :dialog))
                                    (ui:menu-separator :key "sep")
                                    (ui:menu-item "Ask" :key "ask"
                                                        :on-click '(:set :show :alert))
                                    (ui:menu-item "Gone" :key "gone" :on-click :gone
                                                         :enabled nil))
                              :key "file")
                     (ui:menu "Edit"
                              (list (ui:menu-item "Wrap" :key "wrap" :checked t
                                                         :on-click :wrap))
                              :key "edit"))
               :key "bar")
              (ui:button "Go" :key "go" :on-click :go)
              (ui:text-input "q" :key "q" :label "Q" :value (getf model :q)
                                 :on-change '(:set :q)))
        (case (getf model :show)
          (:dialog
           (list (ui:dialog (list (ui:text "About this" :key "text")
                                  (ui:button "Close" :key "close" :on-click '(:set :show nil)))
                            :key "about-dialog" :title "About" :on-close '(:set :show nil))))
          (:alert
           (list (ui:alert "Really?" :key "confirm" :title "Confirm"
                                     :buttons '(("Yes" . (:set :show :yes))
                                                ("No" . (:set :show :no)))
                                     :on-close '(:set :show :closed))))
          (:note
           (list (ui:alert "Done." :key "note" :on-close '(:set :show nil))))
          (:chooser
           (list (ui:file-chooser :key "chooser" :title "Open file"
                                  :on-choose '(:chosen) :on-cancel '(:set :show nil))))))
       :key "main" :title "Surfaces")
      (ui:tray :key "tray" :tooltip "Gallery"
               :menu (ui:menu "Tray"
                              (list (ui:menu-item "Quit" :key "quit" :on-click :tray-quit))
                              :key "tray-menu"))))
   :init (list :show show)
   :update #'set-update))

(deftest the-menu-row-and-the-status-row
  (let ((run (start (surfaces) :cols 50 :rows 12)))
    (ok (equal (screen run)
               (list "Surfaces" "File  Edit" "[ Go ]" "Q:" "" "" "" "" "" "" ""
                     (format nil "~41@T[Gallery]")))
        "row 1 is the menu row; a tray is at the right of the last row")
    (ok (equal (uit:ui-tui-rect run '("main" "bar")) '(0 1 50 1)))
    (ok (equal (uit:ui-tui-rect run '("main" "bar" "file")) '(0 1 4 1)))
    (ok (equal (uit:ui-tui-rect run '("main" "bar" "edit")) '(6 1 4 1)))
    (ok (equal (uit:ui-tui-rect run '("main" "go")) '(0 2 6 1)) "the content starts on row 2")
    (ok (equal (uit:ui-tui-rect run '("tray")) '(41 11 9 1)))
    (ok (null (uit:ui-tui-rect run '("main" "bar" "file" "open")))
        "an item of a closed menu has no rectangle")
    (ok (equal (uit:ui-tui-focus-order run) '(("main" "go") ("main" "q")))
        "nor is it in the focus order")
    (ok (equal (uit:ui-tui-surface run) '("main")))))

(deftest menus-by-keys
  (let* ((program (surfaces))
         (run (start program :cols 50 :rows 12)))
    (testing "F10 opens the first menu"
      (ok (null (press run :f10)))
      (ok (equal (uit:ui-tui-surface run) '("main" "bar" "file")))
      (ok (equal (uit:ui-tui-focus-order run)
                 '(("main" "bar" "file" "open") ("main" "bar" "file" "about")
                   ("main" "bar" "file" "ask")))
          "its enabled items, no separator")
      (ok (equal (uit:ui-tui-focus run) '("main" "bar" "file" "open")))
      (ok (equal (subseq (screen run) 0 10)
                 '("Surfaces"
                   "File  Edit"
                   "┌──────────────┐"
                   "│  Open  Ctrl+o│"
                   "│  About       │"
                   "│──────────────│"
                   "│  Ask         │"
                   "│  Gone        │"
                   "└──────────────┘"
                   ""))
          "a box under its label, over the content")
      (ok (equal (uit:ui-tui-rect run '("main" "bar" "file" "about")) '(1 4 14 1))))
    (testing "the arrows move in it and wrap"
      (press run :arrow-down)
      (ok (equal (uit:ui-tui-focus run) '("main" "bar" "file" "about")))
      (press run :arrow-down)
      (press run :arrow-down)
      (ok (equal (uit:ui-tui-focus run) '("main" "bar" "file" "open")))
      (press run :arrow-up)
      (ok (equal (uit:ui-tui-focus run) '("main" "bar" "file" "ask"))))
    (testing "ArrowRight opens the next menu"
      (press run :arrow-right)
      (ok (equal (uit:ui-tui-surface run) '("main" "bar" "edit")))
      (ok (equal (uit:ui-tui-focus run) '("main" "bar" "edit" "wrap")))
      (ok (shows-p run "✓ Wrap") "a checked item")
      (ok (not (shows-p run "About")) "one menu at a time")
      (press run :arrow-right)
      (ok (equal (uit:ui-tui-surface run) '("main" "bar" "file")) "and wraps")
      (press run :arrow-left)
      (ok (equal (uit:ui-tui-surface run) '("main" "bar" "edit"))))
    (testing "Escape closes it"
      (press run :escape)
      (ok (equal (uit:ui-tui-surface run) '("main")))
      (ok (equal (uit:ui-tui-focus run) '("main" "go")))
      (ok (not (shows-p run "Wrap"))))
    (testing "F10 again closes it too"
      (press run :f10)
      (press run :f10)
      (ok (equal (uit:ui-tui-surface run) '("main"))))
    (testing "Enter clicks the item and closes the menu"
      (press run :f10)
      (press run :arrow-right)
      (ok (equal (press run :enter) '((("main" "bar" "edit" "wrap") :click))))
      (ok (equal (uit:ui-tui-surface run) '("main")))
      (ok (equal (program-log program) '(:wrap))))))

(deftest focus-comes-back
  (let ((run (start (surfaces) :cols 50 :rows 12)))
    (press run :tab)
    (ok (equal (uit:ui-tui-focus run) '("main" "q")))
    (press run :f10)
    (press run :escape)
    (ok (equal (uit:ui-tui-focus run) '("main" "q")) "after a menu")
    (press run :f10)
    (press run :arrow-down)
    (press run :enter)
    (ok (equal (uit:ui-tui-surface run) '("main" "about-dialog")))
    (press run :escape)
    (ok (equal (uit:ui-tui-surface run) '("main")))
    (ok (equal (uit:ui-tui-focus run) '("main" "q")) "after a dialog")))

(deftest menus-by-mouse
  (let ((run (start (surfaces) :cols 50 :rows 12)))
    (ok (null (click run 7 1)) "a press on a menu's label opens it")
    (ok (equal (uit:ui-tui-surface run) '("main" "bar" "edit")))
    (destructuring-bind (x y) (find-on-screen run "Wrap")
      (ok (equal (click run x y) '((("main" "bar" "edit" "wrap") :click)))))
    (ok (equal (uit:ui-tui-surface run) '("main")))
    (click run 0 1)
    (ok (equal (uit:ui-tui-surface run) '("main" "bar" "file")))
    (destructuring-bind (x y) (find-on-screen run "Gone")
      (ok (null (click run x y)) "a disabled item"))
    (click run 0 1)
    (ok (equal (uit:ui-tui-surface run) '("main")) "a press on the open menu's label closes it")))

(deftest a-dialog
  (let* ((program (surfaces :dialog))
         (run (start program :cols 50 :rows 12)))
    (ok (equal (uit:ui-tui-surface run) '("main" "about-dialog")))
    (ok (equal (uit:ui-tui-focus-order run) '(("main" "about-dialog" "close")))
        "the focus stays inside")
    (ok (equal (uit:ui-tui-focus run) '("main" "about-dialog" "close")))
    (ok (equal (subseq (screen run) 4 8)
               '("    ┌─About──────────────────────────────────┐"
                 "    │About this                              │"
                 "    │[ Close ]                               │"
                 "    └────────────────────────────────────────┘"))
        "a titled box in the middle, four cells in from each side")
    (ok (equal (uit:ui-tui-rect run '("main" "about-dialog")) '(4 4 42 4)))
    (ok (equal (uit:ui-tui-rect run '("main" "about-dialog" "text")) '(5 5 40 1)))
    (ok (shows-p run "[ Go ]") "the window is still drawn behind it")
    (testing "it is modal"
      (press run :tab)
      (ok (equal (uit:ui-tui-focus run) '("main" "about-dialog" "close")))
      (ok (null (press run :f10)) "no menu bar")
      (ok (equal (uit:ui-tui-surface run) '("main" "about-dialog")))
      (ok (null (press run :f9)) "no tray")
      (ok (equal (uit:ui-tui-surface run) '("main" "about-dialog")))
      (ok (null (press run :o :modifiers '(:ctrl))) "no menu shortcut")
      (ok (null (click run 1 2)) "no press behind it"))
    (testing "Escape closes it"
      (ok (equal (press run :escape) '((("main" "about-dialog") :close))))
      (ok (equal (uit:ui-tui-surface run) '("main")))
      (ok (not (shows-p run "About this")))))
  (testing "a button in it works"
    (let ((run (start (surfaces :dialog) :cols 50 :rows 12)))
      (ok (equal (press run :enter) '((("main" "about-dialog" "close") :click))))
      (ok (equal (uit:ui-tui-surface run) '("main"))))))

(deftest an-alert
  (let ((run (start (surfaces :alert) :cols 50 :rows 12)))
    (ok (equal (uit:ui-tui-surface run) '("main" "confirm")))
    (ok (equal (uit:ui-tui-focus-order run) '(("main" "confirm"))))
    (ok (equal (uit:ui-tui-focus run) '("main" "confirm")))
    (ok (equal (subseq (screen run) 3 8)
               '("Q:        ┌─Confirm────────────────────┐"
                 "          │ Really?                    │"
                 "          │                            │"
                 "          │ [ Yes ]  [ No ]            │"
                 "          └────────────────────────────┘")))
    (ok (equal (uit:ui-tui-rect run '("main" "confirm")) '(10 3 30 5))))
  (testing "Enter dismisses with the first button"
    (let* ((program (surfaces :alert))
           (run (start program :cols 50 :rows 12)))
      (ok (equal (press run :enter) '((("main" "confirm") :button "Yes"))))
      (ok (equal (program-log program) '((:set :show :yes))) "the button's message")
      (ok (equal (uit:ui-tui-surface run) '("main")))))
  (testing "ArrowRight and Tab move to the next button, ArrowLeft and Shift+Tab back"
    (let ((run (start (surfaces :alert) :cols 50 :rows 12)))
      (press run :arrow-right)
      (press run :arrow-right)
      (press run :arrow-left)
      (press run :tab)
      (press run :tab)
      (ok (equal (press run :space :text " ") '((("main" "confirm") :button "No")))))
    (let ((run (start (surfaces :alert) :cols 50 :rows 12)))
      (press run :tab)
      (press run :tab :modifiers '(:shift))
      (press run :arrow-left)
      (ok (equal (press run :enter) '((("main" "confirm") :button "Yes"))))))
  (testing "Escape closes it"
    (let* ((program (surfaces :alert))
           (run (start program :cols 50 :rows 12)))
      (ok (equal (press run :escape) '((("main" "confirm") :close))))
      (ok (equal (program-log program) '((:set :show :closed))))))
  (testing "a press on a button dismisses with it"
    (let ((run (start (surfaces :alert) :cols 50 :rows 12)))
      (ok (null (click run 12 4)) "not a press on its text")
      (destructuring-bind (x y) (find-on-screen run "[ No ]")
        (ok (equal (click run x y) '((("main" "confirm") :button "No")))))))
  (testing "it is modal"
    (let ((run (start (surfaces :alert) :cols 50 :rows 12)))
      (ok (null (press run :f10)))
      (ok (null (press run :f6)))
      (ok (null (press run :x :text "x")))
      (ok (equal (uit:ui-tui-surface run) '("main" "confirm"))))))

(deftest an-alert-with-no-buttons
  (let ((run (start (surfaces :note) :cols 50 :rows 12)))
    (ok (shows-p run "┌─Info─") "with no title, its kind")
    (ok (shows-p run "Done."))
    (ok (shows-p run "[ OK ]"))
    (ok (equal (press run :enter) '((("main" "note") :close))))
    (ok (equal (uit:ui-tui-surface run) '("main")))))

(deftest a-file-chooser
  (let* ((program (surfaces :chooser))
         (run (start program :cols 70 :rows 12)))
    (ok (equal (uit:ui-tui-surface run) '("main" "chooser")))
    (ok (equal (uit:ui-tui-focus run) '("main" "chooser")))
    (ok (equal (uit:ui-tui-rect run '("main" "chooser")) '(5 4 60 3)))
    (ok (shows-p run "┌─Open file─"))
    (ok (shows-p run "│Path:"))
    (ok (null (press run :enter)) "no path yet")
    (ok (null (type-text run "/tmp/a.txt")) "typing the path is not an event")
    (ok (shows-p run "│Path: /tmp/a.txt"))
    (ok (null (press run :backspace)))
    (ok (null (type-text run "t")))
    (ok (equal (press run :enter) '((("main" "chooser") :choose ("/tmp/a.txt"))))
        "Enter chooses the path, as a list of one")
    (ok (equal (program-log program) '((:chosen ("/tmp/a.txt"))))))
  (testing "Escape cancels"
    (let ((run (start (surfaces :chooser) :cols 70 :rows 12)))
      (ok (equal (press run :escape) '((("main" "chooser") :cancel))))
      (ok (equal (uit:ui-tui-surface run) '("main")))))
  (testing "a paste is typed"
    (let ((run (start (surfaces :chooser) :cols 70 :rows 12)))
      (ok (null (input run (tui:make-paste-message :text "/srv/x"))))
      (ok (equal (press run :enter) '((("main" "chooser") :choose ("/srv/x")))))))
  (testing "it starts at :directory; with no title, its mode"
    (let ((run (start (window-of (ui:file-chooser :key "c" :mode :save :directory "/home/ada"
                                                  :on-choose '(:chosen)))
                      :cols 70 :rows 12)))
      (ok (shows-p run "┌─Save─"))
      (ok (shows-p run "│Path: /home/ada"))
      (ok (equal (press run :enter) '((("main" "c") :choose ("/home/ada"))))))))

(deftest the-tray
  (let* ((program (surfaces))
         (run (start program :cols 50 :rows 12)))
    (testing "F9 opens its menu, above the status row"
      (ok (null (press run :f9)))
      (ok (equal (uit:ui-tui-surface run) '("tray" "tray-menu")))
      (ok (equal (uit:ui-tui-focus run) '("tray" "tray-menu" "quit")))
      (ok (equal (subseq (screen run) 8 12)
                 (list (format nil "~42@T┌──────┐")
                       (format nil "~42@T│  Quit│")
                       (format nil "~42@T└──────┘")
                       (format nil "~41@T[Gallery]")))))
    (testing "Enter clicks the item"
      (ok (equal (press run :enter) '((("tray" "tray-menu" "quit") :click))))
      (ok (equal (uit:ui-tui-surface run) '("main")))
      (ok (equal (program-log program) '(:tray-quit))))
    (testing "a press on the tray opens it too, and Escape closes it"
      (ok (null (click run 45 11)))
      (ok (equal (uit:ui-tui-surface run) '("tray" "tray-menu")))
      (press run :escape)
      (ok (equal (uit:ui-tui-surface run) '("main")))))
  (testing "a tray with no menu is clicked"
    (let ((run (start (program (lambda (model)
                                 (declare (ignore model))
                                 (list (ui:window (list (ui:text "x" :key "x")) :key "main"
                                                                                 :title "T")
                                       (ui:tray :key "tray" :tooltip "Bell" :on-click :rang))))
                      :cols 30 :rows 4)))
      (ok (equal (fourth (screen run)) (format nil "~24@T[Bell]")))
      (ok (equal (press run :f9) '((("tray") :click))))
      (ok (equal (click run 25 3) '((("tray") :click)))))))

(deftest-parametrize supported-classes
    ((class expected)
     ('ui:window t) ('ui:dialog t) ('ui:alert t) ('ui:file-chooser t)
     ('ui:menu-bar t) ('ui:menu t) ('ui:menu-item t) ('ui:menu-separator t) ('ui:tray t)
     ('ui:stack t) ('ui:grid t) ('ui:card t) ('ui:fieldset t) ('ui:form t)
     ('ui:details t) ('ui:tabs t) ('ui:table t)
     ('ui:text t) ('ui:badge t) ('ui:code-block t) ('ui:kv-list t)
     ('ui:button t) ('ui:submit-button t) ('ui:checkbox t) ('ui:select-input t)
     ('ui:text-input t) ('ui:textarea t) ('ui:number-input t) ('ui:date-input t)
     ;; the plain canvas classes of the same names
     ('canvas:form t) ('canvas:text-input t) ('canvas:textarea t) ('canvas:table t)
     ('canvas:card t) ('canvas:stack t)
     ;; no terminal form
     ('ui:chart nil) ('ui:drawing-view nil) ('canvas:chart nil)
     ('cl:list nil) ('not-a-node nil))
  (ok (eq (and (ui:backend-supports-p (uit:make-ui-tui-backend) class) t) expected)))

(defun with-a-drawing ()
  (window-of (ui:text "before" :key "a")
             (ui:drawing-view :key "drawing")
             (ui:text "after" :key "b")))

(deftest a-node-with-no-terminal-form
  (testing "is declared, not dropped"
    (ok (signals (start (with-a-drawing)) 'ui:ui-unsupported-node)))
  (testing "USE-PLACEHOLDER shows a text with the class name"
    (call-with-placeholders
     (lambda ()
       (let ((run (start (with-a-drawing) :cols 30 :rows 6)))
         (ok (equal (screen run) '("T" "before" "drawing-view" "after" "" "")))
         (ok (equal (uit:ui-tui-rect run '("main" "drawing")) '(0 2 30 1)))))))
  (testing "SKIP-NODE leaves it out"
    (handler-bind ((ui:ui-unsupported-node
                     (lambda (c) (invoke-restart (find-restart 'ui:skip-node c)))))
      (let ((run (start (with-a-drawing) :cols 30 :rows 6)))
        (ok (equal (screen run) '("T" "before" "after" "" "" "")))
        (ok (null (uit:ui-tui-rect run '("main" "drawing"))))))))
