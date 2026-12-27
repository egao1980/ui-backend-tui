(in-package #:ui-backend-tui/tests)

;;; The screen: the form of each node in cells, rectangles, rows and grids,
;;; scrolling, resize, several windows (brief: "Screen", "Mapping", "Layout").

(defun shot (cols rows &rest children)
  "The screen of a window of CHILDREN on COLS x ROWS."
  (screen (start (apply #'window-of children) :cols cols :rows rows)))

(deftest screen-is-rows-of-text
  (let ((rows (shot 30 8 (ui:text "Hello" :key "t"))))
    (ok (= (length rows) 8) "one string per row")
    (ok (every #'stringp rows))
    (ok (equal rows '("T" "Hello" "" "" "" "" "" ""))
        "row 0 is the title row; trailing blanks are trimmed")))

(deftest a-window-of-controls
  (ok (equal (shot 30 8
                   (ui:text "Hello" :key "t")
                   (ui:button "Go" :key "go")
                   (ui:checkbox "c" :key "c" :label "Agree")
                   (ui:text-input "n" :key "n" :label "Name" :value "Ada"))
             '("T" "Hello" "[ Go ]" "[ ] Agree" "Name: Ada" "" "" ""))))

(deftest-parametrize form-of-a-node
    ((title cols rows node expected)
     ("a button" 30 4 (ui:button "Go" :key "k") '("T" "[ Go ]" "" ""))
     ("a submit button" 30 4 (ui:submit-button "Save" :key "k") '("T" "[ Save ]" "" ""))
     ("a checkbox" 30 4 (ui:checkbox "c" :key "k" :label "C") '("T" "[ ] C" "" ""))
     ("a checked checkbox" 30 4 (ui:checkbox "c" :key "k" :label "C" :checked t)
      '("T" "[x] C" "" ""))
     ("a text input" 30 4 (ui:text-input "n" :key "k" :label "Name" :value "Ada")
      '("T" "Name: Ada" "" ""))
     ("a text input with no label" 30 4 (ui:text-input "n" :key "k" :value "Ada")
      '("T" "Ada" "" ""))
     ("a number input" 30 4 (ui:number-input "age" :key "k" :label "Age" :value 36)
      '("T" "Age: 36" "" ""))
     ("a date input" 30 4 (ui:date-input "d" :key "k" :label "Day" :value "2026-12-24")
      '("T" "Day: 2026-12-24" "" ""))
     ("a select shows the label of its value" 30 4
      (ui:select-input "s" '(("r" . "Red") ("g" . "Green")) :key "k" :label "Color" :value "g")
      '("T" "Color: ‹ Green ›" "" ""))
     ("a textarea: its label, then :rows rows" 30 6
      (ui:stack (list (ui:textarea "ta" :key "ta" :label "Notes" :value "one" :rows 2)
                      (ui:text "end" :key "e"))
                :key "k")
      '("T" "Notes:" "one" "" "end" ""))
     ("a badge" 30 4 (ui:badge "new" :key "k") '("T" "(new)" "" ""))
     ("a text wraps at words" 12 6 (ui:text "hello big wide world" :key "k")
      '("T" "hello big" "wide world" "" "" ""))
     ("a closed details" 30 5 (ui:details "More" (list (ui:text "inside" :key "i")) :key "k")
      '("T" "▸ More" "" "" ""))
     ("an open details indents its children by two" 30 5
      (ui:details "More" (list (ui:text "inside" :key "i")) :key "k" :open t)
      '("T" "▾ More" "  inside" "" ""))
     ("a kv-list" 30 5 (ui:kv-list '(("a" . "1") ("b" . "2")) :key "k")
      '("T" "a: 1" "b: 2" "" ""))
     ("a code block keeps its lines" 30 5
      (ui:code-block (format nil "(defun f ()~%  1)") :key "k")
      '("T" "(defun f ()" "  1)" "" ""))
     ("a card is a box with its title" 20 6
      (ui:card (list (ui:text "in" :key "i")) :title "Card" :key "k")
      '("T" "┌─Card─────────────┐" "│in                │" "└──────────────────┘" "" ""))
     ("a fieldset is a box with its legend" 20 6
      (ui:fieldset (list (ui:text "in" :key "i")) :legend "Set" :key "k")
      '("T" "┌─Set──────────────┐" "│in                │" "└──────────────────┘" "" ""))
     ("tabs: a strip, then the content" 30 6
      (ui:tabs '(("people" . "People") ("about" . "About")) :key "k" :active "people"
               :content (list (ui:text "p" :key "p")))
      '("T" " People   About" "p" "" "" ""))
     ("a table: caption, header with the sort mark, rows, the page" 30 8
      (people-table :sort "name" :page 1 :page-size 1 :caption "People")
      '("T" "People" " Name ▲  Age" " Ada     36" "Page 1/2" "" "" ""))
     ("a table sorted downwards" 30 6 (people-table :sort "-name")
      '("T" " Name ▼  Age" " Bob     25" " Ada     36" "" ""))
     ("an empty table shows its :empty text" 30 6
      (ui:table '() (list (canvas:column "Name" #'first :name "name")) :key "k")
      '("T" " Name" "No rows" "" "" ""))
     ("a form is its children" 30 5
      (ui:form (list (ui:text-input "n" :key "n" :label "Name")
                     (ui:submit-button "Save" :key "s"))
               :key "k")
      '("T" "Name:" "[ Save ]" "" "")))
  (testing title
    (ok (equal (shot cols rows node) expected))))

(deftest rectangles
  (let ((run (start (window-of (ui:text "Hello" :key "t")
                               (ui:button "Go" :key "go")
                               (ui:text "hidden" :key "h" :visible nil)
                               (ui:details "More" (list (ui:text "in" :key "i")) :key "d")
                               (ui:card (list (ui:text "c" :key "ct")) :key "card"))
                    :cols 30 :rows 10)))
    (ok (equal (uit:ui-tui-rect run '("main")) '(0 0 30 10)) "a window is the screen")
    (ok (equal (uit:ui-tui-rect run '("main" "t")) '(0 1 30 1)) "a text takes the width")
    (ok (equal (uit:ui-tui-rect run '("main" "go")) '(0 2 6 1)) "a button hugs its label")
    (ok (null (uit:ui-tui-rect run '("main" "h"))) "an invisible node has none")
    (ok (equal (uit:ui-tui-rect run '("main" "d")) '(0 3 30 1)) "the hidden text took no row")
    (ok (null (uit:ui-tui-rect run '("main" "d" "i"))) "nor has a node under a closed details")
    (ok (equal (uit:ui-tui-rect run '("main" "card")) '(0 4 30 3)))
    (ok (equal (uit:ui-tui-rect run '("main" "card" "ct")) '(1 5 28 1))
        "inside the border")
    (ok (null (uit:ui-tui-rect run '("main" "nope"))) "nor a path with nothing mounted")
    (ok (not (eq (uit:ui-tui-rect run '("main" "t")) (uit:ui-tui-rect run '("main" "t"))))
        "a fresh list")))

(defun xs (run &rest keys)
  (mapcar (lambda (key) (uit:ui-tui-rect run (list "main" "row" key))) keys))

(deftest-parametrize a-horizontal-stack
    ((gap expected)
     (:none '((0 1 5 1) (5 1 6 1) (11 1 7 1)))
     (:s '((0 1 5 1) (6 1 6 1) (13 1 7 1)))
     (:m '((0 1 5 1) (6 1 6 1) (13 1 7 1)))
     (:l '((0 1 5 1) (7 1 6 1) (15 1 7 1))))
  (let ((run (start (window-of (ui:stack (list (ui:button "A" :key "a")
                                               (ui:button "BB" :key "b")
                                               (ui:button "CCC" :key "c"))
                                         :key "row" :direction :horizontal :gap gap))
                    :cols 40 :rows 6)))
    (ok (equal (xs run "a" "b" "c") expected))
    (ok (equal (uit:ui-tui-rect run '("main" "row")) '(0 1 40 1)))))

(deftest a-horizontal-stack-too-narrow
  ;; naturals 5, 6, 7 and one cell between: 20 cells; in 14 the later children
  ;; give way first and none falls below one cell
  (let ((run (start (window-of (ui:stack (list (ui:button "A" :key "a")
                                               (ui:button "BB" :key "b")
                                               (ui:button "CCC" :key "c"))
                                         :key "row" :direction :horizontal))
                    :cols 14 :rows 6)))
    (ok (equal (xs run "a" "b" "c") '((0 1 5 1) (6 1 6 1) (13 1 1 1))))
    (ok (equal (second (screen run)) "[ A ] [ BB ] [") "what does not fit is cut")))

;; #8: another library of the image may have chosen another default solver or
;; logic engine, or none; the backend goes by its own
(defclass refusing-solver () ())

(defmethod optimize:backend-solve ((backend refusing-solver) problem &key budget)
  (declare (ignore problem budget))
  (error "This image's default solver was asked."))

(deftest the-default-engines-of-the-image-are-not-used
  (flet ((row (solver)
           (let ((optimize:*optimize-backend* solver))
             (screen (start (window-of (ui:stack (list (ui:button "A") (ui:button "BB"))
                                                 :direction :horizontal))
                            :cols 20 :rows 6)))))
    (ok (equal (second (row nil)) "[ A ] [ BB ]"))
    (ok (equal (second (row (make-instance 'refusing-solver))) "[ A ] [ BB ]")))
  (ok (typep (let ((logic:*logic-backend* nil)) (uit:make-ui-tui-backend))
             'uit:ui-tui-backend)))

;; A text in a row hugs its content, and what can take fewer cells and lose
;; nothing (a text wraps, a container lays out again) gives way before a button.
(deftest-parametrize a-text-in-a-horizontal-stack
    ((title cols nodes keys rects row)
     ("a text hugs, the button after it is whole" 30
      (list (ui:text "milk" :key "t") (ui:button "Done" :key "b"))
      '("t" "b") '((0 1 4 1) (5 1 8 1)) "milk [ Done ]")
     ("a text of two lines hugs the longer one" 30
      (list (ui:text (format nil "ab~%abcd") :key "t") (ui:button "B" :key "b"))
      '("t" "b") '((0 1 4 2) (5 1 5 1)) "ab   [ B ]")
     ("a text too long for the row wraps, the button keeps its width" 20
      (list (ui:text "hello big wide world" :key "t") (ui:button "Done" :key "b"))
      '("t" "b") '((0 1 11 2) (12 1 8 1)) "hello big   [ Done ]")
     ("a container before a button leaves it its width" 20
      (list (ui:card (list (ui:text "in" :key "i")) :key "c") (ui:button "B" :key "b"))
      '("c" "b") '((0 1 14 3) (15 1 5 1)) "┌────────────┐ [ B ]")
     ("an empty text still has a cell" 20
      (list (ui:text "" :key "t") (ui:button "B" :key "b"))
      '("t" "b") '((0 1 1 1) (2 1 5 1)) "  [ B ]"))
  (testing title
    (let ((run (start (window-of (ui:stack nodes :key "row" :direction :horizontal))
                      :cols cols :rows 8)))
      (ok (equal (apply #'xs run keys) rects))
      (ok (equal (second (screen run)) row)))))

(deftest-parametrize a-vertical-stack
    ((gap expected)
     (:none '(1 2))
     (:m '(1 2))
     (:l '(1 3)))
  (let ((run (start (window-of (ui:stack (list (ui:text "a" :key "a") (ui:text "b" :key "b"))
                                         :key "col" :gap gap))
                    :cols 20 :rows 6)))
    (ok (equal (list (second (uit:ui-tui-rect run '("main" "col" "a")))
                     (second (uit:ui-tui-rect run '("main" "col" "b"))))
               expected))))

(deftest a-grid
  (let ((run (start (window-of (ui:grid (list (ui:text "one" :key "1")
                                              (ui:text "two" :key "2")
                                              (ui:text "three" :key "3"))
                                        :key "g" :columns 2))
                    :cols 41 :rows 6)))
    (ok (equal (uit:ui-tui-rect run '("main" "g" "1")) '(0 1 20 1)) "equal columns")
    (ok (equal (uit:ui-tui-rect run '("main" "g" "2")) '(21 1 20 1)) "one cell between")
    (ok (equal (uit:ui-tui-rect run '("main" "g" "3")) '(0 2 20 1)) "the third starts a row")
    (ok (equal (uit:ui-tui-rect run '("main" "g")) '(0 1 41 2)))
    (ok (equal (subseq (screen run) 1 3)
               (list (format nil "one~18@Ttwo") "three")))))

(deftest-parametrize the-row-problem
    ((title width gap naturals minimums expected)
     ("room for all" 80 1 '(10 20 30) '(1 1 1) '(0 10 11 20 32 30))
     ("the last child gives way first" 40 1 '(10 20 30) '(1 1 1) '(0 10 11 20 32 8))
     ("then the one before it" 20 1 '(10 20 30) '(1 1 1) '(0 10 11 7 19 1))
     ("no room for the minimums" 4 1 '(10 20 30) '(1 1 1) :infeasible)
     ("two equal columns" 41 1 '(20 20) '(1 1) '(0 20 21 20))
     ("no gap" 30 0 '(6 6 6) '(1 1 1) '(0 6 6 6 12 6))
     ("one child" 10 2 '(8) '(1) '(0 8))
     ("one child, narrower than its natural width" 5 2 '(8) '(1) '(0 5)))
  (testing title
    (let* ((spec (uit:ui-tui-row-problem width gap naturals minimums))
           (variables (getf spec :variables))
           (solution (optimize:solve (apply #'optimize:make-problem spec))))
      (ok (= (length variables) (* 2 (length naturals))))
      (ok (every (lambda (v) (and (symbolp v) (not (keywordp v)))) variables))
      (if (eq expected :infeasible)
          (ok (eq (optimize:solution-status solution) :infeasible))
          (progn
            (ok (eq (optimize:solution-status solution) :optimal))
            ;; lefts and widths in declaration order
            (ok (equal (mapcar #'car (optimize:solution-values solution)) variables))
            (ok (every #'= (mapcar #'cdr (optimize:solution-values solution)) expected)))))))

(deftest the-row-problem-of-no-children
  (let ((spec (uit:ui-tui-row-problem 10 1 '() '())))
    (ok (null (getf spec :variables)))
    (ok (null (getf spec :constraints)))))

(deftest-parametrize the-row-problem-with-yielding-children
    ((title width naturals yields expected)
     ("room for all: nobody gives way" 40 '(10 20) '(t nil) '(0 10 11 20))
     ("the yielding child gives way before a later one" 20 '(10 15) '(t nil) '(0 4 5 15))
     ("at one cell the others follow, the last first" 20 '(10 10 15) '(nil t nil) '(0 10 11 1 13 7))
     ("of two that yield the later first" 30 '(20 20 5) '(t t nil) '(0 20 21 3 25 5)))
  (testing title
    (let ((solution (optimize:solve
                     (apply #'optimize:make-problem
                            (uit:ui-tui-row-problem width 1 naturals (mapcar (constantly 1) naturals)
                                                    :yields yields)))))
      (ok (eq (optimize:solution-status solution) :optimal))
      (ok (every #'= (mapcar #'cdr (optimize:solution-values solution)) expected)))))

(defun tall ()
  (apply #'window-of
         (append (loop for i from 0 below 10
                       collect (ui:text (format nil "line ~D" i) :key i))
                 (list (ui:button "End" :key "end")))))

(deftest scrolling
  ;; 20 x 6: the title row, four content rows, the status row; eleven rows of content
  (let ((run (start (tall) :cols 20 :rows 6)))
    (ok (equal (screen run) '("T" "line 0" "line 1" "line 2" "line 3" "")))
    (ok (equal (uit:ui-tui-rect run '("main" 9)) '(0 10 20 1))
        "a rectangle is not clipped to the screen")
    (testing "PageDown scrolls by the content rows less one"
      (ok (null (press run :page-down)) "no event")
      (ok (equal (subseq (screen run) 1 5) '("line 3" "line 4" "line 5" "line 6")))
      (ok (equal (uit:ui-tui-rect run '("main" 3)) '(0 1 20 1))))
    (testing "PageUp scrolls back and stops at the top"
      (press run :page-up)
      (press run :page-up)
      (ok (equal (subseq (screen run) 1 5) '("line 0" "line 1" "line 2" "line 3"))))
    (testing "the wheel scrolls by three"
      (ok (null (click run 2 2 :wheel-down)))
      (ok (equal (subseq (screen run) 1 5) '("line 3" "line 4" "line 5" "line 6")))
      (click run 2 2 :wheel-up)
      (ok (equal (subseq (screen run) 1 5) '("line 0" "line 1" "line 2" "line 3"))))
    (testing "scrolling stops at the end"
      (dotimes (i 5) (press run :page-down))
      (ok (equal (subseq (screen run) 1 5) '("line 7" "line 8" "line 9" "[ End ]"))))))

(deftest focus-is-scrolled-into-view
  (let ((run (start (apply #'window-of
                           (append (list (ui:button "Top" :key "top"))
                                   (loop for i from 0 below 10
                                         collect (ui:text (format nil "line ~D" i) :key i))
                                   (list (ui:button "End" :key "end"))))
                    :cols 20 :rows 6)))
    (ok (equal (uit:ui-tui-focus run) '("main" "top")))
    (ok (not (shows-p run "[ End ]")))
    (press run :tab)
    (ok (equal (uit:ui-tui-focus run) '("main" "end")))
    (ok (equal (uit:ui-tui-rect run '("main" "end")) '(0 4 7 1))
        "scrolled just enough: the last content row")
    (press run :tab)
    (ok (equal (uit:ui-tui-focus run) '("main" "top")))
    (ok (equal (uit:ui-tui-rect run '("main" "top")) '(0 1 7 1)))))

(deftest resize
  (let* ((program (program (lambda (model)
                             (declare (ignore model))
                             (ui:window (list (ui:text "hello big wide world" :key "t"))
                                        :key "main" :title "T" :on-resize :resized))))
         (run (start program :cols 12 :rows 6)))
    (ok (equal (subseq (screen run) 1 3) '("hello big" "wide world")))
    (ok (equal (input run (tui:make-resize-message :cols 50 :rows 12))
               '((("main") :resize 400 192)))
        "the size in logical pixels: 8 by 16 a cell")
    (ok (equal (program-log program) '((:resized 400 192))))
    (ok (= (uit:ui-tui-backend-cols (ui:ui-run-backend run)) 50))
    (ok (= (uit:ui-tui-backend-rows (ui:ui-run-backend run)) 12))
    (ok (= (length (screen run)) 12))
    (ok (equal (second (screen run)) "hello big wide world") "laid out again")
    (ok (equal (uit:ui-tui-rect run '("main")) '(0 0 50 12))))
  (testing "a window with no :on-resize is laid out again all the same"
    (let ((run (start (window-of (ui:text "hello big wide world" :key "t")) :cols 12 :rows 6)))
      (ok (null (input run (tui:make-resize-message :cols 50 :rows 12))))
      (ok (equal (second (screen run)) "hello big wide world"))))
  (testing "drawing on a canvas of another size is a resize with no event"
    (let* ((program (program (lambda (model)
                               (declare (ignore model))
                               (ui:window (list (ui:text "hello big wide world" :key "t"))
                                          :key "main" :title "T" :on-resize :resized))))
           (run (start program :cols 12 :rows 6))
           (canvas (tui:make-canvas 40 5)))
      (ok (eq (uit:ui-tui-draw run canvas) canvas))
      (ok (equal (tui:canvas-lines canvas) '("T" "hello big wide world" "" "" "")))
      (ok (= (uit:ui-tui-backend-cols (ui:ui-run-backend run)) 40))
      (ui:ui-run-step run)
      (ok (null (program-log program))))))

(deftest constants
  (ok (= uit:+cell-width+ 8))
  (ok (= uit:+cell-height+ 16)))

(defun two-windows ()
  (program (lambda (model)
             (declare (ignore model))
             (list (ui:window (list (ui:button "A" :key "a")) :key "one" :title "First"
                                                               :on-focus '(:focus 1))
                   (ui:window (list (ui:button "B" :key "b")) :key "two" :title "Second"
                                                               :on-focus '(:focus 2))))))

(deftest several-windows
  (let* ((program (two-windows))
         (run (start program :cols 30 :rows 5)))
    (ok (equal (uit:ui-tui-window run) '("one")) "the first window is on screen")
    (ok (null (program-log program)) "showing it is not an event")
    (ok (equal (first (screen run)) (format nil "First~22@T1/2"))
        "the title row: the title, and which window of how many at the right")
    (ok (shows-p run "[ A ]"))
    (ok (not (shows-p run "[ B ]")))
    (ok (null (uit:ui-tui-rect run '("two" "b"))) "a window off screen has no rectangles")
    (ok (equal (uit:ui-tui-focus-order run) '(("one" "a"))))
    (testing "F6 shows the next window"
      (ok (equal (press run :f6) '((("one") :focus nil) (("two") :focus t))))
      (ok (equal (program-log program) '((:focus 1 nil) (:focus 2 t))))
      (ok (equal (uit:ui-tui-window run) '("two")))
      (ok (equal (uit:ui-tui-surface run) '("two")))
      (ok (equal (first (screen run)) (format nil "Second~21@T2/2")))
      (ok (shows-p run "[ B ]"))
      (ok (equal (uit:ui-tui-focus run) '("two" "b"))))
    (testing "and wraps"
      (press run :f6)
      (ok (equal (uit:ui-tui-window run) '("one"))))
    (testing "Shift+F6 goes back"
      (press run :f6 :modifiers '(:shift))
      (ok (equal (uit:ui-tui-window run) '("two"))))))

(deftest one-window-has-no-counter
  (let ((run (start (window-of (ui:text "x" :key "x")) :cols 30 :rows 4)))
    (ok (equal (first (screen run)) "T"))
    (ok (null (press run :f6)) "nothing to switch to")))

(deftest a-terminal-focus-report-is-the-windows
  (let* ((program (two-windows))
         (run (start program)))
    (ok (equal (input run (tui:make-focus-message :focused-p nil)) '((("one") :focus nil))))
    (ok (equal (input run (tui:make-focus-message :focused-p t)) '((("one") :focus t))))))

(deftest no-window
  (let ((run (start (program (lambda (model) (declare (ignore model)) '())) :cols 10 :rows 3)))
    (ok (equal (screen run) '("" "" "")))
    (ok (null (uit:ui-tui-window run)))
    (ok (null (uit:ui-tui-surface run)))
    (ok (null (uit:ui-tui-focus run)))
    (ok (null (uit:ui-tui-focus-order run)))
    (ok (null (press run :tab)))))

(defun beside (node)
  "The row of NODE with an x to its right."
  (second (shot 60 6 (ui:stack (list node (ui:text "x" :key "x"))
                               :direction :horizontal :gap :s :key "r"))))

;; A wide character takes two cells: what is measured in characters is cut, or
;; is drawn over by what follows it.
(deftest-parametrize wide-text-in-a-row
    ((node row)
     ((ui:text "注意" :key "a") "注意 x")
     ((ui:text "café" :key "a") "café x")
     ((ui:heading "注意" :key "a") "注意 x")
     ((ui:badge "注意" :key "a") "(注意) x")
     ((ui:button "押す" :key "a") "[ 押す ] x")
     ((ui:checkbox "a" :label "注意" :key "a") "[ ] 注意 x"))
  (ok (string= (beside node) row)))

(deftest wide-text-in-the-other-forms
  (testing "tabs"
    (ok (search "注意" (second (shot 40 6 (ui:tabs '(("a" . "注意") ("b" . "寿司"))
                                                 :active "a" :key "t")))))
    (ok (search "寿司" (second (shot 40 6 (ui:tabs '(("a" . "注意") ("b" . "寿司"))
                                                 :active "a" :key "t"))))))
  (testing "the value of a field starts after its label"
    (ok (string= (second (shot 40 6 (ui:text-input "n" :label "名前" :value "abc" :key "n")))
                 "名前: abc")))
  (testing "a cut leaves no half of a character"
    (ok (equal (subseq (shot 5 6 (ui:text "注意注意" :key "a")) 1 3) '("注意" "注意")))))

(deftest a-capture-of-wide-text
  (let ((run (start (window-of (ui:stack (list (ui:text "注意" :key "a") (ui:text "寿司!" :key "b"))
                                         :direction :horizontal :gap :s :key "r"))
                    :cols 40 :rows 6)))
    (ok (equal (capture run "r" "a") '("注意")))
    (ok (equal (capture run "r" "b") '("寿司!")))))
