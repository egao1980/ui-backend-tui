(in-package #:ui-backend-tui/tests)

;;; ui-layout's CONSTRAINED container in cells (#7; src/constrained.lisp, the
;;; system ui-backend-tui/layout). A cell is 8 by 16 logical pixels.

(defun boxes (constraints &rest children)
  "A program of a window with one constrained container \"box\" of CHILDREN."
  (window-of (layout:constrained children :key "box" :constraints constraints)))

(defun rect (run &rest keys)
  (uit:ui-tui-rect run (list* "main" keys)))

(defun rects (run container &rest keys)
  (mapcar (lambda (key) (apply #'rect run (append container (list key)))) keys))

(defun resize (run cols rows)
  (input run (tui:make-resize-message :cols cols :rows rows)))

(defun full-height (&rest keys)
  (append (layout:align 'top (cons :self keys)) (layout:align 'bottom (cons :self keys))))

(defun thirds ()
  "Three texts that share the width, however it divides."
  (boxes (append (layout:row '("a" "b" "c") :within :self)
                 (layout:equal-widths '("a" "b" "c"))
                 (full-height "a" "b" "c"))
         (ui:text "aaa" :key "a") (ui:text "bbb" :key "b") (ui:text "ccc" :key "c")))

(deftest children-are-placed-by-constraints
  (let ((run (start (thirds) :cols 30 :rows 10)))
    (ok (equal '((0 1 10 8) (10 1 10 8) (20 1 10 8)) (rects run '("box") "a" "b" "c")))
    (ok (equal '(0 1 30 8) (rect run "box")) "alone in a window it has all its rows")
    (ok (string= "aaa       bbb       ccc" (second (screen run))))))

(deftest no-gap-and-no-overlap
  ;; exact thirds are no whole cells: each edge goes to the nearest one
  (let ((run (start (thirds) :cols 30 :rows 10)))
    (loop for cols from 9 to 40
          do (resize run cols 10)
             (let ((edges (loop with at = 0
                                for (x y width) in (rects run '("box") "a" "b" "c")
                                do (when (or (/= x at) (/= y 1)) (return :broken))
                                   (setf at (+ x width))
                                finally (return at))))
               (ok (eql cols edges) (format nil "~D columns" cols))))
    (resize run 10 10)
    (ok (equal '((0 1 3 8) (3 1 4 8) (7 1 3 8)) (rects run '("box") "a" "b" "c"))
        "3 1/3 and 6 2/3 go to 3 and 7")))

(deftest a-half-cell-goes-up
  ;; at half a cell a child of whole cells keeps its size
  (let ((run (start (boxes '((= (left "b") 12) (= (top "b") 24) (= (left "c") (right "b"))
                             (= (top "c") (bottom "b")))
                           (ui:button "One" :key "b") (ui:button "Two" :key "c"))
                    :cols 30 :rows 10)))
    (ok (equal '((2 3 7 1) (9 4 7 1)) (rects run '("box") "b" "c")))))

(deftest contents-have-sizes
  (testing "a button and a text are as wide as what they say"
    (let ((run (start (boxes '((= (left "t") 0) (= (top "t") 0) (= (left "b") (+ (right "t") 8))
                               (= (top "b") (top "t")))
                             (ui:text "Name" :key "t") (ui:button "Go" :key "b"))
                      :cols 30 :rows 10)))
      (ok (equal '((0 1 4 1) (5 1 6 1)) (rects run '("box") "t" "b")))
      (ok (string= "Name [ Go ]" (second (screen run))))))
  (testing "a text that wraps is as high as its lines at the width it gets"
    (let ((run (start (boxes '((= (left "t") 0) (= (top "t") 0) (<= (right "t") (width :self))
                               (= (left "b") 0) (= (top "b") (bottom "t")))
                             (ui:text "one two three four" :key "t") (ui:button "Go" :key "b"))
                      :cols 30 :rows 10)))
      (ok (equal '((0 1 18 1) (0 2 6 1)) (rects run '("box") "t" "b")))
      (resize run 9 10)
      (ok (equal '((0 1 9 3) (0 4 6 1)) (rects run '("box") "t" "b")))
      (ok (equal '("one two" "three" "four" "[ Go ]") (subseq (screen run) 1 5))))))

(deftest sizes-are-view-facts
  (let ((run (start (boxes '((= (left "t") 0) (= (top "t") 0) (<= (right "t") (width :self)))
                           (ui:text "one two three" :key "t"))
                    :cols 30 :rows 10)))
    (screen run)
    (flet ((fact (path what)
             (fourth (find (layout:layout-fact-name path what) (ui:ui-view-facts run :display)
                           :key #'third :test #'equal))))
      (ok (eql 240 (fact '("main" "box") :width)))
      (ok (eql 128 (fact '("main" "box") :height)))
      (ok (eql 104 (fact '("main" "box" "t") :natural-width)))
      (ok (eql 40 (fact '("main" "box" "t") :min-width)) "the longest word")
      (ok (eql 16 (fact '("main" "box" "t") :natural-height)))
      (resize run 8 10)
      (screen run)
      (ok (eql 64 (fact '("main" "box") :width)))
      (ok (eql 32 (fact '("main" "box" "t") :natural-height)) "at the width it has now"))))

(defun by-width (wide)
  "Two texts, side by side when WIDE, else below each other."
  (list (ui:window (list (layout:constrained
                          (list (ui:text "one" :key "a") (ui:text "two" :key "b"))
                          :key "box"
                          :constraints (if wide
                                           (append (layout:row '("a" "b") :gap 8)
                                                   '((= (left "a") 0) (= (top "a") 0) (= (top "b") 0)))
                                           (append (layout:column '("a" "b"))
                                                   '((= (left "a") 0) (= (left "b") 0) (= (top "a") 0))))))
                   :key "main" :title "T")))

(deftest a-hosted-program-hears-of-the-width
  ;; the sizes are reported while the screen is drawn: the loop goes on by itself
  (call-with-hosted
   (program #'by-width
            :init nil
            :update (lambda (model message)
                      (declare (ignore model))
                      (>= (or (third message) 0) 240))
            :subscriptions (lambda (model)
                             (declare (ignore model))
                             (list (ui:view-fact (layout:layout-fact-name '("main" "box") :width)
                                                 '(:width)))))
   (lambda (tui host)
     (declare (ignore host))
     (ok (on-screen tui "one two"))
     (tt:tui-resize tui 20 10)
     (ok (wait-until (lambda () (notany (lambda (row) (search "one two" row)) (tt:tui-screen tui)))
                     +patience+))
     (tt:tui-resize tui 60 10)
     (ok (on-screen tui "one two")))))

(defun switched-view (model)
  (list (ui:window (list (layout:constrained
                          (list* (ui:text "nav" :key "nav")
                                 (and (getf model :side) (list (ui:text "side" :key "side"))))
                          :key "box"
                          :constraints (append (layout:row (if (getf model :side) '("nav" "side") '("nav"))
                                                           :within :self)
                                               `((= (width "nav") ,(getf model :wide)))
                                               (full-height "nav"))))
                   :key "main" :title "T")))

(deftest the-program-changes-the-constraints
  (let ((run (start (program #'switched-view :init '(:side t :wide 80) :update #'set-update)
                    :cols 30 :rows 10)))
    (ok (equal '((0 1 10 8) (10 1 20 1)) (rects run '("box") "nav" "side")))
    (put run :wide 120)
    (ok (equal '((0 1 15 8) (15 1 15 1)) (rects run '("box") "nav" "side")))
    (screen run)
    (put run :side nil)
    (put run :wide 240)
    (ok (equal '(0 1 30 8) (rect run "box" "nav")))
    (screen run)
    (ok (notany (lambda (fact) (search "side" (third fact))) (ui:ui-view-facts run :display))
        "the facts of a child that went are retracted")))

;;; ---- a layout that cannot hold ----

(defun call-with-warnings (thunk)
  "-> the values of THUNK in a list, and what was logged as a warning meanwhile."
  (let* ((lines (make-string-output-stream))
         (values (let ((log:*log-backend* (log:make-stream-log-backend :stream lines)))
                   (multiple-value-list (funcall thunk)))))
    (values values (get-output-stream-string lines))))

(defun occurrences (string text)
  (loop for at = (search string text) then (search string text :start2 (1+ at))
        while at count t))

(defun narrow ()
  (boxes (append (layout:row '("a" "b") :gap 8 :within :self) (full-height "a" "b")
                 '((:constraint a-wide (>= (width "a") 80))))
         (ui:text "left" :key "a") (ui:text "right" :key "b")))

(deftest an-impossible-layout-keeps-the-last-one
  (let ((run (start (narrow) :cols 30 :rows 10)))
    (let ((before (rects run '("box") "a" "b")))
      (ok (equal '((0 1 24 8) (25 1 5 8)) before))
      (multiple-value-bind (shown log)
          (call-with-warnings (lambda ()
                                (resize run 12 10)
                                (prog1 (rects run '("box") "a" "b")
                                  (screen run)
                                  (resize run 11 10)
                                  (resize run 11 9)
                                  (screen run))))
        (ok (equal before (first shown)))
        (ok (search "infeasible layout:" log))
        (ok (search "a-wide: (>= (width" log) "the report's text")
        (ok (eql 1 (occurrences "a-wide" log)) "not once per frame")))
    (resize run 20 10)
    (ok (equal '((0 1 14 8) (15 1 5 8)) (rects run '("box") "a" "b")) "and goes on when it can")
    (ok (search "a-wide" (nth-value 1 (call-with-warnings (lambda ()
                                                            (resize run 12 10)
                                                            (screen run)))))
        "the next time is logged again")))

(deftest an-impossible-layout-from-the-start-is-a-stack
  (let ((run (start (narrow) :cols 12 :rows 10)))
    (multiple-value-bind (shown log) (call-with-warnings (lambda () (screen run)))
      (ok (equal '("left" "right") (subseq (first shown) 1 3)))
      (ok (search "infeasible layout:" log)))))

;;; ---- in other containers ----

(deftest a-container-in-the-flow-is-as-high-as-its-contents
  (let ((run (start (window-of
                     (ui:stack (list (layout:constrained
                                      (list (ui:button "Ok" :key "ok") (ui:text "Name" :key "t"))
                                      :key "box"
                                      :constraints '((= (top "t") 0) (= (left "t") 0)
                                                     (= (top "ok") (+ (bottom "t") 8))
                                                     (= (right "ok") (width :self))
                                                     (= (bottom "ok") (height :self))))
                                     (ui:text "after" :key "after"))
                               :key "s" :gap :none))
                    :cols 30 :rows 12)))
    ;; 16 + 8 + 16 pixels are two rows and a half: three
    (ok (equal '(0 1 30 3) (rect run "s" "box")))
    (ok (equal '(24 3 6 1) (rect run "s" "box" "ok")) "at the bottom of whole rows")
    (ok (equal '(0 4) (subseq (rect run "s" "after") 0 2)))))

(deftest a-container-higher-than-its-window-scrolls
  (let* ((keys '("a" "b" "c" "d" "e" "f" "g" "h"))
         (run (start (window-of
                      (layout:constrained (loop for key in keys
                                                collect (ui:button key :key key :on-click '(:go)))
                                          :key "box"
                                          :constraints (layout:column keys :within :self))
                      (ui:text "after" :key "after"))
                     :cols 30 :rows 6)))
    (ok (equal '(0 1 30 8) (rect run "box")))
    (ok (equal '(0 9) (subseq (rect run "after") 0 2)))
    (loop repeat 7 do (press run :tab))
    (ok (shows-p run "[ h ]"))
    (resize run 30 14)
    (ok (equal '(0 1 30 11) (rect run "box")) "12 rows, less the one after it")))

(deftest a-container-in-a-container
  ;; the inner one has the rectangle the outer one gives it
  (let ((run (start (boxes (append (layout:row '("nav" "in") :within :self) (full-height "nav" "in")
                                   '((= (width "nav") 80)))
                           (ui:text "nav" :key "nav")
                           (layout:constrained (list (ui:text "x" :key "x") (ui:text "y" :key "y"))
                                               :key "in"
                                               :constraints (append (layout:column '("x" "y") :within :self)
                                                                    (layout:equal-heights '("x" "y")))))
                    :cols 30 :rows 11)))
    (ok (equal '(10 1 20 9) (rect run "box" "in")))
    (destructuring-bind ((x y w h) (x2 y2 w2 h2)) (rects run '("box" "in") "x" "y")
      (declare (ignore w w2))
      (ok (equal '(10 1 5) (list x y h)) "4.5 rows go to 5")
      (ok (equal '(10 6 4) (list x2 y2 h2)) "and the next begins there"))))

(deftest what-does-not-fit-is-cut-at-its-rectangle
  (let ((run (start (boxes '((= (left "t") 0) (= (top "t") 0) (= (width "t") 48) (= (height "t") 16)
                             (= (left "u") 0) (= (top "u") (bottom "t")))
                           (ui:text "one two three" :key "t") (ui:text "under" :key "u"))
                    :cols 30 :rows 10)))
    (ok (equal '("one" "under") (subseq (screen run) 1 3)))))

(deftest keys-and-the-mouse-in-a-constrained-container
  (let ((run (start (boxes '((= (right "b") (width :self)) (= (top "b") 32) (= (left "f") 0) (= (top "f") 0)
                             (= (right "f") (width :self)))
                           (ui:text-input "f" :label "F" :key "f" :value "" :on-change '(:typed))
                           (ui:button "Go" :key "b" :on-click '(:go)))
                    :cols 30 :rows 10)))
    (ok (equal '(("main" "box" "f") ("main" "box" "b")) (uit:ui-tui-focus-order run)))
    (ok (equal '((("main" "box" "b") :click)) (click run 26 3)))
    (press run :tab)
    (ok (equal '((("main" "box" "f") :change "a")) (type-text run "a")))))

(deftest a-scroll-pane-has-the-rows-it-is-given
  (let ((run (start (boxes (append (full-height "s") '((= (left "s") 0) (= (right "s") (width :self))))
                           (ui:scroll (loop for i below 30 collect (ui:text (format nil "row ~D" i) :key i))
                                      :key "s"))
                    :cols 30 :rows 20)))
    (ok (equal '(0 1 30 18) (rect run "box" "s")))
    (ok (shows-p run "row 17"))
    (ok (not (shows-p run "row 18")))))

;;; ---- secrets ----

(defun secret-boxes (secret)
  (boxes '((= (left "p") 0) (= (top "p") 0) (= (left "b") (right "p")) (= (top "b") (top "p")))
         (ui:text secret :key "p" :a11y '(:secret t)) (ui:button "Go" :key "b")))

(deftest a-secret-text-moves-nothing
  ;; its neighbours, the facts and the log are for everyone to read
  (let ((short (start (secret-boxes "abc") :cols 40 :rows 10))
        (long (start (secret-boxes "abcdefghijkl mnop qrst") :cols 40 :rows 10)))
    (ok (equal (rect short "box" "b") (rect long "box" "b")))
    (ok (equal (ui:ui-capture '("main") :run short) (ui:ui-capture '("main") :run long)))
    (screen short)
    (screen long)
    (ok (equal (ui:ui-view-facts short :display) (ui:ui-view-facts long :display)))))

;;; ---- the gallery of ui-layout ----

(defun mounted (run key-path)
  "The entry of UI-TUI-SNAPSHOT at KEY-PATH: (class key props children)."
  (let ((nodes (uit:ui-tui-snapshot run))
        (node nil))
    (dolist (key key-path node)
      (setf node (find key nodes :key #'second :test #'equal)
            nodes (fourth node)))))

(deftest-parametrize layout-gallery
    ((name path)
     (:workbench '("main" "work"))
     (:dialog '("main" "form")))
  (let ((run (start (layout-gallery:gallery-program name) :cols 100 :rows 30 :agent-access :act)))
    (dolist (step (layout-gallery:gallery-agent-script name))
      ;; a terminal reports its own sizes
      (unless (eq (first step) :view-fact)
        (script-step run step nil)
        (screen run)))
    (dolist (check (layout-gallery:gallery-checks name))
      (unless (member (first check) '(:rectangles :infeasible))
        (ok (gallery-check-p run check))))
    (testing "what is on the screen is what ui-layout says of the facts that were reported"
      (destructuring-bind (class key props children) (mounted run path)
        (declare (ignore class key))
        (let ((origin (uit:ui-tui-rect run path))
              (facts (progn (screen run) (ui:ui-view-facts run :display))))
          (flet ((cell (pixels size) (floor (+ (/ pixels size) 1/2))))
            (loop for (key left top width height)
                    in (layout:layout-result-rectangles
                        (layout:solve-layout
                         (layout:view-facts-layout (cdr (assoc :constraints props))
                                                   (mapcar #'second children) path facts)))
                  do (ok (equal (list (+ (first origin) (cell left 8)) (+ (second origin) (cell top 16))
                                      (- (cell (+ left width) 8) (cell left 8))
                                      (- (cell (+ top height) 16) (cell top 16)))
                                (uit:ui-tui-rect run (append path (list key))))
                         key))))))))

(defclass own-stack (ui:stack) ())

(deftest a-subclass-of-a-stack-is-a-stack
  ;; so CONSTRAINED is one while ui-backend-tui/layout is not loaded
  (let ((run (start (window-of (change-class (ui:stack (list (ui:text "a") (ui:text "b"))
                                                       :key "s" :gap :none)
                                             'own-stack))
                    :cols 20 :rows 6)))
    (ok (equal '("a" "b") (subseq (screen run) 1 3)))))
