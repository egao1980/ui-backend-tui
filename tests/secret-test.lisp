(in-package #:ui-backend-tui/tests)

;;; ui-backend-tui#11: what a node marked :A11Y (:SECRET T) holds. The person at
;;; the terminal sees one mark per character; a capture has a fixed number, so
;;; that an agent does not learn the length either.

(defun marks (n)
  (make-string n :initial-element #\•))

(defun secret-fields (&key (field "hunter2") (area (format nil "open~%sesame")))
  "A secret field, number, date, textarea and select, then a plain field."
  (program (lambda (model)
             (let ((secret '(:secret t)))
               (ui:window
                (list (ui:text-input "p" :key "p" :label "P" :value (getf model :p)
                                         :on-change '(:set :p) :a11y secret)
                      (ui:number-input "n" :key "n" :label "N" :value 4711 :a11y secret)
                      (ui:date-input "d" :key "d" :label "D" :value "1999-12-31" :a11y secret)
                      (ui:textarea "a" :key "a" :label "A" :rows 3 :value (getf model :a)
                                       :on-change '(:set :a) :a11y secret)
                      (ui:select-input "s" '(("r" . "Crimson") ("g" . "Viridian")) :key "s"
                                       :label "S" :value "r" :a11y secret)
                      (ui:text-input "q" :key "q" :label "Q" :value "plain"))
                :key "main" :title "T")))
           :init (list :p field :a area)
           :update #'set-update))

(defparameter +secret-texts+ '("hunter" "4711" "1999" "open" "sesame" "Crimson" "Viridian"))

(defun leaks (rows)
  "The secret texts of SECRET-FIELDS that ROWS hold."
  (remove-if-not (lambda (text) (some (lambda (row) (search text row)) rows)) +secret-texts+))

(defun capture (run &rest keys)
  (ui:ui-capture (cons "main" keys) :run run))

(deftest the-screen-masks-a-secret
  (let ((run (start (secret-fields) :cols 40 :rows 16)))
    (ok (null (leaks (screen run))))
    (ok (shows-p run (format nil "P: ~A" (marks 7))) "one mark per character")
    (ok (not (shows-p run (format nil "P: ~A" (marks 8)))))
    (ok (shows-p run (format nil "N: ~A" (marks 4))))
    (ok (shows-p run (format nil "D: ~A" (marks 10))))
    (ok (member (marks 4) (screen run) :test #'equal) "a textarea keeps its lines")
    (ok (member (marks 6) (screen run) :test #'equal))
    (ok (shows-p run (format nil "S: ‹ ~A ›" (marks 7))) "a select hides the option")
    (ok (shows-p run "Q: plain") "a field that is no secret shows its text")))

(deftest typing-into-a-secret-field
  (let* ((program (secret-fields))
         (run (start program :cols 40 :rows 16)))
    (focus-on run '("main" "p"))
    (type-text run "ab")
    (ok (equal (last (program-log program)) '((:set :p "hunter2ab")))
        "the program gets the text")
    (ok (shows-p run (format nil "P: ~A" (marks 9))) "a mark for each character typed")
    (press run :backspace)
    (ok (equal (row-of run "P: ") (format nil "P: ~A" (marks 8))))
    (input run (tui:make-paste-message :text "Viridian"))
    (ok (shows-p run (marks 16)) "a paste too")
    (focus-on run '("main" "a"))
    (type-text run "xyz")
    (ok (member (marks 9) (screen run) :test #'equal))
    (ok (null (leaks (screen run))))
    (ok (null (leaks (capture run))))))

(deftest the-cursor-of-a-secret-field
  ;; the person sees where the cursor is: its cell is inverse
  (let ((run (start (secret-fields) :cols 40 :rows 16)))
    (flet ((cursor ()
             (let ((canvas (tui:make-canvas 40 16))
                   (y (second (find-on-screen run "P: "))))
               (uit:ui-tui-draw run canvas)
               (loop for x from 3 below 40
                     when (tp:style-inverse (tp:cell-style (tui:canvas-cell canvas x y)))
                       return (- x 3)))))
      (focus-on run '("main" "p"))
      (ok (eql 7 (cursor)) "at the end")
      (press run :arrow-left)
      (press run :arrow-left)
      (ok (eql 5 (cursor)))
      (press run :home)
      (ok (eql 0 (cursor))))))

(deftest a-capture-does-not-tell-the-length
  (flet ((captures (field area)
           (let ((run (start (secret-fields :field field :area area) :cols 40 :rows 16)))
             (list (capture run "p") (capture run "a") (capture run "s") (capture run)))))
    (let ((long (captures "hunter2" (format nil "open~%sesame"))))
      (ok (equal long (captures "x" "y")) "the same rows for other texts")
      (ok (equal long (captures "" "")) "and for none")
      (ok (equal (first long) (list (format nil "P: ~A" (marks 8)))))
      (ok (notany #'leaks long))))
  (testing "in a row, where the place of a neighbour would tell it"
    (flet ((row (text)
             (start (window-of
                     (ui:stack (list (ui:text-input "p" :key "p" :value text :a11y '(:secret t))
                                     (ui:button "Go" :key "go"))
                               :key "row" :direction :horizontal))
                    :cols 40 :rows 6)))
      (ok (equal (capture (row "x")) (capture (row "hunter2hunter2"))))))
  (testing "a capture leaves the person's screen as it was"
    (let* ((run (start (secret-fields) :cols 40 :rows 16))
           (before (screen run)))
      (capture run "p")
      (ok (equal before (screen run))))))

(deftest a-secret-does-not-reach-the-clipboard
  ;; the backend has no selection and no copy key; the keys that copy or cut
  ;; elsewhere write nothing
  (let* ((run (start (secret-fields) :cols 40 :rows 16))
         (backend (ui:ui-run-backend run)))
    (focus-on run '("main" "p"))
    (dolist (key '((:a "a") (:c "c") (:x "x") (:k "k") (:u "u") (:w "w")))
      (press run (first key) :modifiers '(:ctrl)))
    (press run :insert :modifiers '(:ctrl))
    (ok (null (ui:backend-clipboard-read backend)))))

(deftest an-agent-types-a-secret
  (let ((run (start (secret-fields) :cols 40 :rows 16 :agent-access :act)))
    (ui:ui-act '("main" "p") :change :value "Crimson" :run run)
    (ui:ui-run-step run)
    (ok (null (leaks (screen run))))
    (ok (null (leaks (capture run))))))

(deftest secret-texts-that-are-no-fields
  ;; ui-protocol hides :TEXT of a secret node as it does :VALUE
  (let ((run (start (window-of (ui:badge "sesame" :key "b" :a11y '(:secret t))
                               (ui:code-block "hunter2" :key "c" :a11y '(:secret t)))
                    :cols 40 :rows 6)))
    (ok (shows-p run (format nil "(~A)" (marks 6))))
    (ok (shows-p run (marks 7)))
    (ok (null (leaks (screen run))))
    (ok (null (leaks (capture run))))))
