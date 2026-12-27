(in-package #:ui-backend-tui/tests)

;;; The caret and the selection of a text field for agents (#17): the cases of
;;; ui-protocol's tests/text-selection-test.lisp, where the person is the keyboard.

(defparameter +clef+ (string (code-char #x1D11E))
  "One character outside the BMP.")

(defun text-view (model)
  (destructuring-bind (&key (value "ab") secret read-only (enabled t) upcase &allow-other-keys) model
    (list (ui:window (list (ui:text-input "x" :label "X" :key "x" :on-change '(:typed)
                                              :value (if upcase (string-upcase value) value)
                                              :read-only read-only :enabled enabled
                                              :a11y (and secret '(:secret t)))
                           (ui:textarea "n" :label "N" :key "n"
                                            :initial-value (format nil "one~%two"))
                           (ui:text-input "q" :label "Q" :key "q" :value "quiet")
                           (ui:number-input "i" :label "I" :key "i" :value 12 :on-change '(:number))
                           (ui:button "B" :key "b" :on-click '(:clicked)))
                     :title "T" :key "w"))))

(defun text-update (model message)
  "The model is a plist; :LOG has the messages, newest first."
  (let ((model (list* :log (cons message (getf model :log)) model)))
    (case (first message)
      (:typed (list* :value (second message) model))
      (:put (append (rest message) model))
      (t model))))

(defun text-run (&key model (access :act))
  (start (program #'text-view :init model :update #'text-update) :agent-access access))

(defun field-node (run &optional (key "x"))
  (ui:ui-tree :run run :root (list "w" key)))

(defun field-shows (run &optional (key "x"))
  "-> (value caret selection) as an agent reads them."
  (let ((node (field-node run key)))
    (list (getf node :value) (getf node :caret :none) (getf node :selection :none))))

(defun messages (run)
  (reverse (getf (ui:ui-model run) :log)))

(defun text-act (run action &optional value (key "x") &rest options)
  (apply #'ui:ui-act (list "w" key) action :value value :run run options))

(defun put-model (run &rest plist)
  "The program changes its model."
  (ui:ui-send (cons :put plist) run)
  (ui:ui-run-step run))

(defun person-selects (run key anchor caret)
  "The person goes to the field KEY and selects from ANCHOR to CARET."
  (focus-on run (list "w" key))
  ;; Home is the start of the line, and a textarea has several
  (loop repeat 20 do (press run :arrow-left))
  (loop repeat anchor do (press run :arrow-right))
  (loop repeat (abs (- caret anchor))
        do (press run (if (< anchor caret) :arrow-right :arrow-left) :modifiers '(:shift))))

(defun refusal (thunk)
  "-> the UI-NOT-ACTIONABLE that THUNK signals, and (reason action key-path) of it."
  (handler-case (funcall thunk)
    (ui:ui-not-actionable (c)
      (values c (list (ui:ui-error-reason c) (ui:ui-error-action c) (ui:ui-error-key-path c))))
    (:no-error (&rest values) (declare (ignore values)) nil)))

(defmacro refused (&body body)
  `(nth-value 1 (refusal (lambda () ,@body))))

;;; ---- reading ----

(deftest an-agent-reads-the-caret
  (let ((run (text-run)))
    (ok (equal '("ab" 2 :none) (field-shows run)) "the caret starts at the end")
    (person-selects run "x" 1 1)
    (ok (equal '("ab" 1 :none) (field-shows run)))
    (person-selects run "x" 2 0)
    (ok (equal '("ab" 0 (2 0)) (field-shows run)) "the anchor first, then the caret")
    (ok (equal '(:change :focus :select-text :insert-text)
               (getf (field-node run) :actions)))
    (testing "a view-owned value, with a line end in it"
      (person-selects run "n" 3 4)
      (ok (equal (list :value (format nil "one~%two") :caret 4 :selection '(3 4))
                 (ui:ui-node-state '("w" "n") :run run))))
    (testing "no text field"
      (dolist (key '("i" "b"))
        (ok (eq :none (second (field-shows run key))))
        (ok (null (intersection '(:select-text :insert-text)
                                (getf (field-node run key) :actions))))))
    (ok (null (messages run)) "moving and selecting are no events")))

;;; ---- setting ----

(deftest an-agent-sets-the-selection
  (let ((run (text-run)))
    (ok (equal '(:ops 0 :changed nil :closed nil) (text-act run :select-text '(0 2))))
    (ok (equal '("ab" 2 (0 2)) (field-shows run)))
    (text-act run :select-text '(1 1))
    (ok (equal '("ab" 1 :none) (field-shows run)))
    (ok (null (messages run)) "no event")
    (testing "a place the text does not have"
      (ok (equal '(:outside-text :select-text ("w" "x"))
                 (refused (text-act run :select-text '(0 3)))))
      (ok (equal '("ab" 1 :none) (field-shows run)) "it is not moved to a place near it"))
    (testing "what the person types next goes there"
      (text-act run :select-text '(0 1))
      (focus-on run '("w" "x"))
      (type-text run "z")
      (ok (equal '("zb" 1 :none) (field-shows run))))))

;;; ---- inserting ----

(deftest an-agent-inserts-at-the-caret
  (let ((run (text-run)))
    (person-selects run "x" 1 1)
    (text-act run :insert-text "--")
    (ok (equal '("a--b" 3 :none) (field-shows run)) "the caret is behind it")
    (ok (shows-p run "X: a--b") "it is on the screen")
    (ok (equal '((:typed "a--b")) (messages run)) "one change")
    (testing "in place of the selection, whichever end the caret is at"
      (text-act run :select-text '(3 1))
      (text-act run :insert-text "+")
      (ok (equal '("a+b" 2 :none) (field-shows run))))
    (testing "nothing in place of it"
      (text-act run :select-text '(0 2))
      (text-act run :insert-text "")
      (ok (equal '("b" 0 :none) (field-shows run))))
    (testing "a view-owned value"
      (person-selects run "n" 3 4)
      (text-act run :insert-text "+" "n")
      (ok (equal '("one+two" 4 :none) (field-shows run "n"))))
    (testing "an insert that leaves the text as it was is one change too"
      (let ((before (length (messages run))))
        (text-act run :insert-text "")
        (ok (equal '((:typed "b")) (nthcdr before (messages run))))))))

(deftest one-undo-for-an-insert
  (let ((run (text-run)))
    (person-selects run "x" 1 1)
    (type-text run "zz")
    (text-act run :select-text '(0 3))
    (text-act run :insert-text "long text")
    (ok (equal '("long textb" 9 :none) (field-shows run)))
    (ok (equal '((("w" "x") :change "azzb")) (press run :z :modifiers '(:ctrl)))
        "one Ctrl+z takes the whole insert back, and the program hears of it")
    (ok (equal '("azzb" 3 (0 3)) (field-shows run)) "with the selection it was put in place of")
    (press run :y :modifiers '(:ctrl))
    (ok (equal '("long textb" 9 :none) (field-shows run)) "and Ctrl+y brings it again")
    (press run :z :modifiers '(:ctrl))
    (press run :z :modifiers '(:ctrl))
    (ok (equal "ab" (first (field-shows run))) "what the person typed before is a step of its own")))

(deftest a-letter-typed-between-the-read-and-the-act
  (let ((run (text-run)))
    (person-selects run "x" 1 1)
    (ok (equal '("ab" 1 :none) (field-shows run)))
    ;; the person types; the run has not handled it yet
    (uit:ui-tui-input run (key :p :text "P" :modifiers '(:shift)))
    (text-act run :insert-text "-")
    (ok (equal "aP-b" (getf (ui:ui-model run) :value)) "no letter is lost")
    (ok (equal '((:typed "aPb") (:typed "aP-b")) (messages run)) "two edits, in order")
    (ok (equal '("aP-b" 3 :none) (field-shows run)))
    (testing "and handled already"
      (type-text run "Q")
      (text-act run :insert-text "-")
      (ok (equal "aP-Q-b" (getf (ui:ui-model run) :value))))))

(deftest an-agent-that-says-what-it-read
  (let ((run (text-run)))
    (person-selects run "x" 1 1)
    (let ((commit (ui:ui-run-commit run)))
      (type-text run "P")
      (loop for (action value) in '((:insert-text "-") (:select-text (0 2)))
            do (ok (typep (refusal (lambda () (text-act run action value "x" :commit commit)))
                          'ui:ui-stale-change))
               (ok (typep (refusal (lambda () (text-act run action value "x" :saw "ab")))
                          'ui:ui-stale-change)))
      (ok (equal '("aPb" 2 :none) (field-shows run)) "and nothing was done")
      (handler-bind ((ui:ui-stale-change (lambda (c) (declare (ignore c)) (invoke-restart 'ui:force))))
        (text-act run :insert-text "-" "x" :saw "ab"))
      (ok (equal "aP-b" (getf (ui:ui-model run) :value)))
      (text-act run :select-text '(0 1) "x" :saw "aP-b")
      (text-act run :insert-text "A" "x" :saw "aP-b")
      (ok (equal "AP-b" (getf (ui:ui-model run) :value))))))

(deftest the-program-has-the-last-word
  (let ((run (text-run :model '(:upcase t))))
    (ok (equal '("AB" 2 :none) (field-shows run)))
    (text-act run :insert-text "c")
    (ok (equal '("ABC" 3 :none) (field-shows run)))
    (testing "a program that writes the text another way leaves the caret where it is"
      (person-selects run "x" 1 1)
      (type-text run "d")
      (ok (equal '("ADBC" 2 :none) (field-shows run))))
    (put-model run :value "z")
    (ok (equal '("Z" 1 :none) (field-shows run)) "a caret is held to a shorter text")))

(deftest an-index-counts-lisp-characters
  (let* ((text (concatenate 'string "a" +clef+ "b"))
         (run (text-run :model (list :value text))))
    (ok (equal (list text 3 :none) (field-shows run)) "not UTF-16 units, not bytes, not cells")
    (text-act run :select-text '(1 2))
    (text-act run :insert-text (concatenate 'string +clef+ +clef+))
    (ok (equal (list (concatenate 'string "a" +clef+ +clef+ "b") 3 :none) (field-shows run)))
    (ok (equal '(:outside-text :select-text ("w" "x"))
               (refused (text-act run :select-text '(5 5)))))))

;;; ---- refusals ----

(deftest-parametrize a-field-that-takes-no-text
    ((model key selects reason)
     ('(:enabled nil) "x" nil :disabled)
     ('(:read-only t) "x" t :no-handler)
     ('() "q" t :no-handler))
  (let ((run (text-run :model model)))
    (ok (equal reason (first (refused (text-act run :insert-text "!" key)))))
    (ok (integerp (second (field-shows run key))) "its caret is still told")
    (if selects
        (progn (text-act run :select-text '(0 1) key)
               (ok (equal '(0 1) (third (field-shows run key))) "a person can select there, to copy"))
        (ok (equal reason (first (refused (text-act run :select-text '(0 1) key))))))
    (ok (null (messages run)))))

(deftest an-insert-is-a-change-to-the-access-policy
  (let ((run (text-run :access :read)))
    (ok (integerp (second (field-shows run))) "reading is reading")
    (loop for (action value) in '((:select-text (0 1)) (:insert-text "!"))
          do (ok (eq :denied (first (refused (text-act run action value)))))))
  (testing "a rule for :change holds for an insert"
    (let ((run (text-run :access (policy:make-policy
                                  :name "changes"
                                  :rules '((permit :id "all")
                                           (forbid :id "changes" :action "change"))))))
      (ok (eq :denied (first (refused (text-act run :insert-text "!")))))
      (text-act run :select-text '(0 1))
      (ok (equal '(0 1) (third (field-shows run)))))))

;;; ---- secrets ----

(deftest a-secret-field-tells-no-place
  (let ((run (text-run :model '(:secret t :value "hunter2"))))
    (person-selects run "x" 2 5)
    (let ((node (field-node run)))
      (ok (eq :none (getf node :caret :none)))
      (ok (eq :none (getf node :selection :none)))
      (ok (equal '(:change :focus :insert-text) (getf node :actions))))
    (ok (null (ui:ui-node-state '("w" "x") :run run)))
    (testing "a capture has neither its text nor how much of it is selected"
      (ok (equal (ui:ui-capture '("w" "x") :run run)
                 (ui:ui-capture '("w" "x") :run (text-run :model '(:secret t :value "other"))))))
    (testing "no selection is set: whether it fits would tell the length"
      (dolist (value '((0 1) (0 99)))
        (ok (equal '(:no-handler :select-text ("w" "x"))
                   (refused (text-act run :select-text value))))))
    (testing "an insert goes in and tells nothing"
      (let ((report (text-act run :insert-text "-")))
        (ok (equal "hu-r2" (getf (ui:ui-model run) :value)))
        (ok (equal '(:redacted) (getf (first (last (ui:ui-act-log :run run))) :payload)))
        (ok (equal report (text-act run :insert-text ""))
            "the same answer when there was nothing to replace")
        (ok (equal report (text-act run :change "else")) "and as for a whole value")))
    (testing "what it saw is never right"
      (let ((c (refusal (lambda () (text-act run :insert-text "-" "x" :saw "else")))))
        (ok (typep c 'ui:ui-stale-change))
        (ok (not (search (getf (ui:ui-model run) :value) (princ-to-string c))))))
    (testing "the mark goes"
      (put-model run :secret nil)
      (ok (integerp (second (field-shows run)))))))

;;; ---- the person ----

(defun inverse-cells (run key)
  "The columns of the field KEY's row that are drawn inverse, from its text on."
  (destructuring-bind (x y width height) (uit:ui-tui-rect run (list "w" key))
    (declare (ignore height))
    (let ((canvas (tui:make-canvas 80 24)))
      (uit:ui-tui-draw run canvas)
      (loop for column from (+ x 3) below (+ x width)
            when (tp:style-inverse (tp:cell-style (tui:canvas-cell canvas column y)))
              collect (- column x 3)))))

(deftest-parametrize a-selection-is-on-the-screen
    ((model)
     ('(:value "abcdef"))
     ('(:value "abcdef" :secret t))
     ('(:value "abcdef" :read-only t)))
  (let ((run (text-run :model model)))
    (person-selects run "x" 1 4)
    (ok (equal '(1 2 3) (inverse-cells run "x")))
    (person-selects run "x" 4 1)
    (ok (equal '(1 2 3) (inverse-cells run "x")) "backwards the same")))

(deftest a-read-only-field-is-not-undone
  (let ((run (text-run)))
    (focus-on run '("w" "x"))
    (type-text run "c")
    (put-model run :read-only t)
    (ok (null (press run :z :modifiers '(:ctrl))))
    (ok (equal "abc" (first (field-shows run))))))
