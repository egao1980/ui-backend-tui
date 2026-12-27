(in-package #:ui-backend-tui/tests)

;;; Chords above ASCII (#9), and canvas-protocol's vectors/key-chords.json on the
;;; keys of a terminal.

(defun vector-rows (list)
  "The rows of LIST in the vectors file: functions, field name -> value, null as NIL."
  (let ((data (stack-json:decode (uiop:read-file-string (canvas:key-chord-vectors-pathname)
                                                        :external-format :utf-8))))
    (loop for row across (gethash list data)
          collect (let ((row row))
                    (lambda (field)
                      (let ((value (gethash field row)))
                        (if (eq value :null) nil value)))))))

(defun key-keyword (name)
  "\"ArrowUp\" -> :ARROW-UP: the key message key of a KeyboardEvent.key name."
  (intern (string-upcase (with-output-to-string (out)
                           (loop for char across name
                                 for before = nil then last
                                 for last = char
                                 do (when (and before (upper-case-p char) (lower-case-p before))
                                      (write-char #\- out))
                                    (write-char char out))))
          :keyword))

(defun terminal-key (name &key ctrl alt shift meta)
  "The message of a terminal for the key press NAME, a KeyboardEvent.key."
  (let ((named (find name canvas:+canvas-key-names+ :test #'equal)))
    (key (cond (named (key-keyword name))
               ((= (length name) 1) (values (tui:char-key (char name 0))))
               (t :unidentified))
         :text (if named nil name)
         :modifiers (append (and ctrl '(:ctrl)) (and alt '(:alt)) (and shift '(:shift))
                            (and meta '(:super))))))

(deftest event-vectors
  (let ((judged 0))
    (dolist (row (vector-rows "events"))
      (flet ((at (field) (funcall row field)))
        ;; a terminal has no message for a modifier alone, a dead key or a composition,
        ;; and F13 is no chord a program can ask for
        (when (and (at "chord") (string/= (at "key") "F13"))
          (incf judged)
          (ok (equal (at "chord")
                     (uit:ui-tui-chord (terminal-key (at "key") :ctrl (at "ctrlKey")
                                                                :alt (at "altKey")
                                                                :shift (at "shiftKey")
                                                                :meta (at "metaKey"))))
              (format nil "~A ~@[(~A)~]" (at "chord") (at "note"))))))
    (ok (<= 20 judged) "the file has its events")))

(defun chord-key (chord)
  "The key message of the canonical CHORD."
  (let* ((end (1+ (or (position #\+ chord :from-end t) -1)))
         (words (uiop:split-string (subseq chord 0 end) :separator "+"))
         (name (subseq chord end)))
    (flet ((word-p (word) (and (member word words :test #'equal) t)))
      (terminal-key name :ctrl (word-p "Ctrl") :alt (word-p "Alt")
                         :shift (word-p "Shift") :meta (word-p "Meta")))))

(deftest a-shortcut-as-a-program-writes-it
  ;; the \"chords\" rows: INPUT is what a program writes, in a subscription and in a
  ;; menu item; the key press of its chord reaches both
  (dolist (row (vector-rows "chords"))
    (let* ((input (funcall row "input"))
           (chord (funcall row "chord"))
           (key (and chord (chord-key (canvas:resolve-key-chord chord :other)))))
      (flet ((run-with (children &rest options)
               (start (apply #'program
                             (lambda (model)
                               (declare (ignore model))
                               (list (ui:window (append children (list (ui:text "hi")))
                                                :key "main" :title "T")))
                             :update (lambda (model message) (declare (ignore message)) model)
                             options))))
        (when chord
          (testing (format nil "~S" input)
            (ok (equal (list (list nil :shortcut input))
                       (input (run-with '() :subscriptions
                                        (lambda (model)
                                          (declare (ignore model))
                                          (list (list :shortcut input '(:hit)))))
                              key))
                "subscribed")
            (ok (equal '(("main" "bar" "file" "it") :click)
                       (first (input (run-with
                                      (list (ui:menu-bar
                                             (list (ui:menu "File"
                                                            (list (ui:menu-item "It" :key "it"
                                                                                     :shortcut input
                                                                                     :on-click '(:it)))
                                                            :key "file"))
                                             :key "bar")))
                                     key)))
                "of a menu item")))))))

(deftest-parametrize chords-above-ascii
    ((key-arguments expected)
     ('(:unidentified :text "é") "é")
     ('(:unidentified :text "é" :modifiers (:ctrl)) "Ctrl+é")
     ('(:unidentified :text "É" :modifiers (:shift)) "Shift+é")
     ('(:unidentified :text "ж" :modifiers (:alt)) "Alt+ж")
     ('(:unidentified :text "中" :modifiers (:shift)) "中")
     ('(:unidentified :text "£" :modifiers (:shift :ctrl)) "Ctrl+£")
     ;; in ASCII the same: the character already says Shift
     ('(:slash :text "?" :modifiers (:shift)) "?")
     ('(:digit-1 :text "!" :modifiers (:shift)) "!")
     ;; no text, as a terminal reports Ctrl: the character of the US layout
     ('(:slash :modifiers (:ctrl)) "Ctrl+/")
     ('(:slash :modifiers (:ctrl :shift)) "Ctrl+?")
     ('(:equal :modifiers (:ctrl :shift)) "Ctrl+Plus")
     ;; no chord
     ('(:unidentified :text "ab") nil)
     ('(:unidentified :modifiers (:ctrl)) nil))
  (ok (equal expected (uit:ui-tui-chord (apply #'key key-arguments)))))

(deftest a-letter-and-its-mark-are-one-key
  (let ((mark (string (code-char #x301))))
    (ok (equal "Ctrl+é" (uit:ui-tui-chord
                         (key :unidentified :text (concatenate 'string "e" mark)
                                            :modifiers '(:ctrl)))))
    (ok (null (uit:ui-tui-chord (key :unidentified :text mark))) "a mark alone is none")))

(deftest typing-above-ascii-is-typing
  (let ((run (start (program (lambda (model)
                               (list (ui:window (list (ui:text-input "f" :label "F" :key "f"
                                                                         :value (getf model :value)
                                                                         :on-change '(:set :value)))
                                                :key "main" :title "T")))
                             :init '(:value "") :update #'set-update
                             :subscriptions (lambda (model)
                                              (declare (ignore model))
                                              '((:shortcut "é" (:set :hit t))))))))
    (focus-on run '("main" "f"))
    (ok (equal '((("main" "f") :change "é")) (press run :unidentified :text "é"))
        "in a field a character is typed, whatever shortcut it is")
    (ok (null (getf (ui:ui-model run) :hit)))))

(defun terminal-keys (string)
  "The messages of the bytes STRING, one byte a character, that a terminal sends."
  (tui:decode-input (tui:make-input-decoder)
                    (map '(vector (unsigned-byte 8)) #'char-code string)))

(deftest a-character-that-ctrl-keeps-from-being-typed
  (let* ((e-acute (string (code-char 233)))
         (run (start (program (lambda (model)
                                (list (ui:window (list (ui:text-input "f" :label "F" :key "f"
                                                                          :value (getf model :value)
                                                                          :on-change '(:set :value)))
                                                 :key "main" :title "T")))
                              :init '(:value "") :update #'set-update
                              :subscriptions (lambda (model)
                                               (declare (ignore model))
                                               (list (list :shortcut (format nil "Ctrl+~a" e-acute)
                                                           '(:set :hit t))))))))
    (focus-on run '("main" "f"))
    (dolist (bytes '("[233;5u" "[27;5;233~"))
      (let ((message (first (terminal-keys (format nil "~c~a" (code-char 27) bytes)))))
        (testing bytes
          (ok (equal (format nil "Ctrl+~a" e-acute) (uit:ui-tui-chord message)))
          (input run message)
          (ok (getf (ui:ui-model run) :hit) "the shortcut")
          (ok (equal "" (getf (ui:ui-model run) :value)) "nothing is typed"))))
    (testing "with no shortcut for it nothing is typed either"
      (ok (null (input run (first (terminal-keys (format nil "~c[232;5u" (code-char 27)))))))
      (ok (equal "" (getf (ui:ui-model run) :value)))))
  (testing "in ASCII the key and Shift decide, as before"
    (loop for (bytes chord) in '(("[49;6u" "Ctrl+!") ("[47;5u" "Ctrl+/") ("[99;6u" "Ctrl+Shift+c"))
          do (ok (equal chord (uit:ui-tui-chord
                               (first (terminal-keys (format nil "~c~a" (code-char 27) bytes)))))))))
