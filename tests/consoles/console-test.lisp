(in-package #:ui-backend-tui/consoles)

(defparameter *given-back* '(:screen :primary :cursor-visible t :modes ()))

(defun shows-p (console string)
  (find-if (lambda (line) (search string line))
           (getf (tp:terminal-snapshot (console-term console) :cells nil) :lines)))

(defun escape (string)
  "ESC and STRING, as octets."
  (sb-ext:string-to-octets (format nil "~c~a" (code-char 27) string) :external-format :utf-8))

(defmacro same-after (console what shown &body body)
  "BODY acts on CONSOLE and its twin: the screens are the same, and hold SHOWN."
  `(testing ,what
     ,@body
     (ok (null (screen-differences ,console)))
     (ok (shows-p ,console ,shown))))

(deftest a-program-on-a-console
  (with-console (console :run :desk)
    (let ((before (report-of console :before :timeout *start-timeout*)))
      (ok before)
      (start-twin console :desk)
      (same-after console "wide characters, emoji, marks and colours" "(注意) (bad)")
      (same-after console "typing" "Hello, Zoé 注押x!" (type-string console "Zoé 注押x"))
      (same-after console "the caret" "Hello, Zoé 注x!"
                  (type-key console :arrow-left)
                  (type-key console :backspace))
      (same-after console "a paste of two lines" "Hello, Zoé 注a 寿司bx!"
        (type-octets console (escape (format nil "[200~~a 寿司~cb~c[201~~" #\Return (code-char 27)))))
      (same-after console "a control key" "Chord: Ctrl+s" (type-octets console #(19)))
      (same-after console "a function key" "Chord: F5" (type-key console :f5))
      (same-after console "Alt and a letter" "Chord: Alt+x" (type-octets console (escape "x")))
      (same-after console "Ctrl and an arrow" "Chord: Ctrl+ArrowRight"
        (type-key console :arrow-right :modifiers '(:ctrl)))
      (same-after console "Alt and a letter of another script" "Chord: Alt+ж"
        (type-octets console (escape "ж")))
      (same-after console "Ctrl and a letter with an accent" "Chord: Ctrl+é"
        (type-octets console (escape "[233;5u")))
      (same-after console "a click" "Presses: 1" (click console 4 5))
      (same-after console "the focus leaves and comes back" "Presses: 1"
                  (type-octets console (escape "[O"))
                  (type-octets console (escape "[I")))
      (same-after console "a smaller terminal" "Presses: 1" (resize console 50 12))
      (same-after console "a larger one" "Presses: 1" (resize console 110 34))
      (testing "a normal end gives the terminal back"
        (type-octets console #(17))
        (let ((after (report-of console :after)))
          (ok (equal (getf after :how) :returned))
          (ok (equal (getf after :state) (getf before :state))))
        (ok (eql (exit-code console) 0))
        (ok (equal (terminal-state console) *given-back*))))))

(deftest emoji-in-a-field
  (with-console (console :run :desk)
    (ok (report-of console :before :timeout *start-timeout*))
    (start-twin console :desk)
    (same-after console "typing" "Hello, a🍣注🎉b!" (type-string console "a🍣注🎉b"))
    (same-after console "a letter between two of them" "Hello, a🍣x注🎉b!"
      (loop repeat 3 do (type-key console :arrow-left))
      (type-string console "x"))
    (same-after console "backspace over one" "Hello, a注🎉b!"
      (type-key console :backspace)
      (type-key console :backspace))
    (same-after console "delete over one" "Hello, a注b!"
      (type-key console :arrow-right)
      (type-key console :delete))
    (same-after console "a paste" "Hello, a注🍣 🎉b!"
      (type-octets console (escape (format nil "[200~~🍣 🎉~c[201~~" (code-char 27)))))
    (same-after console "a selection" "Hello, a注🍣 🎉b!"
      (loop repeat 3 do (type-key console :arrow-left :modifiers '(:shift))))
    (same-after console "typing over the selection" "Hello, a注🚀b!"
      (type-string console "🚀"))
    (same-after console "one of several characters" "Hello, a注🚀👍🏽b!"
      (type-string console "👍🏽"))
    (same-after console "backspace over it" "Hello, a注🚀b!" (type-key console :backspace))
    (same-after console "over a flag and back, and a letter" "Hello, a注🚀x🇩🇪b!"
      (type-string console "🇩🇪")
      (type-key console :arrow-left)
      (type-string console "x"))
    (type-octets console #(17))
    (ok (eql (exit-code console) 0))))

(deftest an-error-gives-the-terminal-back
  (testing "an error that the program handles outside the run"
    (with-console (console :run :desk)
      (let ((before (report-of console :before :timeout *start-timeout*)))
        (start-twin console :desk)
        (ok (null (screen-differences console)))
        (write-octets console #(24))
        (let ((after (report-of console :after)))
          (ok (search "the desk broke" (princ-to-string (getf after :how))))
          (ok (equal (getf after :state) (getf before :state))))
        (exit-code console)
        (ok (equal (terminal-state console) *given-back*)))))
  (testing "an error that ends the process"
    (with-console (console :uncaught :desk :victim t)
      (let ((before (report-of console :before :timeout *start-timeout*)))
        (ok (report-of console :before :victim t :timeout *start-timeout*))
        (start-twin console :desk)
        (ok (null (screen-differences console)))
        (write-octets console #(24))
        (ok (equal (getf (report-of console :after) :state) (getf before :state)))
        (exit-code console)
        (ok (equal (terminal-state console) *given-back*))
        (ok (shows-p console "unhandled condition in --disable-debugger mode")
            "the report is on the main screen")))))

;; Nothing can run in a killed process, so this is what the README tells about.
(deftest a-killed-program-leaves-the-terminal-as-it-was-in-use
  (with-console (console :run :desk :victim t)
    (ok (report-of console :before :victim t :timeout *start-timeout*))
    (start-twin console :desk)
    (ok (null (screen-differences console)))
    (kill console)
    (ok (report-of console :after) "the process that started it goes on")
    (exit-code console)
    (ok (eq (getf (terminal-state console) :screen) :alternate))))

(defun check-gallery-program (console name)
  "NAME runs on CONSOLE: keys, then the other of two sizes."
  (testing (string-downcase name)
    (start-twin console name)
    (ok (null (screen-differences console)) "at the start")
    (dolist (key '(:tab :enter :arrow-down :arrow-right :tab :space :end :tab :enter :home))
      (type-key console key))
    (type-string console "ab 注")
    (ok (null (screen-differences console)) "after some keys")
    (if (= (tp:terminal-size (console-term console)) 80)
        (resize console 46 14)
        (resize console 80 24))
    (ok (null (screen-differences console)) "in another size")))

(deftest the-gallery-on-a-console
  ;; one child runs them all, so it takes and gives back its terminal each time;
  ;; :windows is last because Ctrl+c only hides its window
  (let ((names '(:counter :form :todo :browser :clock)))
    (with-console (console :run names)
      (let ((before (report-of console :before :timeout *start-timeout*)))
        (dolist (name names)
          (check-gallery-program console name)
          (write-octets console #(3)))
        (let ((after (report-of console :after)))
          (ok (eq (getf after :how) :returned))
          (ok (equal (getf after :state) (getf before :state)))))
      (ok (eql (exit-code console) 0))
      (ok (equal (terminal-state console) *given-back*))))
  (with-console (console :run :windows)
    (ok (report-of console :before :timeout *start-timeout*))
    (check-gallery-program console :windows)))
