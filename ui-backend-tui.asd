(defsystem "ui-backend-tui"
  :version "0.8.2"
  :description "Terminal backend for ui-protocol: the node tree drawn in cells through tui-protocol"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on (;; 0.24.0: UI-FORM-FIELDS, what a submit carries
               (:version "ui-protocol" "0.24.0")
               ;; the node classes the mapping dispatches on, KEY-CHORD-P and
               ;; KEY-EVENT-CHORD
               (:version "canvas-protocol" "0.17.1")
               ;; the loop, the cell canvas, the input messages; its widgets, with
               ;; the Unicode backend (canvas-protocol has it too), so that an emoji
               ;; of several characters is one in a field
               (:version "tui-protocol" "0.12.0")
               "tui-protocol/graphemes"
               ;; cell styles
               (:version "terminal-protocol" "0.2.0")
               ;; the rules (src/rules.lisp); the Datalog backend sets
               ;; LOGIC-PROTOCOL:*LOGIC-BACKEND* when it loads
               (:version "logic-protocol" "0.8.1")
               (:version "logic-backend-datalog" "0.8.1")
               ;; rows and grids share their width through a constraint problem;
               ;; the Cassowary backend sets *OPTIMIZE-BACKEND* when it loads
               (:version "optimize-protocol" "0.2.0")
               (:version "optimize-backend-cassowary" "0.1.0")
               "bordeaux-threads")
  :pathname "src"
  :serial t
  :components ((:file "package")
               (:file "rules")
               (:file "backend")
               (:file "told")
               (:file "secrets")
               (:file "mirror")
               (:file "judge")
               (:file "rows")
               (:file "layout")
               (:file "widgets")
               (:file "intents")
               (:file "gestures")
               (:file "clock")
               (:file "program"))
  :in-order-to ((test-op (test-op "ui-backend-tui/tests" "ui-backend-tui/consoles"))))

;; the CONSTRAINED container of ui-layout; a program without one loads neither
(defsystem "ui-backend-tui/layout"
  :description "ui-layout's constrained container in a terminal"
  :depends-on ("ui-backend-tui"
               ;; 0.4.0: the version it was tested on
               (:version "ui-layout" "0.4.0")
               ;; the report of a layout that cannot hold
               "log-protocol")
  :pathname "src"
  :components ((:file "constrained")))

(defsystem "ui-backend-tui/wire"
  :description "Another terminal on one run: a view of ui-wire drawn in a terminal"
  :depends-on ("ui-backend-tui"
               ;; 0.10.0: the version it was tested on
               (:version "ui-wire" "0.10.0")
               "bordeaux-threads")
  :pathname "src"
  :components ((:file "wire")))

(defsystem "ui-backend-tui/tests"
  :depends-on ("ui-backend-tui"
               "ui-protocol/headless"
               "ui-protocol/gallery"
               ;; the in-memory terminal: no test needs a console
               (:version "tui-backend-terminal" "0.2.0")
               "ui-backend-tui/layout"
               "ui-backend-tui/wire"
               "ui-layout/gallery"
               (:version "terminal-backend-lisp" "0.2.2")
               "json-protocol"
               "policy-protocol"
               "bordeaux-threads"
               (:version "rove" "0.15.1")
               (:version "rove-fixtures" "0.1.2"))
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "support")
               (:file "rules-test")
               (:file "chord-test")
               (:file "layout-test")
               (:file "input-test")
               (:file "surface-test")
               (:file "agent-test")
               (:file "secret-test")
               (:file "read-only-test")
               (:file "text-selection-test")
               (:file "vocabulary-test")
               (:file "loop-test")
               (:file "probe-test")
               (:file "constrained-test")
               (:file "wire-test")
               (:file "approval-test"))
  :perform (test-op (o c)
                    (unless (symbol-call :rove :run c)
                      (error "tests failed for ~A" (component-name c)))))

;; the same on real consoles: a child Lisp on a pseudo terminal (ConPTY on
;; Windows, no window), read back through a terminal emulator. SBCL only.
(defsystem "ui-backend-tui/consoles"
  :depends-on ("ui-backend-tui"
               "ui-protocol/gallery"
               (:version "tui-backend-tty" "0.2.1")
               (:version "pty-backend-native" "0.3.1")
               (:version "pty-protocol" "0.2.0")
               (:version "process-protocol" "0.18.0")
               (:version "terminal-backend-lisp" "0.2.2")
               (:version "rove" "0.15.1"))
  :pathname "tests/consoles"
  :serial t
  :components ((:file "package")
               (:file "programs")
               ;; loaded by the child only
               (:static-file "child.lisp")
               (:file "harness")
               (:file "console-test"))
  :perform (test-op (o c)
                    (unless (symbol-call :rove :run c)
                      (error "tests failed for ~A" (component-name c)))))
