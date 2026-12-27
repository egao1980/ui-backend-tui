(defsystem "ui-backend-tui"
  :version "0.5.1"
  :description "Terminal backend for ui-protocol: the node tree drawn in cells through tui-protocol"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on (;; 0.19.1: the version the wider vocabulary was written and tested on
               (:version "ui-protocol" "0.19.1")
               ;; the node classes the mapping dispatches on, and KEY-CHORD
               (:version "canvas-protocol" "0.17.1")
               ;; the loop, the cell canvas, the input messages; its widgets
               (:version "tui-protocol" "0.4.0")
               "tui-protocol/widgets"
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
  :in-order-to ((test-op (test-op "ui-backend-tui/tests"))))

(defsystem "ui-backend-tui/tests"
  :depends-on ("ui-backend-tui"
               "ui-protocol/headless"
               "ui-protocol/gallery"
               ;; the in-memory terminal: no test needs a console
               (:version "tui-backend-terminal" "0.1.0")
               (:version "terminal-backend-lisp" "0.2.2")
               "bordeaux-threads"
               (:version "rove" "0.15.1")
               (:version "rove-fixtures" "0.1.2"))
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "support")
               (:file "rules-test")
               (:file "layout-test")
               (:file "input-test")
               (:file "surface-test")
               (:file "agent-test")
               (:file "secret-test")
               (:file "read-only-test")
               (:file "vocabulary-test")
               (:file "loop-test")
               (:file "probe-test"))
  :perform (test-op (o c)
                    (unless (symbol-call :rove :run c)
                      (error "tests failed for ~A" (component-name c)))))
