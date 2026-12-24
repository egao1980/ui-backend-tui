(defsystem "ui-backend-tui"
  :version "0.1.0"
  :description "Terminal backend for ui-protocol: the node tree drawn in cells through tui-protocol"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "ui-protocol" "0.4.0")
               (:version "tui-protocol" "0.4.0"))
  :pathname "src"
  :serial t
  :components ((:file "package"))
  :in-order-to ((test-op (test-op "ui-backend-tui/tests"))))

(defsystem "ui-backend-tui/tests"
  :depends-on ("ui-backend-tui" (:version "rove" "0.15.1") (:version "rove-fixtures" "0.1.2"))
  :pathname "tests"
  :serial t
  :components ((:file "package"))
  :perform (test-op (o c)
             (unless (symbol-call :rove :run c)
               (error "tests failed for ~A" (component-name c)))))
