;;; ui-backend-tui: a ui-protocol backend that draws the node tree in terminal
;;; cells through tui-protocol. Contract: cl-stack docs/capabilities/ui.md,
;;; section "Terminal backend rules (U6)", and the Rove tests under tests/.
;;;
;;; Only exported names of the systems below are used, as written in the code
;;; with these nicknames.
(defpackage #:ui-backend-tui
  (:use #:cl)
  (:local-nicknames (#:ui #:stack-ui)
                    (#:canvas #:canvas-protocol)
                    (#:tui #:tui-protocol)
                    (#:tw #:tui-protocol/widgets)
                    (#:tp #:terminal-protocol)
                    (#:logic #:logic-protocol)
                    (#:optimize #:optimize-protocol))
  (:export
   ;; the backend
   #:ui-tui-backend #:make-ui-tui-backend
   #:ui-tui-backend-terminal #:ui-tui-backend-cols #:ui-tui-backend-rows
   #:ui-tui-backend-rules #:ui-tui-backend-clipboard
   ;; a ui run hosted in a tui-protocol loop
   #:ui-tui-program #:make-ui-tui-program #:ui-tui-program-run #:ui-tui-program-backend
   ;; driving a run with no loop: one message in, one screen out
   #:ui-tui-input #:ui-tui-draw
   ;; reading the terminal back
   #:ui-tui-screen #:ui-tui-rect #:ui-tui-snapshot
   #:ui-tui-focus #:ui-tui-focus-order #:ui-tui-surface #:ui-tui-window
   ;; rules and layout as data
   #:ui-tui-rules #:ui-tui-chord #:ui-tui-row-problem
   ;; units: one cell in logical pixels
   #:+cell-width+ #:+cell-height+))
