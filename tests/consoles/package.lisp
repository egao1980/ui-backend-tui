(defpackage #:ui-backend-tui/consoles
  (:use #:cl #:rove)
  (:local-nicknames (#:ui #:stack-ui)
                    (#:uit #:ui-backend-tui)
                    (#:gallery #:stack-ui-gallery)
                    (#:tui #:tui-protocol)
                    (#:tp #:terminal-protocol)
                    (#:pty #:pty-protocol)
                    (#:process #:process-protocol)))
