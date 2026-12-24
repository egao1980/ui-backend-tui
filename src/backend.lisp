(in-package #:ui-backend-tui)

;;; The terminal backend (brief: "Terminal backend rules (U6)").
;;;
;;; GIVEN: the names, lambda lists and docstrings below, the two constants and
;;; the class names. NOT IMPLEMENTED: everything else. The solver writes the
;;; slots, the ui-protocol backend methods (BACKEND-START ... BACKEND-CAPTURE),
;;; the tui-protocol program methods on UI-TUI-PROGRAM (TUI-INIT, TUI-UPDATE,
;;; TUI-VIEW) and the bodies, in this file or in files added to the system.
;;;
;;; One started run per UI-TUI-BACKEND. Every function that takes a RUN is a
;;; UI-thread operation: elsewhere it signals STACK-UI:UI-WRONG-THREAD with
;;; the function's name as the operation.

(defconstant +cell-width+ 8
  "Logical pixels in the width of one cell: a :RESIZE report gives the screen
as (* cols +cell-width+) by (* rows +cell-height+).")

(defconstant +cell-height+ 16
  "Logical pixels in the height of one cell.")

(defun %not-implemented (name)
  (error "ui-backend-tui: ~A is not implemented" name))

(defclass ui-tui-backend (ui:ui-backend)
  ()
  (:documentation "A ui-protocol backend that draws the mounted tree in terminal
cells through tui-protocol and turns key, paste, mouse and resize messages into
node events. Make one with MAKE-UI-TUI-BACKEND. Making one opens nothing."))

(defun make-ui-tui-backend (&key terminal (cols 80) (rows 24) (mouse t) (alt-screen t)
                              (clock :real) (rules (ui-tui-rules)))
  "A UI-TUI-BACKEND.
TERMINAL: the TUI-PROTOCOL:TUI-BACKEND that BACKEND-RUN-LOOP runs on (the real
tty of tui-backend-tty, the emulator backend of tui-backend-terminal), or NIL:
then TUI-PROTOCOL:*TUI-BACKEND* at that moment. It is not used by a hosted run
(UI-TUI-PROGRAM) or by a driver with no loop.
COLS, ROWS: the screen size until a canvas or a resize message says otherwise;
positive integers, else TYPE-ERROR.
MOUSE, ALT-SCREEN: passed to the terminal's BACKEND-START by BACKEND-RUN-LOOP.
CLOCK: :REAL (BACKEND-CLOCK is real time in seconds; timers fire through the
loop) or :VIRTUAL (the clock starts at 0 and only BACKEND-WAIT moves it, as on
the headless backend); anything else: TYPE-ERROR.
RULES: the rule forms of this backend (default: (UI-TUI-RULES)). They are
compiled here, once (LOGIC-PROTOCOL:MAKE-PROGRAM): a form logic-protocol
rejects signals its LOGIC-SYNTAX-ERROR from this call, with its DROP-RULE
restart, which makes the backend without that rule."
  (declare (ignore terminal cols rows mouse alt-screen clock rules))
  (%not-implemented 'make-ui-tui-backend))

(defgeneric ui-tui-backend-terminal (backend)
  (:documentation "The :TERMINAL of BACKEND, or NIL."))

(defgeneric ui-tui-backend-cols (backend)
  (:documentation "The width of BACKEND's screen in cells, as of the last canvas
drawn or resize message taken (before any: :COLS)."))

(defgeneric ui-tui-backend-rows (backend)
  (:documentation "The height of BACKEND's screen in cells."))

(defgeneric ui-tui-backend-rules (backend)
  (:documentation "The rule forms BACKEND was made with."))

(defgeneric ui-tui-backend-clipboard (backend)
  (:documentation "The clipboard of BACKEND: a string or NIL. In memory, one per
backend; BACKEND-CLIPBOARD-WRITE stores it and BACKEND-CLIPBOARD-READ returns
it. SETF-able."))

(defgeneric (setf ui-tui-backend-clipboard) (text backend))

;;; ---- A run hosted in a tui-protocol loop ----

(defclass ui-tui-program ()
  ()
  (:documentation "A tui-protocol program that hosts one ui run: TUI-INIT makes
and starts the run on the loop's thread (which becomes its UI thread),
TUI-UPDATE feeds each key, paste, mouse, focus and resize message to
UI-TUI-INPUT and then steps the run, and returns :QUIT once the run has ended;
TUI-VIEW is UI-TUI-DRAW. Make one with MAKE-UI-TUI-PROGRAM and give it to
TUI-PROTOCOL:RUN-TUI or TUI-BACKEND-TERMINAL:MAKE-HEADLESS-TUI. Its tui model
is the program itself."))

(defun make-ui-tui-program (program &rest options &key backend &allow-other-keys)
  "A UI-TUI-PROGRAM that hosts PROGRAM (a ui-protocol program).
BACKEND: a UI-TUI-BACKEND that no run uses (default: a fresh
(MAKE-UI-TUI-BACKEND)). The other OPTIONS are STACK-UI:MAKE-UI-RUN's (:name,
:agent-access, :commit-history, :away-timeout, :offline-rules, :event-rules)."
  (declare (ignore program options backend))
  (%not-implemented 'make-ui-tui-program))

(defgeneric ui-tui-program-run (program)
  (:documentation "The ui run PROGRAM hosts: NIL until TUI-INIT has made it.
Any thread."))

(defgeneric ui-tui-program-backend (program)
  (:documentation "The UI-TUI-BACKEND of PROGRAM. Any thread."))

;;; ---- Driving a run with no loop ----

(defun ui-tui-input (run message)
  "Take MESSAGE, a tui-protocol key, paste, mouse, focus or resize message, as
the terminal's user input for RUN: judge it with the backend's rules, perform
the winning intent on the native state and dispatch the node events it gives
(STACK-UI:UI-DISPATCH). It does not run the batch: the caller steps the run.
-> a list, in dispatch order, of (KEY-PATH EVENT . PAYLOAD) for each event the
run took (UI-DISPATCH returned true); KEY-PATH NIL is the app. A key release
and a message no rule answers give NIL."
  (declare (ignore run message))
  (%not-implemented 'ui-tui-input))

(defun ui-tui-draw (run canvas)
  "Draw RUN's screen on CANVAS (a TUI-PROTOCOL:CANVAS) -> CANVAS. The canvas
size becomes the backend's screen size (no event). Layout is a function of the
native tree, the native state and that size."
  (declare (ignore run canvas))
  (%not-implemented 'ui-tui-draw))

;;; ---- Reading the terminal back ----

(defun ui-tui-screen (run)
  "RUN's screen as text: one string per row, trailing blanks trimmed (as
TUI-PROTOCOL:CANVAS-LINES), drawn on a fresh canvas of the backend's size."
  (declare (ignore run))
  (%not-implemented 'ui-tui-screen))

(defun ui-tui-rect (run key-path)
  "The rectangle (X Y WIDTH HEIGHT), in cells from the screen's top left, of
the node mounted at KEY-PATH as laid out now; it is not clipped to the screen.
NIL when the node has none: nothing is mounted there, it or an ancestor is
invisible, it is under a closed details or in a closed menu, or it belongs to
a window that is not on screen."
  (declare (ignore run key-path))
  (%not-implemented 'ui-tui-rect))

(defun ui-tui-snapshot (run)
  "The backend's own native tree, read back in the shape of the headless
UI-SNAPSHOT: a list of roots (CLASS KEY PROPS CHILDREN), PROPS an alist in the
node's prop order holding what the native state holds now (a text field's
text, a checkbox's mark, the open state, the active tab), CHILDREN in order."
  (declare (ignore run))
  (%not-implemented 'ui-tui-snapshot))

(defun ui-tui-focus (run)
  "The key path of the node that has the keyboard focus, or NIL."
  (declare (ignore run))
  (%not-implemented 'ui-tui-focus))

(defun ui-tui-focus-order (run)
  "The key paths of the nodes that take the focus now, in Tab order."
  (declare (ignore run))
  (%not-implemented 'ui-tui-focus-order))

(defun ui-tui-surface (run)
  "The key path of the surface on top: the current window, or the dialog,
file chooser, alert or open menu that takes the keys. NIL with no window."
  (declare (ignore run))
  (%not-implemented 'ui-tui-surface))

(defun ui-tui-window (run)
  "The key path of the window on screen, or NIL when the run has none."
  (declare (ignore run))
  (%not-implemented 'ui-tui-window))

;;; ---- Keys and layout as data ----

(defun ui-tui-chord (message)
  "The chord of MESSAGE (a TUI-PROTOCOL:KEY-MESSAGE) as CANVAS-PROTOCOL:KEY-CHORD
writes chords: the modifiers Ctrl, Alt, Shift, Meta in that order, then the
key, joined with +. The key: a letter key is its lower-case letter, :DIGIT-n
is n, a key canvas-protocol names is that name (:ENTER \"Enter\", :ARROW-UP
\"ArrowUp\", :PAGE-DOWN \"PageDown\", :SPACE \"Space\", :F1 to :F12), any other key
that carries one character of text is that character (\"+\" is \"Plus\").
terminal-protocol's :SUPER is Meta. NIL for a key with no such name. Pure."
  (declare (ignore message))
  (%not-implemented 'ui-tui-chord))

(defun ui-tui-row-problem (width gap naturals minimums)
  "The optimize-protocol problem that shares WIDTH cells among the children of
a horizontal container, as a plist (:variables V :constraints C) for
OPTIMIZE-PROTOCOL:MAKE-PROBLEM. NATURALS and MINIMUMS are the children's
natural and minimum widths, in order; GAP is the cells between neighbours.
Variables, in this order: the left edge and the width of child 0, of child 1,
and so on (2n symbols of this package). Constraints: required: the first left
edge is 0; each next left edge is the previous left edge plus its width plus
GAP; the last right edge is at most WIDTH; each width is at least its minimum.
At level :STRONG with weight (- n i): the width of child i is its natural
width, so later children give way first. Pure."
  (declare (ignore width gap naturals minimums))
  (%not-implemented 'ui-tui-row-problem))
