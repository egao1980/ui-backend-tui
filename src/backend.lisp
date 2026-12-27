(in-package #:ui-backend-tui)

;;; The terminal backend (brief: "Terminal backend rules (U6)").
;;;
;;; This file: the two classes, the constructor, the readers and the exported
;;; functions that take a run. The rest of the system, in load order:
;;;   mirror   the native tree the reconciler's ops build; UI-TUI-SNAPSHOT
;;;   judge    the mirror as facts, the rules' answers (SCENE), the focus
;;;   layout   one pass per kind: rectangles and draw operations (FRAME)
;;;   intents  messages -> intents -> native state and events; the agent ops
;;;   clock    the two clocks, timers, the clipboard
;;;   program  the tui-protocol host program, BACKEND-RUN-LOOP, threads
;;;
;;; One started run per UI-TUI-BACKEND. Every function that takes a RUN is a
;;; UI-thread operation: elsewhere it signals STACK-UI:UI-WRONG-THREAD with
;;; the function's name as the operation.

(defconstant +cell-width+ 8
  "Logical pixels in the width of one cell: a :RESIZE report gives the screen
as (* cols +cell-width+) by (* rows +cell-height+).")

(defconstant +cell-height+ 16
  "Logical pixels in the height of one cell.")

(defclass ui-tui-backend (ui:ui-backend)
  ((terminal :initarg :terminal :initform nil :reader b-terminal)
   (cols :initarg :cols :initform 80 :accessor b-cols)
   (rows :initarg :rows :initform 24 :accessor b-rows)
   (mouse :initarg :mouse :initform t :reader b-mouse)
   (alt-screen :initarg :alt-screen :initform t :reader b-alt-screen)
   (clock :initarg :clock :initform :real :reader b-clock)
   (rules :initarg :rules :initform '() :reader b-rules)
   ;; the rules, compiled once (LOGIC-PROTOCOL:MAKE-PROGRAM); never written to
   (program :initarg :program :reader b-program)
   (clipboard :initform nil :accessor b-clipboard)
   (run :initform nil :accessor b-run)
   ;; the native mirror: handle -> NATIVE; 0 is the app (src/mirror.lisp)
   (natives :initform (make-hash-table) :reader b-natives)
   ;; the focus: the handle that has it; what each surface had when another
   ;; went on top; the surface that was on top at the last judgement; REVEAL:
   ;; a focus action moved it, so the next layout scrolls it into view
   (focus :initform nil :accessor b-focus)
   (focus-memory :initform '() :accessor b-focus-memory)
   (last-top :initform nil :accessor b-last-top)
   (reveal :initform nil :accessor b-reveal)
   ;; the window on screen, and the scroll offset of each window (an alist)
   (window :initform nil :accessor b-window)
   (scrolls :initform '() :accessor b-scrolls)
   (fresh :initform '() :accessor b-fresh)
   ;; the popovers that are up: (handle . the focus before it went up)
   (popovers :initform '() :accessor b-popovers)
   ;; the chords of BACKEND-SUBSCRIBE's shortcut subscriptions
   (shortcuts :initform '() :accessor b-shortcuts)
   ;; the virtual clock, and the timers of either clock: (due seq token thunk)
   (now :initform 0 :accessor b-now)
   (timers :initform '() :accessor b-timers)
   (seq :initform 0 :accessor b-seq)
   ;; the tui-protocol run of the loop that drives this backend, or NIL; the
   ;; due time of the tick that is armed in it, or NIL
   (tui :initform nil :accessor b-tui)
   (armed :initform nil :accessor b-armed)
   ;; the alert on top in the frame that the loop drew last (src/judge.lisp)
   (question :initform nil :accessor b-question)
   ;; caches, cleared together by INVALIDATE: the judgement of the rules on
   ;; the mirror (src/judge.lisp) and the laid-out screen (src/layout.lisp)
   (scene :initform nil :accessor b-scene)
   (frame :initform nil :accessor b-frame)
   (facts :initform '() :accessor b-facts))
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
  (progn
    (check-type terminal (or null tui:tui-backend))
    (check-type cols (integer 1))
    (check-type rows (integer 1))
    (check-type clock (member :real :virtual))
    ;; no handler here: a rule logic-protocol rejects signals its
    ;; LOGIC-SYNTAX-ERROR from this call, and its DROP-RULE restart goes on
    (make-instance 'ui-tui-backend
                   :terminal terminal :cols cols :rows rows :mouse mouse
                   :alt-screen alt-screen :clock clock :rules rules
                   :program (logic:make-program
                             ;; not the image's default engine
                             :backend (logic-backend-datalog:make-datalog-backend)
                             :rules rules))))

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

(defmethod ui-tui-backend-terminal ((backend ui-tui-backend))
  (b-terminal backend))

(defmethod ui-tui-backend-cols ((backend ui-tui-backend))
  (b-cols backend))

(defmethod ui-tui-backend-rows ((backend ui-tui-backend))
  (b-rows backend))

(defmethod ui-tui-backend-rules ((backend ui-tui-backend))
  (b-rules backend))

(defmethod ui-tui-backend-clipboard ((backend ui-tui-backend))
  (b-clipboard backend))

(defmethod (setf ui-tui-backend-clipboard) (text (backend ui-tui-backend))
  (check-type text (or null string))
  (setf (b-clipboard backend) text))

(defun run-backend (run operation)
  "The UI-TUI-BACKEND of RUN, for OPERATION (a function's name) on RUN's UI
thread; anywhere else UI-WRONG-THREAD with OPERATION."
  (ui:check-ui-thread run operation)
  (let ((backend (ui:ui-run-backend run)))
    (check-type backend ui-tui-backend)
    backend))

;;; ---- A run hosted in a tui-protocol loop ----

(defclass ui-tui-program ()
  ((program :initarg :program :reader host-program)
   (options :initarg :options :initform '() :reader host-options)
   (backend :initarg :backend :reader host-backend)
   (run :initarg :run :initform nil :accessor host-run)
   ;; true when TUI-INIT made the run: then this program ends it, whatever happens
   (own :initform nil :accessor host-own-p)
   ;; true once TUI-VIEW has drawn: the size the loop starts with is not an event
   (drawn :initform nil :accessor host-drawn))
  (:documentation "A tui-protocol program that hosts one ui run: TUI-INIT makes
and starts the run on the loop's thread (which becomes its UI thread),
TUI-UPDATE feeds each key, paste, mouse, focus and resize message to
UI-TUI-INPUT and then steps the run, and returns :QUIT once the run has ended;
TUI-VIEW is UI-TUI-DRAW; TUI-END ends the run when the loop ended first. Make one
with MAKE-UI-TUI-PROGRAM and give it to TUI-PROTOCOL:RUN-TUI or
TUI-BACKEND-TERMINAL:MAKE-HEADLESS-TUI. Its tui model is the program itself."))

(defun make-ui-tui-program (program &rest options &key backend &allow-other-keys)
  "A UI-TUI-PROGRAM that hosts PROGRAM (a ui-protocol program).
BACKEND: a UI-TUI-BACKEND that no run uses (default: a fresh
(MAKE-UI-TUI-BACKEND)). The other OPTIONS are STACK-UI:MAKE-UI-RUN's (:name,
:agent-access, :commit-history, :away-timeout, :offline-rules, :event-rules)."
  (progn
    (check-type backend (or null ui-tui-backend))
    (make-instance 'ui-tui-program
                   :program program
                   :backend (or backend (make-ui-tui-backend))
                   :options (loop for (key value) on options by #'cddr
                                  unless (eq key :backend)
                                    append (list key value)))))

(defgeneric ui-tui-program-run (program)
  (:documentation "The ui run PROGRAM hosts: NIL until TUI-INIT has made it.
Any thread."))

(defgeneric ui-tui-program-backend (program)
  (:documentation "The UI-TUI-BACKEND of PROGRAM. Any thread."))

(defmethod ui-tui-program-run ((program ui-tui-program))
  (host-run program))

(defmethod ui-tui-program-backend ((program ui-tui-program))
  (host-backend program))

;;; ---- Driving a run with no loop ----

(defun ui-tui-input (run message)
  "Take MESSAGE, a tui-protocol key, paste, mouse, focus or resize message, as
the terminal's user input for RUN: judge it with the backend's rules, perform
the winning intent on the native state and dispatch the node events it gives
(STACK-UI:UI-DISPATCH). It does not run the batch: the caller steps the run.
-> a list, in dispatch order, of (KEY-PATH EVENT . PAYLOAD) for each event the
run took (UI-DISPATCH returned true); KEY-PATH NIL is the app. A key release
and a message no rule answers give NIL."
  (take-message (run-backend run 'ui-tui-input) run message))

(defun ui-tui-draw (run canvas)
  "Draw RUN's screen on CANVAS (a TUI-PROTOCOL:CANVAS) -> CANVAS. The canvas
size becomes the backend's screen size (no event). Layout is a function of the
native tree, the native state and that size."
  (progn
    (check-type canvas tui:canvas)
    (draw-screen (run-backend run 'ui-tui-draw) canvas)))

;;; ---- Reading the terminal back ----

(defun ui-tui-screen (run)
  "RUN's screen as text: one string per row, trailing blanks trimmed (as
TUI-PROTOCOL:CANVAS-LINES), drawn on a fresh canvas of the backend's size."
  (screen-lines (run-backend run 'ui-tui-screen)))

(defun ui-tui-rect (run key-path)
  "The rectangle (X Y WIDTH HEIGHT), in cells from the screen's top left, of
the node mounted at KEY-PATH as laid out now; it is not clipped to the screen.
NIL when the node has none: nothing is mounted there, it or an ancestor is
invisible, it is under a closed details or in a closed menu, or it belongs to
a window that is not on screen."
  (let* ((backend (run-backend run 'ui-tui-rect))
         (handle (and key-path (ui:ui-handle run key-path)))
         (native (and handle (native backend handle))))
    (and native (screen-rect backend native))))

(defun ui-tui-snapshot (run)
  "The backend's own native tree, read back in the shape of the headless
UI-SNAPSHOT: a list of roots (CLASS KEY PROPS CHILDREN), PROPS an alist in the
node's prop order holding what the native state holds now (a text field's
text, a checkbox's mark, the open state, the active tab), CHILDREN in order."
  (snapshot (run-backend run 'ui-tui-snapshot) run))

(defun ui-tui-focus (run)
  "The key path of the node that has the keyboard focus, or NIL."
  (let ((backend (run-backend run 'ui-tui-focus)))
    (scene backend)
    (and (b-focus backend) (key-path backend run (b-focus backend)))))

(defun ui-tui-focus-order (run)
  "The key paths of the nodes that take the focus now, in Tab order."
  (let ((backend (run-backend run 'ui-tui-focus-order)))
    (mapcar (lambda (handle) (key-path backend run handle))
            (focus-order backend))))

(defun ui-tui-surface (run)
  "The key path of the surface on top: the current window, or the dialog,
file chooser, alert or open menu that takes the keys. NIL with no window."
  (let* ((backend (run-backend run 'ui-tui-surface))
         (top (top-surface backend)))
    (and top (key-path backend run top))))

(defun ui-tui-window (run)
  "The key path of the window on screen, or NIL when the run has none."
  (let* ((backend (run-backend run 'ui-tui-window))
         (window (shown-window backend)))
    (and window (key-path backend run window))))

;;; ---- Keys and layout as data ----

(defun us-character (key shifted)
  "The character KEY types on a US keyboard, as a string, or NIL."
  (loop for code from 33 below 127
        for char = (code-char code)
        when (equal (multiple-value-list (tui:char-key char)) (list key shifted))
          return (string char)))

(defun key-name (message)
  "The key of MESSAGE as CANVAS-PROTOCOL:KEY-EVENT-CHORD takes keys, or NIL."
  (let* ((key (tui:key-message-key message))
         (name (remove #\- (symbol-name key)))
         (text (tui:key-message-text message)))
    (cond ((find name canvas:+canvas-key-names+ :test #'string-equal))
          ((and (= (length name) 1) (alpha-char-p (char name 0)))
           (string-downcase name))
          ((and (stringp text) (plusp (length text))) text)
          ;; a terminal sends no text with Ctrl
          ((us-character key (and (member :shift (tui:key-message-modifiers message)) t)))
          ;; above ASCII it may name the character (Ctrl+é)
          ((tui:key-message-char message) (string (tui:key-message-char message))))))

(defun ui-tui-chord (message)
  "The chord of MESSAGE (a TUI-PROTOCOL:KEY-MESSAGE) as CANVAS-PROTOCOL:KEY-CHORD
writes chords: the modifiers Ctrl, Alt, Shift, Meta in that order, then the
key, joined with +. The key: a letter key is its lower-case letter, a key
canvas-protocol names is that name (:ENTER \"Enter\", :ARROW-UP \"ArrowUp\",
:PAGE-DOWN \"PageDown\", :SPACE \"Space\", :F1 to :F12), any other key is the one
character of its text in lower case, above ASCII too (\"+\" is \"Plus\"), and with
no text the character it has on a US keyboard. Shift is left out where the
character already says it (\"?\") or has no two cases. terminal-protocol's :SUPER
is Meta. NIL for a key with no such name. Pure."
  (check-type message tui:key-message)
  (let ((name (key-name message)))
    (flet ((held-p (&rest modifiers)
             (and (intersection modifiers (tui:key-message-modifiers message)) t)))
      (and name
           (let ((chord (canvas:key-event-chord name :ctrl (held-p :ctrl) :alt (held-p :alt)
                                                     :shift (held-p :shift)
                                                     :meta (held-p :super :meta))))
             ;; a chord that KEY-CHORD refuses is one no program can ask for
             (and chord (canvas:key-chord-p chord)))))))

(defun asked-chord (chord)
  "The chord that a program asks for with the string CHORD, as UI-TUI-CHORD writes
the press of it: Mod is Ctrl in a terminal. NIL when it is none."
  (let ((chord (canvas:key-chord-p chord)))
    (and chord (canvas:resolve-key-chord chord :other))))

(defun ui-tui-row-problem (width gap naturals minimums &key yields)
  "The optimize-protocol problem that shares WIDTH cells among the children of
a horizontal container, as a plist (:variables V :constraints C) for
OPTIMIZE-PROTOCOL:MAKE-PROBLEM. NATURALS and MINIMUMS are the children's
natural and minimum widths, in order; GAP is the cells between neighbours.
YIELDS: per child, true when it can take fewer cells and lose nothing (a text
wraps, a container lays out again); missing entries are false.
Variables, in this order: the left edge and the width of child 0, of child 1,
and so on (2n symbols of this package). Constraints: required: the first left
edge is 0; each next left edge is the previous left edge plus its width plus
GAP; the last right edge is at most WIDTH; each width is at least its minimum.
The width of child i is its natural width at level :STRONG with weight (- n i),
or at level :MEDIUM with that weight when it yields: so the children that yield
give way first, and among equals the later one. Pure."
  (let* ((n (length naturals))
         (package (find-package '#:ui-backend-tui))
         (lefts (loop for i below n
                      collect (intern (format nil "LEFT-~D" i) package)))
         (widths (loop for i below n
                       collect (intern (format nil "WIDTH-~D" i) package))))
    (list :variables (loop for left in lefts
                           for w in widths
                           append (list left w))
          :constraints
          (and lefts
               (append
                (list `(= ,(first lefts) 0))
                (loop for (left next) on lefts
                      for w in widths
                      when next
                        collect `(= ,next (+ ,left ,w ,gap)))
                (list `(<= (+ ,(car (last lefts)) ,(car (last widths))) ,width))
                (loop for w in widths
                      for minimum in minimums
                      collect `(>= ,w ,minimum))
                (loop for w in widths
                      for natural in naturals
                      for i from 0
                      collect `(:constraint ,(intern (format nil "NATURAL-~D" i) package)
                                            (= ,w ,natural)
                                :strength (,(if (nth i yields) :medium :strong)
                                           ,(- n i)))))))))
