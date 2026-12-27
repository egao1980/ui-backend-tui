(defpackage #:ui-backend-tui/wire
  (:use #:cl)
  (:import-from #:ui-backend-tui
                ;; the terminal's own mirror and what it asks of its run
                #:b-run #:b-tui #:b-focus #:b-natives #:b-terminal #:b-alt-screen #:b-mouse
                #:b-cols #:b-rows #:native #:native-handle #:native-class #:native-props
                #:native-children #:child-natives #:parent-native #:map-tree #:key-path
                #:prop #:class-kind #:mount #:ask-anew #:set-focus #:invalidate #:take-message #:draw-screen
                #:note-drawn
                #:make-wake-message #:wake-message
                #:shown-by #:node-key #:node-secrecy #:prop-as-told #:restored-state
                #:tell-event #:tell-fact)
  (:local-nicknames (#:bt #:bordeaux-threads)
                    (#:canvas #:canvas-protocol)
                    (#:tui #:tui-protocol)
                    (#:ui #:ui-protocol)
                    (#:uit #:ui-backend-tui)
                    (#:wire #:ui-wire))
  (:documentation "Another terminal on one run: a WIRE-VIEW drawn by a UI-TUI-BACKEND.")
  (:export #:ui-tui-view
           #:make-ui-tui-view
           #:ui-tui-view-backend
           #:ui-tui-view-wire-view
           #:ui-tui-view-channel
           #:run-ui-tui-view))

(in-package #:ui-backend-tui/wire)

;;; The frames of a wire view are the operations a run gives a backend, so the
;;; terminal's own mirror takes them as they come: the focus, the caret, scroll
;;; offsets and open menus are this terminal's. What the user does goes out as
;;; an event of the view. The channel, its pairing and who may do what are
;;; ui-wire's and the run's: nothing here listens or decides.

;;; ---- the channel, with a thread that wakes the loop ----

(defclass relay (wire:wire-channel)
  ((inner :initarg :inner :reader inner)
   (texts :initform '() :accessor texts)
   (lock :initform (bt:make-lock "ui-tui-view") :reader lock)
   (stop :initform nil :accessor stop-p))
  (:documentation "INNER, read by a thread of its own: CHANNEL-RECEIVE never waits."))

(defmethod wire:channel-send ((channel relay) text)
  (wire:channel-send (inner channel) text))

(defmethod wire:channel-close ((channel relay))
  (wire:channel-close (inner channel)))

(defmethod wire:channel-open-p ((channel relay))
  (wire:channel-open-p (inner channel)))

(defmethod wire:channel-receive ((channel relay) &key timeout)
  (declare (ignore timeout))
  (bt:with-lock-held ((lock channel))
    ;; the end stays the end
    (if (eq (first (texts channel)) :eof)
        :eof
        (pop (texts channel)))))

(defun read-inner (relay wake)
  "The reader thread: each message goes to RELAY and WAKE is called, to the end."
  (loop until (stop-p relay)
        for text = (wire:channel-receive (inner relay) :timeout 0.2)
        when text
          do (bt:with-lock-held ((lock relay))
               (setf (texts relay) (append (texts relay) (list text))))
             (funcall wake)
        until (eq text :eof)))

;;; ---- the run at the other end ----

(defclass wired-run ()
  ((view :initarg :view :reader view)
   (backend :initarg :backend :reader shown-by)
   ;; handle -> key: frames do not say keys, the view's tree does
   (keys :initform (make-hash-table) :reader keys)
   ;; ((event-id handle . prop) ...): the reports that have no result yet
   (reports :initform '() :accessor reports))
  (:documentation "What the backend has for its run: the run behind a WIRE-VIEW."))

(defmethod node-key ((run wired-run) handle)
  (values (gethash handle (keys run))))

(defmethod node-secrecy ((run wired-run) handle)
  (flet ((marked-p (native)
           (getf (cdr (assoc :a11y (native-props native))) :secret)))
    (let* ((backend (shown-by run))
           (native (native backend handle)))
      (cond ((null native) :inside)
            ((marked-p native) :own)
            ((loop for above = (parent-native backend native) then (parent-native backend above)
                   while above
                     thereis (marked-p above))
             :inside)))))

(defun reported-props (native)
  "The props of NATIVE that the user changes, as ((event prop) ...)."
  (loop for (event prop) in (ui:ui-reported-props (native-class native))
        collect (list event prop)))

(defmethod prop-as-told ((run wired-run) native name value)
  ;; the run told no secret; what the user entered here is one
  (if (find name (reported-props native) :key #'second)
      :redacted
      value))

(defmethod restored-state ((run wired-run) native path)
  (let ((state (cdr (assoc path (wire:wire-view-restoration (view run)) :test #'equal)))
        (props (mapcar #'second (reported-props native))))
    (loop for (name value) on state by #'cddr
          when (member name props)
            append (list name value))))

(defmethod tell-fact ((run wired-run) name value)
  (unless (eq (wire:wire-view-link (view run)) :detached)
    (wire:wire-view-set-fact (view run) name value)))

(defun heard-p (native event)
  "False for what a window says on its own when the program does not listen."
  (or (not (member event '(:resize :focus :close)))
      (prop native (ecase event
                     (:resize :on-resize)
                     (:focus :on-focus)
                     (:close :on-close)))))

(defmethod tell-event ((run wired-run) native event payload)
  (when (and (heard-p native event)
             (not (eq (wire:wire-view-link (view run)) :detached)))
    (let* ((handle (native-handle native))
           (path (key-path (shown-by run) run handle))
           (answer (apply #'wire:wire-view-fire (view run) path event payload))
           (prop (second (assoc event (reported-props native)))))
      (when (member (getf answer :status) '(:sent :queued))
        (when prop
          (push (list* (getf answer :id) handle prop) (reports run)))
        t))))

;;; ---- what comes in ----

(defun shown-class (class props)
  "The class a node is shown as. One this image has no terminal form for: its
children in a stack, or its name."
  (cond ((and (symbolp class) (class-kind class)) (values class props))
        ((assoc :direction props) (values 'ui:stack props))
        (t (values 'ui:text
                   (list (cons :string (format nil "[~(~a~)]" class))
                         (cons :enabled t) (cons :visible t))))))

(defun known-props (props)
  "PROPS, with nothing in the place of what the run does not tell."
  (loop for (name . value) in props
        collect (cons name (if (eq value :redacted) nil value))))

(defun take-op (backend op)
  (ecase (first op)
    (:create (destructuring-bind (handle class props) (rest op)
               (multiple-value-bind (class props) (shown-class class (known-props props))
                 (mount backend handle class props))))
    (:set (destructuring-bind (handle prop value) (rest op)
            ;; a secret the run does not tell: what is shown here stays
            (if (eq value :redacted)
                (let ((native (native backend handle)))
                  (when native (ask-anew native prop)))
                (ui:backend-set backend handle prop value nil))))
    (:insert (apply #'ui:backend-insert backend (rest op)))
    (:remove (apply #'ui:backend-remove backend (rest op)))
    (:destroy (apply #'ui:backend-destroy backend (rest op)))))

(defun clear (backend)
  (dolist (handle (copy-list (native-children (native backend 0))))
    (ui:backend-remove backend 0 handle)
    (ui:backend-destroy backend handle)))

(defun note-keys (run)
  "The view's tree and the mirror are made by the same operations: node for node."
  (let ((backend (shown-by run))
        (keys (clrhash (keys run))))
    (labels ((note (natives nodes)
               (loop for native in natives
                     for (nil key nil children) in nodes
                     do (setf (gethash (native-handle native) keys) key)
                        (note (child-natives backend native) children))))
      (note (child-natives backend (native backend 0))
            (wire:wire-view-tree (view run))))))

(defun focus-path (run path)
  "The focus goes back to the node at PATH, after a new tree."
  (let ((backend (shown-by run)))
    (map-tree (lambda (native)
                (when (equal path (key-path backend run (native-handle native)))
                  (set-focus backend (native-handle native))))
              backend)))

(defun take-frames (run)
  (let* ((backend (shown-by run))
         (frames (wire:wire-view-frames (view run) :clear t))
         (focus (and (find :tree frames :key #'first) (b-focus backend)
                     (key-path backend run (b-focus backend)))))
    (when frames
      (loop for (kind ops) in frames
            do (when (eq kind :tree) (clear backend))
               (dolist (op ops) (take-op backend op)))
      (note-keys run)
      (when focus (focus-path run focus))
      (ui:backend-commit backend))))

(defun take-results (run)
  "A report the run refused: the node shows what the run has."
  (let ((backend (shown-by run)))
    (dolist (result (wire:wire-view-results (view run) :clear t))
      (let ((report (assoc (getf result :id) (reports run))))
        (when report
          (setf (reports run) (remove report (reports run)))
          (destructuring-bind (handle . prop) (rest report)
            (let ((current (getf result :current :redacted)))
              (when (and (eq (getf result :status) :refused)
                         (not (eq current :redacted))
                         ;; a later report has a result of its own
                         (not (find (cons handle prop) (reports run) :key #'rest :test #'equal)))
                (ui:backend-set backend handle prop current nil)))))))
    (invalidate backend)))

;;; ---- the program ----

(defclass ui-tui-view ()
  ((run :initarg :run :reader wired)
   (relay :initform nil :accessor relay)
   (leave :initarg :leave :reader leave)
   (reader :initform nil :accessor reader))
  (:documentation "A tui-protocol program that shows a WIRE-VIEW: what it draws is
the view's tree, what the user does are the view's events. It ends when the view
is no longer linked. Make one with MAKE-UI-TUI-VIEW; its tui model is itself."))

(defun make-ui-tui-view (view channel &key backend (leave "Ctrl+q"))
  "A UI-TUI-VIEW that connects VIEW, a UI-WIRE:WIRE-VIEW made with :REPORTS T, over
CHANNEL, and shows it. VIEW has not been connected yet: another signals
UI-PROTOCOL:UI-ERROR (for a view that comes back, see (SETF UI-TUI-VIEW-CHANNEL)).
BACKEND: a UI-TUI-BACKEND that no run uses (default: a fresh one).
LEAVE: the chord (as UI-TUI-CHORD) that closes the view and ends the program; the
run goes on. NIL: none."
  (check-type view wire:wire-view)
  (check-type backend (or null uit:ui-tui-backend))
  (check-type leave (or null string))
  (when (wire:wire-view-commit view)
    (error 'ui:ui-error :message "the view has a tree already, that this terminal cannot show"))
  (let ((program (make-instance
                  'ui-tui-view
                  :run (make-instance 'wired-run
                                      :view view
                                      :backend (or backend (uit:make-ui-tui-backend)))
                  :leave (and leave (canvas:key-chord leave)))))
    (setf (ui-tui-view-channel program) channel)
    program))

(defun ui-tui-view-channel (program)
  "The channel of PROGRAM.
SETF, while no loop runs PROGRAM and its view is :AWAY: the next loop goes on over
another channel, with the focus, the caret and the scroll offsets as they were."
  (inner (relay program)))

(defun (setf ui-tui-view-channel) (channel program)
  (check-type channel wire:wire-channel)
  (setf (relay program) (make-instance 'relay :inner channel))
  channel)

(defun ui-tui-view-backend (program)
  "The UI-TUI-BACKEND of PROGRAM. Any thread."
  (shown-by (wired program)))

(defun ui-tui-view-wire-view (program)
  "The WIRE-VIEW of PROGRAM. Any thread; the loop's thread writes it."
  (view (wired program)))

(defun next-command (program)
  (if (member (wire:wire-view-link (ui-tui-view-wire-view program)) '(:connecting :connected))
      nil
      :quit))

(defmethod tui:tui-init ((program ui-tui-view))
  (let ((backend (ui-tui-view-backend program))
        (relay (relay program))
        (tui tui:*tui*))
    (setf (b-run backend) (wired program)
          (b-tui backend) tui)
    (wire:wire-view-connect (ui-tui-view-wire-view program) relay)
    (setf (reader program)
          (bt:make-thread (lambda ()
                            (read-inner relay (lambda () (tui:tui-send (make-wake-message) tui))))
                          :name "ui-tui-view"))
    (values program (next-command program))))

(defgeneric take (message program)
  (:documentation "What the view does with MESSAGE of the loop.")
  (:method (message program)
    (let ((run (wired program)))
      (take-message (shown-by run) run message)))
  (:method ((message wake-message) program)
    (let ((run (wired program)))
      (wire:wire-view-pump (view run))
      (take-frames run)
      (take-results run)))
  (:method ((message tui:key-message) program)
    (if (and (leave program) (equal (uit:ui-tui-chord message) (leave program)))
        (wire:wire-view-close (ui-tui-view-wire-view program))
        (call-next-method))))

(defmethod tui:tui-update ((program ui-tui-view) model message)
  (take message program)
  (values model (next-command program)))

(defmethod tui:tui-view ((program ui-tui-view) model canvas)
  (declare (ignore model))
  (draw-screen (ui-tui-view-backend program) canvas)
  (note-drawn (ui-tui-view-backend program)))

(defmethod tui:tui-end ((program ui-tui-view) model reason)
  (declare (ignore model reason))
  (let ((view (ui-tui-view-wire-view program)))
    (setf (b-tui (ui-tui-view-backend program)) nil)
    ;; the terminal is gone and the run is not: say so
    (when (member (wire:wire-view-link view) '(:connecting :connected))
      (wire:wire-view-close view))
    (setf (stop-p (relay program)) t)
    (when (reader program)
      (bt:join-thread (reader program)))))

(defun run-ui-tui-view (program)
  "Show the view of PROGRAM, a UI-TUI-VIEW, on this terminal until the link ends ->
:DETACHED, when the run ended, gave the view up or the user left; or :AWAY, when
only the channel is gone: give PROGRAM another channel and call again. The terminal
and its options are those of PROGRAM's backend. A hello the run refuses signals
UI-WIRE:WIRE-REFUSED, after the terminal is given back."
  (let ((backend (ui-tui-view-backend program)))
    (tui:run-tui program
                 :backend (or (b-terminal backend) tui:*tui-backend*)
                 :alt-screen (b-alt-screen backend)
                 :mouse (b-mouse backend))
    (wire:wire-view-link (ui-tui-view-wire-view program))))
