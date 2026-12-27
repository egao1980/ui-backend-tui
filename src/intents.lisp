(in-package #:ui-backend-tui)

;;; Messages -> intents -> native state and events.
;;;
;;; TAKE-MESSAGE is the one way a tui message becomes user input: UI-TUI-INPUT
;;; and the hosted program's TUI-UPDATE both call it. A key, a paste and a
;;; mouse press become facts; the rules answer with an action and a target
;;; (JUDGE); PERFORM does that action: it changes the native state first and
;;; then dispatches the node event. Which key does what is in the rules, not
;;; here: PERFORM dispatches on the action the rules name, and an action it
;;; does not know does nothing.

(defvar *events* '()
  "The events the run took while a message is performed, the last first.")

(defvar *message* nil
  "The tui message being performed.")

(defvar *hit* nil
  "The HIT under the mouse press being performed, or NIL.")

(defun dispatch (run native event &rest payload)
  "Dispatch EVENT of NATIVE to RUN; when the run takes it, note it for
UI-TUI-INPUT's result -> true when the run took it."
  (let ((path (key-path (shown-by run) run (native-handle native))))
    ;; both events of an alert are its answer
    (ask-anew native)
    (when (tell-event run native event payload)
      (push (list* path event payload) *events*)
      t)))

(defgeneric perform (action backend run native)
  (:documentation "Do ACTION (the rules' word) on NATIVE, its target: the native
state first, then the event (brief: the intent table).")
  (:method (action backend run native)
    (declare (ignore action backend run native))
    nil))

(defun act (backend run facts &key focus)
  "Judge the message whose facts are FACTS and perform its intent. FOCUS: the
target also takes the focus when it is in the focus order (a mouse press)."
  (multiple-value-bind (action handle) (judge backend facts)
    (let ((native (and action (native backend handle))))
      (when native
        (when (and focus (member handle (scene-order (scene backend))))
          (set-focus backend handle))
        (perform action backend run native)
        (invalidate backend)))))

;;; ---- the messages ----

(defgeneric handle-message (message backend run)
  (:documentation "Take MESSAGE as the terminal user's input.")
  (:method (message backend run)
    (declare (ignore message backend run))
    nil))

(defun take-message (backend run message)
  "MESSAGE as user input -> the events the run took, in dispatch order."
  (let ((*events* '())
        (*message* message)
        (*hit* nil))
    (typecase message
      (drawn-message (note-read backend))
      ;; typed or pressed before the question was on the screen: no answer to it
      ((or tui:key-message tui:paste-message tui:mouse-message)
       (unless (unread-question-p backend)
         (handle-message message backend run)))
      (t (handle-message message backend run)))
    (nreverse *events*)))

(defmethod handle-message ((message tui:key-message) backend run)
  ;; only presses and repeats count
  (unless (eq (tui:key-message-action message) :release)
    (let* ((chord (ui-tui-chord message))
           (text (tui:key-message-text message))
           (plain (and (stringp text) (plusp (length text))
                       (null (intersection '(:ctrl :alt :super :meta)
                                           (tui:key-message-modifiers message))))))
      (when (or chord plain)
        (act backend run
             (cons (list :key (or chord text))
                   (and plain (list (list :plain 1)))))))))

(defmethod handle-message ((message tui:paste-message) backend run)
  (act backend run (list (list :paste 1))))

(defmethod handle-message ((message tui:mouse-message) backend run)
  ;; presses only
  (when (eq (tui:mouse-message-action message) :press)
    (let* ((*hit* (hit-at backend (tui:mouse-message-x message)
                          (tui:mouse-message-y message)))
           (facts (list (list :mouse (tui:mouse-message-button message)
                              (if *hit* (hit-handle *hit*) 0)))))
      (cond ((and (member (tui:mouse-message-button message) '(:left :right))
                  (context-menu-left-p backend))
             (close-menus backend)
             (invalidate backend))
            (t
             ;; what a press outside closes; the press goes on
             (dolist (native (dismissed backend facts))
               (dispatch run native :close))
             (act backend run facts :focus t))))))

(defmethod handle-message ((message tui:resize-message) backend run)
  (setf (b-cols backend) (max 1 (tui:resize-message-cols message))
        (b-rows backend) (max 1 (tui:resize-message-rows message)))
  (invalidate backend)
  (let ((window (scene-window (scene backend))))
    (when window
      (dispatch run (native backend window) :resize
                (* (b-cols backend) +cell-width+) (* (b-rows backend) +cell-height+)))))

(defmethod handle-message ((message tui:focus-message) backend run)
  ;; a terminal focus report is the window's
  (let ((window (scene-window (scene backend))))
    (when window
      (dispatch run (native backend window) :focus
                (and (tui:focus-message-focused-p message) t)))))

;;; ---- menus ----

(defun close-menus (backend &key (but '()))
  "Close every open popup but those of BUT."
  (map-tree (lambda (native)
              (when (and (state native :open) (not (member native but)))
                (setf (state native :open) nil)))
            backend))

(defun open-menu (backend menu)
  "Open MENU's popup: one chain of popups is open at a time."
  (close-menus backend :but (ancestors backend menu))
  (setf (state menu :open) t))

(defun close-menu (backend menu)
  "Close MENU's popup and those opened from it."
  (setf (state menu :open) nil)
  (map-tree (lambda (native) (setf (state native :open) nil)) backend menu))

(defun usable-p (backend native)
  (not (or (hidden-p backend native) (off-p backend native))))

(defun sibling-menus (backend menu)
  "The menus of MENU's bar that can open, in order; NIL when MENU is not in a bar."
  (let ((parent (parent-native backend menu)))
    (and parent
         (eq (window-part (kind-of parent)) :bar)
         (remove-if-not (lambda (child)
                          (and (eq (kind-of child) (kind-of menu))
                               (usable-p backend child)))
                        (child-natives backend parent)))))

(defun step-menu (backend menu delta)
  (let* ((menus (sibling-menus backend menu))
         (at (position menu menus)))
    (when (and at (rest menus))
      (close-menu backend menu)
      (open-menu backend (nth (mod (+ at delta) (length menus)) menus)))))

(defmethod perform ((action (eql :open-menu)) backend run native)
  (declare (ignore run))
  (if (state native :open)
      (close-menu backend native)
      (open-menu backend native)))

(defmethod perform ((action (eql :close-menu)) backend run native)
  (declare (ignore run))
  (close-menu backend native))

(defmethod perform ((action (eql :menu-next)) backend run native)
  (declare (ignore run))
  (step-menu backend native 1))

(defmethod perform ((action (eql :menu-previous)) backend run native)
  (declare (ignore run))
  (step-menu backend native -1))

(defmethod perform ((action (eql :menu-bar)) backend run native)
  (declare (ignore run native))
  (let* ((window (scene-window (scene backend)))
         (bar (and window
                   (find :bar (child-natives backend (native backend window))
                         :key (lambda (child) (window-part (kind-of child))))))
         (menu (and bar (find-if (lambda (child) (usable-p backend child))
                                 (child-natives backend bar)))))
    (when menu
      (open-menu backend menu))))

(defmethod perform ((action (eql :tray)) backend run native)
  ;; the tray under the press, or the first one (the key)
  (let* ((trays (trays backend))
         (tray (or (find native trays) (first trays)))
         (menu (and tray (first (child-natives backend tray)))))
    (cond ((null tray))
          ((null menu) (dispatch run tray :click))
          ((state menu :open) (close-menu backend menu))
          (t (open-menu backend menu)))))

;;; ---- pressing ----

(defun submit-form (backend run native)
  "Submit the form NATIVE is in, with its fields."
  (let ((form (ancestor-of-kind backend native :form)))
    (when form
      (dispatch run form :submit (form-fields backend form)))))

(defmethod perform ((action (eql :click)) backend run native)
  ;; an item of an open menu: the menu closes
  (when (some (lambda (ancestor) (state ancestor :open)) (ancestors backend native))
    (close-menus backend))
  (dispatch run native :click)
  (when (subtypep (native-class native) 'canvas:submit-button)
    (submit-form backend run native)))

(defmethod perform ((action (eql :check)) backend run native)
  ;; a :MIXED checkbox goes on
  (let ((checked (not (eq t (prop native :checked)))))
    (take-prop native :checked checked)
    (dispatch run native :change checked)))

(defmethod perform ((action (eql :toggle)) backend run native)
  (let ((open (not (prop native :open))))
    (take-prop native :open open)
    (dispatch run native :toggle open)))

;;; ---- text ----

(defun report-text (run native before)
  "NATIVE's widget was edited: when its text is not BEFORE, the :VALUE cell
takes it and the run gets :CHANGE. A node with no :VALUE (a file chooser)
reports nothing."
  (let ((text (widget-text native)))
    (when (and (string/= text before) (assoc :value (native-props native)))
      (take-prop native :value text)
      (dispatch run native :change text))))

(defun pasted-text (native text)
  "TEXT as NATIVE takes it: only a textarea has line breaks."
  (if (eq (kind-of native) :textarea)
      text
      (remove-if (lambda (char) (member char '(#\Newline #\Return))) text)))

(defmethod perform ((action (eql :edit)) backend run native)
  (declare (ignore backend))
  (let ((before (widget-text native)))
    ;; the widget knows of the focus from its last frame, and takes no key without it
    (setf (tw:widget-focused-p (widget native)) t)
    (if (tui:paste-message-p *message*)
        (tw:text-input-insert (widget native) (pasted-text native (tui:paste-message-text *message*)))
        (tw:widget-update (widget native) *message*))
    (if (eq (kind-of native) :combobox)
        (search-text run native before)
        (report-text run native before))))

(defmethod perform ((action (eql :newline)) backend run native)
  (declare (ignore backend))
  (let ((before (widget-text native)))
    (tw:text-input-insert (widget native) (string #\Newline))
    (report-text run native before)))

(defmethod perform ((action (eql :submit)) backend run native)
  ;; on the input; when the run does not take it, on its form
  (unless (dispatch run native :submit (widget-text native))
    (submit-form backend run native)))

(defmethod perform ((action (eql :choose)) backend run native)
  (declare (ignore backend))
  (let ((path (widget-text native)))
    (when (plusp (length path))
      (dispatch run native :choose (list path)))))

(defmethod perform ((action (eql :cancel)) backend run native)
  (declare (ignore backend))
  (dispatch run native :cancel))

;;; ---- options, tabs, tables ----

(defun step-option (run native delta)
  (let* ((keys (mapcar #'option-key (prop native :options)))
         (at (position (prop native :value) keys :test #'equal))
         (to (clamp (+ (or at -1) delta) 0 (1- (length keys)))))
    (when (and keys (not (eql to at)))
      (take-prop native :value (nth to keys))
      (dispatch run native :change (nth to keys)))))

(defmethod perform ((action (eql :option-next)) backend run native)
  (declare (ignore backend))
  (step-option run native 1))

(defmethod perform ((action (eql :option-previous)) backend run native)
  (declare (ignore backend))
  (step-option run native -1))

(defun select-tab (run native key)
  (unless (equal key (prop native :active))
    (take-prop native :active key)
    (dispatch run native :select key)))

(defun step-tab (run native delta)
  (let* ((keys (mapcar #'car (prop native :tabs)))
         (at (position (prop native :active) keys :test #'equal))
         (to (and at (+ at delta))))
    ;; nothing at the first or the last tab
    (when (and to (<= 0 to (1- (length keys))))
      (select-tab run native (nth to keys)))))

(defmethod perform ((action (eql :tab-next)) backend run native)
  (declare (ignore backend))
  (step-tab run native 1))

(defmethod perform ((action (eql :tab-previous)) backend run native)
  (declare (ignore backend))
  (step-tab run native -1))

(defun step-cursor (native name delta count)
  (setf (state native name)
        (clamp (+ (state native name 0) delta) 0 (max 0 (1- count)))))

(defmethod perform ((action (eql :column-next)) backend run native)
  (declare (ignore backend run))
  (step-cursor native :column 1 (length (prop native :columns))))

(defmethod perform ((action (eql :column-previous)) backend run native)
  (declare (ignore backend run))
  (step-cursor native :column -1 (length (prop native :columns))))

(defun activate-row (run native index)
  "The row at INDEX of the rows NATIVE shows is activated."
  (let ((row (nth index (prop native :rows))))
    (when row
      (setf (state native :row) index)
      (dispatch run native :activate (car row)))))

(defmethod perform ((action (eql :activate)) backend run native)
  (if (row-list-p native)
      (activate-node backend run native)
      (activate-row run native (row-index backend native))))

(defmethod perform ((action (eql :sort)) backend run native)
  (declare (ignore backend))
  ;; only on a sortable column; a second time on the same column: downwards
  (let* ((columns (prop native :columns))
         (column (nth (clamp (state native :column 0) 0 (max 0 (1- (length columns))))
                      columns))
         (name (getf column :name)))
    (when (and name (getf column :sortable))
      (dispatch run native :sort
                (if (equal (prop native :sort) name)
                    (format nil "-~A" name)
                    name)))))

(defun step-page (run native delta)
  (let ((page (+ (or (prop native :page) 1) delta))
        (pages (or (prop native :page-count) 1)))
    (when (<= 1 page pages)
      (dispatch run native :page page))))

(defmethod perform ((action (eql :page-next)) backend run native)
  (declare (ignore backend))
  (step-page run native 1))

(defmethod perform ((action (eql :page-previous)) backend run native)
  (declare (ignore backend))
  (step-page run native -1))

;;; ---- surfaces ----

(defun dismiss (run native index)
  "The alert NATIVE is dismissed with its button at INDEX; with no buttons
it is closed."
  (let ((buttons (prop native :buttons)))
    (if buttons
        (let ((button (nth (clamp index 0 (1- (length buttons))) buttons)))
          (dispatch run native :button (option-key button)))
        (dispatch run native :close))))

(defmethod perform ((action (eql :button-next)) backend run native)
  (declare (ignore backend run))
  (step-cursor native :button 1 (length (alert-buttons native))))

(defmethod perform ((action (eql :button-previous)) backend run native)
  (declare (ignore backend run))
  (step-cursor native :button -1 (length (alert-buttons native))))

(defmethod perform ((action (eql :dismiss)) backend run native)
  (declare (ignore backend))
  (dismiss run native (state native :button 0)))

(defmethod perform ((action (eql :close)) backend run native)
  (declare (ignore backend))
  (dispatch run native :close))

;;; ---- a press at a place inside a node ----

(defgeneric point (place run native argument)
  (:documentation "A press on PLACE (a HIT's tag word) of NATIVE.")
  (:method (place run native argument)
    (declare (ignore place run native argument))
    nil)
  (:method ((place (eql :tab)) run native key)
    (select-tab run native key))
  (:method ((place (eql :button)) run native index)
    (setf (state native :button) index)
    (dismiss run native index)))

(defmethod perform ((action (eql :point)) backend run native)
  (let ((tag (and *hit* (hit-tag *hit*))))
    (cond ((member (kind-of native) '(:option :tree-item))
           (press-row backend run native))
          ((eq (kind-of native) :combobox)
           ;; the field: the list opens and closes
           (unless (equal tag '(:list))
             (if (state native :list)
                 (setf (state native :list) nil)
                 (open-list native))))
          ((and (eq (kind-of native) :table) (eq (first tag) :row))
           (press-table-row backend run native (second tag)))
          ((consp tag)
           (point (first tag) run native (second tag))))))

;;; ---- the focus, windows, scrolling, shortcuts ----

(defmethod perform ((action (eql :focus)) backend run native)
  (declare (ignore run))
  (when (member (native-handle native) (scene-order (scene backend)))
    (set-focus backend (native-handle native) :reveal t)))

(defun step-focus (backend delta)
  (let* ((order (scene-order (scene backend)))
         (at (position (b-focus backend) order)))
    (when order
      (set-focus backend
                 (nth (mod (+ (or at (if (plusp delta) -1 0)) delta) (length order)) order)
                 :reveal t))))

(defmethod perform ((action (eql :focus-next)) backend run native)
  (declare (ignore run native))
  (step-focus backend 1))

(defmethod perform ((action (eql :focus-previous)) backend run native)
  (declare (ignore run native))
  (step-focus backend -1))

(defun step-window (backend run delta)
  (let* ((windows (windows backend))
         (current (current-window backend))
         (at (position current windows)))
    (when (and at (rest windows))
      (let ((next (nth (mod (+ at delta) (length windows)) windows)))
        (close-menus backend)
        (dispatch run current :focus nil)
        (setf (b-window backend) (native-handle next))
        (dispatch run next :focus t)))))

(defmethod perform ((action (eql :window-next)) backend run native)
  (declare (ignore native))
  (step-window backend run 1))

(defmethod perform ((action (eql :window-previous)) backend run native)
  (declare (ignore native))
  (step-window backend run -1))

(defmethod perform ((action (eql :close-window)) backend run native)
  (declare (ignore native))
  (let ((window (current-window backend)))
    (when window
      (dispatch run window :close))))

(defun scroll-by (backend direction)
  "Scroll a pane or the content: a key by its rows less one, the wheel by three."
  (let* ((frame (frame backend))
         (pane (pane-of backend direction))
         (rows (if pane (second (state pane :view)) (frame-content-rows frame)))
         (delta (* direction (if (tui:mouse-message-p *message*) 3 (max 1 (1- rows))))))
    (if pane
        (move-pane pane delta)
        (setf (scroll backend frame) (+ (scroll backend frame) delta)))))

(defmethod perform ((action (eql :scroll-down)) backend run native)
  (declare (ignore run native))
  (scroll-by backend 1))

(defmethod perform ((action (eql :scroll-up)) backend run native)
  (declare (ignore run native))
  (scroll-by backend -1))

(defmethod perform ((action (eql :shortcut)) backend run native)
  ;; the subscription's own spelling of the chord: the run compares with it
  (let ((entry (and (tui:key-message-p *message*)
                    (assoc (ui-tui-chord *message*) (b-shortcuts backend)
                           :test #'equal))))
    (when entry
      (dispatch run native :shortcut (cdr entry)))))

;;; ---- the agent (ui-protocol src/agent.lisp) ----

(defgeneric agent-effect (action backend native payload)
  (:documentation "What the native state takes before an agent's ACTION is
dispatched (brief: the agent table); as the headless backend, a value goes
into a cell that exists.")
  (:method (action backend native payload)
    (declare (ignore action backend native payload))
    nil)
  (:method ((action (eql :change)) backend native payload)
    (when payload
      (let ((value (first payload)))
        (take-prop native (reported-prop native :change) value)
        (cond ((eq (kind-of native) :combobox)
               (setf (state native :list) nil)
               (show-choice backend native))
              ((state native :widget)
               (show-text native value))))))
  (:method ((action (eql :toggle)) backend native payload)
    (declare (ignore backend))
    (when payload (take-prop native (reported-prop native :toggle) (first payload))))
  (:method ((action (eql :select)) backend native payload)
    (declare (ignore backend))
    (when payload
      (let ((prop (reported-prop native :select)))
        ;; a table has the cell of its selection only once it has one
        (if (eq prop :selected)
            (set-prop native prop (first payload))
            (take-prop native prop (first payload))))))
  (:method ((action (eql :search)) backend native payload)
    (declare (ignore backend))
    (when payload (take-text native (first payload))))
  (:method ((action (eql :click)) backend native payload)
    (declare (ignore payload))
    (when (some (lambda (ancestor) (state ancestor :open)) (ancestors backend native))
      (close-menus backend)))
  (:method ((action (eql :dismiss)) backend native payload)
    (declare (ignore backend payload))
    (ask-anew native))
  (:method ((action (eql :close)) backend native payload)
    (declare (ignore backend payload))
    (ask-anew native)))

(defmethod ui:backend-perform ((backend ui-tui-backend) handle action payload)
  ;; the native state first, then the default method dispatches (:FOCUS: it
  ;; calls BACKEND-FOCUS)
  (let ((native (native backend handle)))
    (when native
      (agent-effect action backend native payload)
      (invalidate backend)))
  (call-next-method))

(defmethod ui:backend-perform ((backend ui-tui-backend) handle (action (eql :select-text)) payload)
  (let ((native (native backend handle)))
    (when native
      (destructuring-bind (anchor caret) payload
        (tw:text-input-select (widget native) anchor caret))
      (invalidate backend))))

(defmethod ui:backend-perform ((backend ui-tui-backend) handle (action (eql :insert-text)) payload)
  ;; as a paste: in place of the selection of the text shown now, one undo step.
  ;; The run hears of it once, whether the text is another one or not.
  (let ((native (native backend handle)))
    (when native
      (tw:text-input-insert (widget native) (first payload))
      (let ((text (widget-text native)))
        (take-prop native :value text)
        (invalidate backend)
        (ui:ui-dispatch (b-run backend) handle :change text)))))

(defmethod ui:backend-focus ((backend ui-tui-backend) handle)
  ;; only a node of the focus order takes it -> true when it did
  (when (member handle (scene-order (scene backend)))
    (set-focus backend handle :reveal t)
    t))

(defmethod ui:backend-subscribe ((backend ui-tui-backend) subscription)
  ;; (:shortcut CHORD MESSAGE): the chord as the rules see it, and as given
  (when (and (consp subscription) (eq (first subscription) :shortcut)
             (stringp (second subscription)))
    (let ((chord (asked-chord (second subscription))))
      (when chord
        (push (cons chord (second subscription)) (b-shortcuts backend))
        (invalidate backend))))
  nil)

(defmethod ui:backend-unsubscribe ((backend ui-tui-backend) subscription)
  (when (and (consp subscription) (eq (first subscription) :shortcut))
    (setf (b-shortcuts backend)
          (remove (second subscription) (b-shortcuts backend)
                  :key #'cdr :test #'equal :count 1))
    (invalidate backend))
  nil)

(defmethod ui:backend-capture ((backend ui-tui-backend) handle)
  "The rows of HANDLE's rectangle that are on screen, as strings with the
trailing blanks trimmed; NIL when none is. A secret text is a fixed number of
marks, whatever its length."
  (call-with-capture-layout
   backend
   (lambda ()
     (let* ((native (native backend handle))
            (frame (frame backend))
            (hit (and native (gethash handle (frame-rects frame)))))
       (when hit
         (multiple-value-bind (first end) (visible-rows backend frame hit)
           (when (< first end)
             (let ((lines (screen-lines backend))
                   (left (max 0 (hit-x hit)))
                   (right (+ (hit-x hit) (hit-w hit))))
               (loop for row from first below end
                     for line = (nth row lines)
                     collect (string-right-trim
                              " "
                              (clip (subseq line (length (clip line left))) (- right left))))))))))))
