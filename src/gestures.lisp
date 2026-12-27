(in-package #:ui-backend-tui)

;;; What the actions of the wider vocabulary do (the rules name them, see
;;; src/rules.lisp): sliders and splits, rows and selections, trees, the
;;; combobox, scroll panes, context menus.

(defun report (run native event value)
  "NATIVE's prop that EVENT reports takes VALUE and the run gets EVENT. An event
that its handler was refused puts the old value back -> true when the run took
it."
  (let* ((prop (reported-prop native event))
         (before (held native prop)))
    (set-prop native prop value)
    (or (dispatch run native event value)
        (when (held native (ecase event
                             (:change :on-change) (:select :on-select) (:toggle :on-toggle)))
          (set-prop native prop before)
          nil))))

;;; ---- sliders, splits, radio groups ----

(defun change-number (run native value)
  (unless (eql value (held native (reported-prop native :change)))
    (report run native :change value)))

(defun step-number (run native direction)
  (if (eq (kind-of native) :split)
      (change-number run native (clamp (+ (split-position native) (* 5 direction)) 1 99))
      (multiple-value-bind (value low high step) (slider-range native)
        (change-number run native (clamp (+ value (* direction step)) low high)))))

(defmethod perform ((action (eql :increase)) backend run native)
  (declare (ignore backend))
  (step-number run native 1))

(defmethod perform ((action (eql :decrease)) backend run native)
  (declare (ignore backend))
  (step-number run native -1))

(defmethod perform ((action (eql :lowest)) backend run native)
  (declare (ignore backend))
  (change-number run native (nth-value 1 (slider-range native))))

(defmethod perform ((action (eql :highest)) backend run native)
  (declare (ignore backend))
  (change-number run native (nth-value 2 (slider-range native))))

(defmethod perform ((action (eql :choose-at)) backend run native)
  ;; a press on the bar of a slider, on a choice of a radio group
  (declare (ignore backend))
  (destructuring-bind (&optional place argument) (and *hit* (hit-tag *hit*))
    (case place
      (:choice (unless (equal argument (held native :value))
                 (report run native :change argument)))
      (:bar (multiple-value-bind (value low high step) (slider-range native)
              (declare (ignore value))
              (let ((share (/ (- (tui:mouse-message-x *message*) (hit-x *hit*))
                              (1- (hit-w *hit*)))))
                (change-number run native
                               (clamp (+ low (* step (round (* share (- high low)) step)))
                                      low high))))))))

;;; ---- the cursor over rows ----

(defun ask-window (backend run native parent forward)
  "The cursor of NATIVE moves past what PARENT (NATIVE, or an item of the tree) has
mounted of its rows: ask for the window beyond, one row of the old one kept ->
true when there is one to ask for."
  (let* ((count (length (child-natives backend parent)))
         (offset (or (held parent :offset) 0))
         (total (held parent :total))
         (move (max 1 (1- count))))
    (when (and (held parent :on-range) (plusp count) (null (held parent :indices))
               (if forward
                   (or (null total) (< (+ offset count) total))
                   (plusp offset)))
      (setf (state native :wanted)
            (cons (native-handle parent) (if forward (+ offset count) (1- offset))))
      (dispatch run parent :range
                (max 0 (if forward
                           (if total (min (+ offset move) (- total count)) (+ offset move))
                           (- offset move)))
                count)
      t)))

(defun edge-parents (backend native row forward)
  "The collections up to NATIVE whose last mounted row (the first, not FORWARD)
ROW is or ends."
  (loop for child = row then parent
        for parent = (parent-native backend child)
        for rows = (child-natives backend parent)
        while (eq child (if forward (car (last rows)) (first rows)))
          collect parent
        until (eq parent native)))

(defun step-row (backend run native delta)
  (if (not (row-list-p native))
      (step-cursor native :row delta (row-count backend native))
      (let* ((rows (rows-of backend native))
             (at (row-index backend native))
             (row (nth at rows))
             (to (+ at delta))
             (forward (plusp delta)))
        (when row
          (unless (and (not (and forward (held row :expanded) (child-natives backend row)))
                       (some (lambda (parent) (ask-window backend run native parent forward))
                             (edge-parents backend native row forward)))
            (when (<= 0 to (1- (length rows)))
              (move-cursor backend native to)))))))

(defmethod perform ((action (eql :row-next)) backend run native)
  (step-row backend run native 1)
  (setf (b-reveal backend) t))

(defmethod perform ((action (eql :row-previous)) backend run native)
  (step-row backend run native -1)
  (setf (b-reveal backend) t))

(defmethod perform ((action (eql :row-first)) backend run native)
  (declare (ignore run))
  (move-cursor backend native 0))

(defmethod perform ((action (eql :row-last)) backend run native)
  (declare (ignore run))
  (move-cursor backend native (1- (row-count backend native))))

;;; ---- selections ----

(defun select-keys (run native keys)
  (unless (equal keys (chosen-keys native))
    (report run native :select keys)))

(defun multiple-p (native)
  (eq (held native :selection-mode) :multiple))

(defun pickable-p (backend native index)
  (and (< -1 index (row-count backend native))
       (or (not (row-list-p native))
           (usable-p backend (nth index (rows-of backend native))))))

(defun pick (backend run native index)
  "The row at INDEX is chosen: alone, or with :MULTIPLE taken in or out."
  (when (pickable-p backend native index)
    (let ((key (nth index (row-keys backend native)))
          (chosen (chosen-keys native)))
      (setf (state native :anchor) index)
      (select-keys run native
                   (cond ((not (multiple-p native)) (list key))
                         ((member key chosen :test #'equal)
                          (remove key chosen :test #'equal))
                         (t (append chosen (list key))))))))

(defmethod perform ((action (eql :pick)) backend run native)
  (pick backend run native (row-index backend native)))

(defun extend (backend run native delta)
  "The cursor moves by DELTA; what is chosen is what lies between it and the row
chosen last (where the cursor was, with none)."
  (let* ((before (row-index backend native))
         (anchor (or (state native :anchor) before))
         (to (+ before delta)))
    (when (<= 0 to (1- (row-count backend native)))
      (move-cursor backend native to)
      (cond ((multiple-p native)
             (setf (state native :anchor) anchor)
             (let ((keys (row-keys backend native)))
               (select-keys run native
                            (loop for i from (min anchor to) to (min (max anchor to)
                                                                     (1- (length keys)))
                                  when (pickable-p backend native i)
                                    collect (nth i keys)))))
            (t (pick backend run native to))))))

(defmethod perform ((action (eql :extend-next)) backend run native)
  (extend backend run native 1))

(defmethod perform ((action (eql :extend-previous)) backend run native)
  (extend backend run native -1))

(defmethod perform ((action (eql :pick-all)) backend run native)
  (when (multiple-p native)
    (select-keys run native
                 (loop for key in (row-keys backend native)
                       for i from 0
                       when (pickable-p backend native i)
                         collect key))))

(defun activate-node (backend run native)
  "The row under the cursor of the listbox or tree NATIVE is activated."
  (let ((row (cursor-row backend native)))
    (when (and row (usable-p backend row))
      (dispatch run native :activate (row-key backend native row)))))

;;; ---- trees ----

(defun toggle-item (backend run item)
  (when (and (branch-p backend item) (usable-p backend item))
    (let ((open (not (held item :expanded))))
      (report run item :toggle open)
      ;; an item that has not said how many children it has is asked for them
      (when (and open (held item :on-range) (null (child-natives backend item)))
        (dispatch run item :range 0 20)))))

(defmethod perform ((action (eql :expand)) backend run native)
  ;; open the item; an open one: to its first child
  (let ((item (cursor-row backend native)))
    (cond ((null item))
          ((not (held item :expanded)) (toggle-item backend run item))
          ((child-natives backend item) (step-row backend run native 1)))))

(defmethod perform ((action (eql :collapse)) backend run native)
  ;; close the item; a closed one or a leaf: to its parent
  (let* ((item (cursor-row backend native))
         (parent (and item (parent-native backend item))))
    (cond ((null item))
          ((and (held item :expanded) (branch-p backend item)) (toggle-item backend run item))
          ((not (eq parent native))
           (move-cursor backend native (position parent (rows-of backend native)))))))

;;; ---- the combobox ----

(defun open-list (native)
  (setf (state native :list) t
        (state native :cursor) nil))

(defun choose-option (run native option)
  "The node OPTION is the value of the combobox NATIVE."
  (let ((key (ui:ui-handle-key run (native-handle option))))
    (setf (state native :list) nil)
    (when (or (equal key (held native :value))
              (report run native :change key))
      (show-text native (held option :label)))))

(defmethod perform ((action (eql :open-list)) backend run native)
  (declare (ignore run))
  (open-list native)
  (setf (b-reveal backend) t))

(defmethod perform ((action (eql :close-list)) backend run native)
  (declare (ignore backend run))
  (setf (state native :list) nil))

(defmethod perform ((action (eql :commit)) backend run native)
  ;; the option under the cursor; with :FREE the text, unless the cursor was
  ;; moved to an option; with the list closed: on to the next field
  (let ((option (and (state native :list)
                     (or (state native :cursor) (not (held native :free)))
                     (cursor-row backend native)))
        (text (widget-text native)))
    (cond ((and option (usable-p backend option))
           (choose-option run native option))
          (option)
          ((and (held native :free) (not (equal text (text-of (held native :value))))
                ;; the label of the value is not a new text
                (not (equal text (third (state native :shown)))))
           (setf (state native :list) nil)
           (report run native :change text))
          ((state native :list) (setf (state native :list) nil))
          (t (step-focus backend 1)))))

(defun take-text (native text)
  "The combobox NATIVE shows TEXT as typed; SHOW-CHOICE knows of it."
  (set-prop native :text text)
  (setf (state native :shown) (cons text (rest (state native :shown))))
  (show-text native text))

(defun search-text (run native before)
  "The text of the combobox NATIVE was edited: its list opens, :TEXT takes the text
and the run gets :SEARCH."
  (let ((text (widget-text native)))
    (when (string/= text before)
      (open-list native)
      (take-text native text)
      (dispatch run native :search text))))

;;; ---- a press on a row ----

(defun press-row (backend run row)
  "The left button on the node ROW: the mark of a tree item opens and closes it,
else the row is chosen as Space does; where nothing is chosen, or it was chosen
already (:SINGLE), it is activated as Enter does."
  (let* ((native (collection-of backend row))
         (index (and native (position row (rows-of backend native)))))
    (when index
      (when (member (native-handle native) (scene-order (scene backend)))
        (set-focus backend (native-handle native)))
      (cond ((eq (kind-of native) :combobox)
             (unless (held native :read-only)
               (choose-option run native row)))
            (t
             (move-cursor backend native index)
             (cond ((equal (hit-tag *hit*) '(:mark))
                    (toggle-item backend run row))
                   ((or (null (mode native))
                        (and (not (multiple-p native))
                             (member (row-key backend native row) (chosen-keys native)
                                     :test #'equal)))
                    (activate-node backend run native))
                   (t (pick backend run native index))))))))

(defun press-table-row (backend run native index)
  (cond ((mode native)
         (move-cursor backend native index)
         (pick backend run native index))
        (t (activate-row run native index))))

;;; ---- scroll panes ----

(defun pane-of (backend direction)
  "The scroll pane that a scrolling key or the wheel means: the nearest one around
the pointer or the focus that can still go in DIRECTION; or NIL."
  (let* ((handle (if (tui:mouse-message-p *message*)
                     (and *hit* (hit-handle *hit*))
                     (b-focus backend)))
         (native (and handle (native backend handle))))
    (when native
      (find-if (lambda (native)
                 (and (eq (kind-of native) :scroll)
                      (let ((offset (state native :offset 0)))
                        (if (plusp direction)
                            (< offset (or (third (state native :view)) 0))
                            (plusp offset)))))
               (cons native (ancestors backend native))))))

(defun scroll-pane (backend native delta)
  "The gesture: the layout tells how far NATIVE can go."
  (frame backend)
  (move-pane native delta))

(defmethod perform ((action (eql :pane-down)) backend run native)
  (declare (ignore run))
  (scroll-pane backend native 1))

(defmethod perform ((action (eql :pane-up)) backend run native)
  (declare (ignore run))
  (scroll-pane backend native -1))

(defmethod perform ((action (eql :pane-first)) backend run native)
  (declare (ignore run))
  (scroll-pane backend native (- (state native :offset 0))))

(defmethod perform ((action (eql :pane-last)) backend run native)
  (declare (ignore run))
  (frame backend)
  (scroll-pane backend native (or (third (state native :view)) 0)))

;;; ---- context menus ----

(defun menu-of-window (backend native key)
  "The menu with KEY among the children of the window NATIVE is in, or NIL."
  (let ((window (ancestor-of-kind backend native :window)))
    (when window
      (find-if (lambda (child)
                 (and (eq (kind-of child) :menu)
                      (not (hidden-p backend child))
                      (equal key (ui:ui-handle-key (b-run backend) (native-handle child)))))
               (child-natives backend window)))))

(defmethod perform ((action (eql :context-menu)) backend run native)
  ;; of the node under the pointer, or the row under the cursor, or the focus;
  ;; else of the nearest node around it that names a menu
  (let* ((mouse (tui:mouse-message-p *message*))
         (handle (if mouse (and *hit* (hit-handle *hit*)) (b-focus backend)))
         (start (and handle (native backend handle)))
         (start (or (and start (not mouse) (cursor-row backend start)) start)))
    (dolist (native (and start (cons start (ancestors backend start))))
      (let* ((key (held native :context-menu))
             (menu (and key (menu-of-window backend native key))))
        (when menu
          (destructuring-bind (x y w h) (or (screen-rect backend native) '(0 0 0 1))
            (declare (ignore w))
            (setf (state menu :at)
                  (if mouse
                      (list (tui:mouse-message-x *message*) (1+ (tui:mouse-message-y *message*)))
                      (list x (+ y h)))))
          (open-menu backend menu)
          (dispatch run menu :open (key-path backend run (native-handle native)))
          (return))))))

(defun context-menu-left-p (backend)
  "True when a context menu is on top and the press is not on it."
  (let* ((top (top-surface backend))
         (menu (and top (native backend top)))
         (root (and menu (eq (kind-of menu) :menu)
                    (find-if (lambda (native)
                               (let ((parent (parent-native backend native)))
                                 (and (eq (kind-of native) :menu)
                                      parent (eq (kind-of parent) :window))))
                             (cons menu (ancestors backend menu))))))
    (and root
         (not (and *hit*
                   (let ((native (native backend (hit-handle *hit*))))
                     (member root (cons native (ancestors backend native)))))))))
