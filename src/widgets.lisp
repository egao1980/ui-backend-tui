(in-package #:ui-backend-tui)

;;; The terminal forms of the wider vocabulary (ui-protocol 0.8.0, slice UN):
;;; the leaves, the containers with a gesture of their own, the lists, and what
;;; floats over the flow. The pass itself is in src/layout.lisp.

(defun gauge (part whole cells full empty)
  "CELLS characters, the first PART/WHOLE of them FULL."
  (let ((filled (if (plusp whole)
                    (clamp (round (* cells part) whole) 0 cells)
                    0)))
    (concatenate 'string
                 (make-string filled :initial-element full)
                 (make-string (- cells filled) :initial-element empty))))

;;; ---- leaves ----

(defmethod natural-width ((kind (eql :heading)) backend native width)
  (declare (ignore backend))
  (max 1 (min width (reduce #'max (lines (text-of (prop native :text))) :key #'length))))

(defmethod place ((kind (eql :heading)) backend native x y width)
  (emit-lines (wrap (text-of (prop native :text)) width) x y width
              (node-style backend native :bold t)))

(defmethod natural-width ((kind (eql :separator)) backend native width)
  (declare (ignore backend))
  (if (eq (prop native :orientation) :vertical) 1 width))

(defmethod place ((kind (eql :separator)) backend native x y width)
  (emit-text x y (if (eq (prop native :orientation) :vertical)
                     "│"
                     (make-string width :initial-element #\─))
             (node-style backend native))
  1)

(defmethod face ((kind (eql :progress)) native)
  (let ((value (held native :value))
        (max (or (held native :max) 1)))
    (format nil "~@[~A: ~]~A" (prop native :label)
            (cond ((secret-p native) (string +mask+))
                  ((null value) "░░░░░░░░░░ …")
                  (t (format nil "~A ~D%" (gauge value max 10 #\█ #\░)
                             (if (plusp max)
                                 (clamp (round (* 100 value) max) 0 100)
                                 0)))))))

(defmethod place ((kind (eql :progress)) backend native x y width)
  (hug backend native x y width))

(defmethod face ((kind (eql :image)) native)
  (format nil "▢ ~A" (or (prop native :alt) "image")))

(defmethod place ((kind (eql :image)) backend native x y width)
  (hug backend native x y width))

(defmethod face ((kind (eql :icon)) native)
  (text-of (or (prop native :label) (prop native :name))))

(defmethod place ((kind (eql :icon)) backend native x y width)
  (hug backend native x y width))

(defmethod face ((kind (eql :link)) native)
  (text-of (or (prop native :label) (prop native :href))))

(defmethod place ((kind (eql :link)) backend native x y width)
  ;; an OSC 8 link where the terminal has them; the address of a secret one is
  ;; not written to the terminal
  (let ((href (and (not (secret-p native)) (held native :href))))
    (hug backend native x y width
         (tp:make-style :underline :single :hyperlink href
                        :inverse (focused-p backend native)
                        :faint (faint-p backend native)))))

;;; ---- controls ----

(defun slider-range (native)
  "The value, the lowest, the highest and the step of the slider NATIVE."
  (let* ((low (or (held native :min) 0))
         (high (or (held native :max) 100))
         (value (held native :value)))
    (values (if (realp value) value low) low high (or (held native :step) 1))))

(defun number-text (number)
  (if (typep number '(and rational (not integer)))
      (princ-to-string (float number))
      (princ-to-string number)))

(defparameter +slider-cells+ 10)

(defmethod face ((kind (eql :slider)) native)
  (multiple-value-bind (value low high) (slider-range native)
    (format nil "~@[~A: ~]~A" (prop native :label)
            (if (secret-p native)
                (string +mask+)
                (let ((bar (gauge (- value low) (- high low) (1- +slider-cells+) #\━ #\─)))
                  ;; the knob stands where the filled part ends
                  (format nil "~A●~A ~A"
                          (remove #\─ bar) (remove #\━ bar) (number-text value)))))))

(defmethod place ((kind (eql :slider)) backend native x y width)
  (unless (secret-p native)
    (note-part native '(:bar) (+ x (length (field-prefix native))) y +slider-cells+ 1))
  (hug backend native x y width))

(defmethod face ((kind (eql :switch)) native)
  (format nil "~A~@[ ~A~]"
          (case (prop native :checked)
            ((nil) "[off]")
            (:hidden (format nil "[~A]" +mask+))
            (t "[on ]"))
          (prop native :label)))

(defmethod place ((kind (eql :switch)) backend native x y width)
  (hug backend native x y width))

(defmethod natural-width ((kind (eql :radio-group)) backend native width)
  (declare (ignore backend))
  (max 1 (min width (reduce #'max (held native :options)
                            :key (lambda (option)
                                   (+ 4 (length (shown native (option-label option)))))
                            :initial-value (length (text-of (prop native :legend)))))))

(defmethod place ((kind (eql :radio-group)) backend native x y width)
  (let* ((secret (secret-p native))
         (options (held native :options))
         (options (if (and secret *mask-length* options) (list (first options)) options))
         (chosen (position (held native :value) options :key #'option-key :test #'equal))
         (plain (node-style backend native :inverse nil))
         (row y))
    (when (prop native :legend)
      (emit-text x row (text-of (prop native :legend)) plain width)
      (incf row))
    (loop for option in options
          for i from 0
          do (emit-text x row
                        (format nil "(~A) ~A"
                                (cond (secret +mask+) ((eql i chosen) #\•) (t #\Space))
                                (shown native (option-label option)))
                        (if (eql i (if secret 0 (or chosen 0)))
                            (node-style backend native)
                            plain)
                        width)
             (note-part native (list :choice (option-key option)) x row width 1)
             (incf row))
    (- row y)))

;;; ---- containers ----

(defmethod place ((kind (eql :item-list)) backend native x y width)
  (let ((row y)
        (number 0))
    (dolist (child (child-natives backend native) (- row y))
      (when (flows-p backend child)
        (let* ((mark (if (prop native :ordered) (format nil "~D. " (incf number)) "• "))
               (indent (length mark)))
          (emit-text x row mark (node-style backend native) width)
          (incf row (max 1 (place-node backend child (+ x indent) row (- width indent)))))))))

(defun place-wrapped (backend native x y width gap)
  "The children of NATIVE side by side, each as wide as it likes, in as many rows
as they need."
  (let ((column x)
        (row y)
        (tall 0))
    (dolist (child (child-natives backend native) (- (+ row tall) y))
      (when (flows-p backend child)
        (let ((w (wanted-width backend child width)))
          (when (and (> column x) (> (+ column w) (+ x width)))
            (incf row tall)
            (setf column x tall 0))
          (setf tall (max tall (place-node backend child column row w)))
          (incf column (+ w gap)))))))

(defun wrapped-width (backend native width gap)
  (let ((children (remove-if-not (lambda (child) (flows-p backend child))
                                 (child-natives backend native))))
    (max 1 (min width (+ (* gap (max 0 (1- (length children))))
                         (loop for child in children
                               sum (wanted-width backend child width)))))))

(defmethod natural-width ((kind (eql :toolbar)) backend native width)
  (if (eq (prop native :orientation) :vertical)
      width
      (wrapped-width backend native width 1)))

(defmethod place ((kind (eql :toolbar)) backend native x y width)
  (if (eq (prop native :orientation) :vertical)
      (place-children backend native x y width)
      (place-wrapped backend native x y width 1)))

(defmethod natural-width ((kind (eql :status-bar)) backend native width)
  (wrapped-width backend native width 2))

(defmethod place ((kind (eql :status-bar)) backend native x y width)
  (place-wrapped backend native x y width 2))

(defun pane-rows (native top)
  "The most rows the scroll pane NATIVE shows, TOP rows below its label: what it is
given, or half of the content, so that what is around it stays in sight."
  (let ((given (given-rows native)))
    (if given
        (- given top)
        (max 3 (floor (max 0 (- (frame-rows *frame*) 2)) 2)))))

(defmethod place ((kind (eql :scroll)) backend native x y width)
  ;; the rows, and a column with the bar; a cell of width goes to the bar also
  ;; when all is in sight, so the content does not jump when it grows
  (let* ((label (prop native :label))
         (top (if label (1+ y) y))
         (inner (max 1 (1- width)))
         (content (measure (lambda () (place-children backend native x 0 inner))))
         (rows (max 1 (min content (pane-rows native (- top y)))))
         (limit (max 0 (- content rows)))
         (offset (clamp (state native :offset 0) 0 limit)))
    (unless *mask-length*
      ;; a capture may be shorter than the screen (secrets): it moves nothing
      (setf (state native :offset) offset
            (state native :view) (list top rows limit)))
    (when label
      (emit-text x y (text-of label) (node-style backend native :inverse nil) width))
    (let ((*clips* (cons (cons top rows) *clips*)))
      (place-children backend native x (- top offset) inner))
    (let ((knob (if (plusp limit) (round (* offset (1- rows)) limit) 0))
          (style (node-style backend native)))
      (dotimes (i rows)
        (emit-text (+ x inner) (+ top i)
                   (cond ((zerop limit) "│")
                         ((= i knob) "█")
                         ((= i 0) "▲")
                         ((= i (1- rows)) "▼")
                         (t "│"))
                   style 1)))
    (+ rows (- top y))))

(defun split-position (native)
  "The share of the first pane, in percent."
  (let ((position (held native :position)))
    (if (realp position) (clamp (round position) 1 99) 50)))

(defmethod place ((kind (eql :split)) backend native x y width)
  (let* ((panes (remove-if-not (lambda (child) (flows-p backend child))
                               (child-natives backend native)))
         (position (if (secret-p native) 50 (split-position native)))
         (style (node-style backend native)))
    (destructuring-bind (&optional first second) panes
      (cond ((or (null second) (< width 3))
             (flow backend panes x y width))
            ((eq (prop native :direction) :vertical)
             (let* ((above (place-node backend first x y width))
                    (label (if (secret-p native) "───" (format nil "─── ~D% " position))))
               (emit-text x (+ y above)
                          (concatenate 'string label
                                       (make-string (max 0 (- width (length label)))
                                                    :initial-element #\─))
                          style width)
               (+ above 1 (place-node backend second x (+ y above 1) width))))
            (t
             (let* ((room (1- width))
                    (left (clamp (round (* room position) 100) 1 (1- room)))
                    (height (max 1
                                 (place-node backend first x y left)
                                 (place-node backend second (+ x left 1) y (- room left)))))
               (dotimes (i height height)
                 (emit-text (+ x left) (+ y i) "│" style 1))))))))

;;; ---- rows ----

(defstruct look
  native        ; the listbox, tree or combobox the rows are of
  cursor        ; the node the cursor is on
  chosen        ; the selection keys
  marks-p       ; a column for the choice?
  secret)

(defvar *look*)
(setf (documentation '*look* 'variable) "The LOOK of the rows being placed.")

(defun look-of (backend native)
  (make-look :native native
             :cursor (cursor-row backend native)
             :chosen (chosen-keys native)
             :marks-p (or (eq (kind-of native) :combobox)
                          (member (held native :selection-mode) '(:single :multiple)))
             :secret (secret-p native)))

(defun drawn-rows (backend native)
  "The rows of NATIVE that are drawn: in a capture one stands for any number of
secret ones."
  (let ((rows (rows-of backend native)))
    (if (and *mask-length* rows (secret-p native))
        (list (first rows))
        rows)))

(defun row-face (backend row)
  "The text of the node ROW without its description -> it, and the column of a
tree item's mark."
  (let* ((look *look*)
         (list (look-native look))
         (mark (cond ((not (look-marks-p look)) "")
                     ((look-secret look) (format nil "~A " +mask+))
                     ((member (row-key backend list row) (look-chosen look) :test #'equal) "✓ ")
                     (t "  ")))
         (item (eq (kind-of row) :tree-item))
         (indent (if item
                     (* 2 (count :tree-item (ancestors backend row) :key #'kind-of))
                     0)))
    (values (format nil "~A~A~A~A~:[~; …~]" mark
                    (make-string indent :initial-element #\Space)
                    (cond ((not item) "")
                          ((look-secret look) (format nil "~A " +mask+))
                          ((not (branch-p backend row)) "  ")
                          ((held row :expanded) "▾ ")
                          (t "▸ "))
                    (text-of (prop row :label))
                    (prop row :busy))
            (+ (length mark) indent))))

(defun place-list-row (backend row x y width)
  (let ((cursor (and (eq row (look-cursor *look*))
                     (focused-p backend (look-native *look*)))))
    (multiple-value-bind (face column) (row-face backend row)
      (emit-text x y face (node-style backend row :inverse cursor) width)
      (when (eq (kind-of row) :tree-item)
        (note-part row '(:mark) (+ x column) y 2 1))
      (when (prop row :description)
        (emit-text (+ x (length face) 2) y (text-of (prop row :description))
                   (tp:make-style :faint t) (max 0 (- width (length face) 2))))))
  1)

(defmethod place ((kind (eql :option)) backend native x y width)
  (place-list-row backend native x y width))

(defmethod place ((kind (eql :tree-item)) backend native x y width)
  (place-list-row backend native x y width))

(defun row-width (backend row)
  (+ (length (row-face backend row))
     (if (prop row :description) (+ 2 (length (text-of (prop row :description)))) 0)))

(defun window-note (native)
  "Which rows of how many a windowed list has, or NIL when it has all."
  (let ((total (held native :total))
        (count (length (native-children native)))
        (offset (or (held native :offset) 0)))
    (and (integerp total) (< count total) (plusp count) (null (held native :indices))
         (format nil "rows ~D-~D of ~D" (1+ offset) (+ offset count) total))))

(defun place-list (backend native x y width)
  "Label, rows, and which part of the whole they are."
  (let ((*look* (look-of backend native))
        (rows (drawn-rows backend native))
        (plain (node-style backend native :inverse nil))
        (line y))
    (when (prop native :label)
      (emit-text x line (format nil "~A:" (text-of (prop native :label))) plain width)
      (incf line))
    (dolist (row rows)
      (incf line (place-node backend row x line width)))
    (unless rows
      (emit-text x line "—" (node-style backend native) width)
      (incf line))
    (let ((note (and (not (secret-p native)) (window-note native))))
      (when note
        (emit-text x line note (tp:make-style :faint t) width)
        (incf line)))
    (- line y)))

(defun list-width (backend native width)
  (let ((*look* (look-of backend native)))
    (max 1 (min width
                (reduce #'max (drawn-rows backend native)
                        :key (lambda (row) (row-width backend row))
                        :initial-value (1+ (length (text-of (prop native :label)))))))))

(defmethod natural-width ((kind (eql :listbox)) backend native width)
  (list-width backend native width))

(defmethod natural-width ((kind (eql :tree)) backend native width)
  (list-width backend native width))

(defmethod place ((kind (eql :listbox)) backend native x y width)
  (place-list backend native x y width))

(defmethod place ((kind (eql :tree)) backend native x y width)
  (place-list backend native x y width))

;;; ---- the field of a combobox ----

(defmethod natural-width ((kind (eql :combobox)) backend native width)
  (declare (ignore backend))
  (min width (+ (length (field-prefix native))
                (max 12 (1+ (length (shown native (widget-text native)))))
                2)))

(defmethod yields-p ((kind (eql :combobox)) native)
  (declare (ignore native))
  nil)

(defmethod place ((kind (eql :combobox)) backend native x y width)
  (let ((width (natural-width kind backend native width)))
    (place-field backend native x y (max 1 (- width 2)))
    (emit-text (+ x (max 0 (- width 2))) y " ▾" (node-style backend native :inverse nil) 2)
    (values 1 width)))

;;; ---- what floats over the flow ----

(defparameter +popover-width+ 44 "The most cells of text in a popover.")
(defparameter +list-rows+ 8 "The most rows of an open list.")

(defun surface-of (backend native)
  "The window or the overlay NATIVE is laid out in."
  (find-if (lambda (ancestor)
             (or (eq (kind-of ancestor) :window)
                 (eq (window-part (kind-of ancestor)) :overlay)))
           (ancestors backend native)))

(defun float-place (hit w h)
  "Where a float of W by H cells goes that belongs to the rectangle of HIT: under
it, over it when the screen ends before -> column, row."
  (let* ((cols (frame-cols *frame*))
         (rows (frame-rows *frame*))
         (below (reduce #'min (hit-clips hit)
                        :key (lambda (clip) (+ (car clip) (cdr clip)))
                        :initial-value (+ (hit-y hit) (hit-h hit)))))
    (values (max 0 (min (hit-x hit) (- cols w)))
            (cond ((or (eq (hit-layer hit) :content) (<= (+ below h) rows)) below)
                  ((>= (- (hit-y hit) h) 0) (- (hit-y hit) h))
                  (t (max 0 (- rows h)))))))

(defun popover-anchor (backend native)
  "The HIT of what the popover NATIVE stands at: its anchor, else its parent; for
one that hangs on the window itself the end of the content."
  (let* ((parent (parent-native backend native))
         (anchor (sibling-of-key backend native (held native :anchor)))
         (rects (frame-rects *frame*)))
    (or (and anchor (gethash (native-handle anchor) rects))
        (if (eq (kind-of parent) :window)
            (make-hit :layer :content :x 0 :w 0 :h 0
                      :y (+ (frame-content-top *frame*) (frame-content-height *frame*)))
            (gethash (native-handle parent) rects)))))

(defmethod place ((kind (eql :popover)) backend native x y width)
  (let ((h (+ 2 (measure (lambda () (place-children backend native 0 0 (- width 2)))))))
    (emit-box x y width h :fill t)
    (place-children backend native (1+ x) (1+ y) (- width 2))
    h))

(defun place-popover (backend native)
  "-> the row under it."
  (let ((hit (popover-anchor backend native)))
    (if (null hit)
        0
        (let* ((*layer* (hit-layer hit))
               (room (max 1 (min +popover-width+ (- (frame-cols *frame*) 2))))
               (w (+ 2 (loop for child in (child-natives backend native)
                             when (flows-p backend child)
                               maximize (wanted-width backend child room) into widest
                             finally (return (max 1 (or widest 1))))))
               (h (measure (lambda () (place-node backend native 0 0 w)))))
          (multiple-value-bind (x y) (float-place hit w h)
            (+ y (place-node backend native x y w)))))))

(defun place-choices (backend native)
  "The open list of the combobox NATIVE -> the row under it."
  (let ((hit (gethash (native-handle native) (frame-rects *frame*))))
    (if (null hit)
        0
        (let* ((*layer* (hit-layer hit))
               (*look* (look-of backend native))
               (rows (drawn-rows backend native))
               (at (or (position (look-cursor *look*) rows) 0))
               (start (clamp (- at (1- +list-rows+)) 0 (max 0 (- (length rows) +list-rows+))))
               (shown (subseq rows start (min (length rows) (+ start +list-rows+))))
               (w (min (frame-cols *frame*)
                       (max (hit-w hit)
                            (+ 2 (reduce #'max shown :key (lambda (row) (row-width backend row))
                                                     :initial-value 1)))))
               (h (+ 2 (max 1 (length shown)))))
          (multiple-value-bind (x y) (float-place hit w h)
            (emit-box x y w h :fill t)
            (note-part native '(:list) x y w h)
            (if shown
                (loop for row in shown
                      for line from (1+ y)
                      do (place-node backend row (1+ x) line (- w 2)))
                (emit-text (1+ x) (1+ y) "—" nil (- w 2)))
            (+ y h))))))

(defun place-floats (backend surface)
  "The popovers and the open lists of SURFACE, over its flow -> the row under the
lowest one, 0 with none."
  (let ((bottom 0)
        (*clips* '()))
    (map-tree (lambda (native)
                (when (and (not (hidden-p backend native))
                           (eq (surface-of backend native) surface))
                  (case (kind-of native)
                    (:popover
                     (setf bottom (max bottom (place-popover backend native))))
                    (:combobox
                     (when (listing-p backend native)
                       (setf bottom (max bottom (place-choices backend native))))))))
              backend surface)
    bottom))

;;; ---- the hint on the status row ----

(defun hint (backend)
  "The tooltip of what the person is at (the row under the cursor, the focused
node, what they are in), else the address of a focused link; or NIL. The tooltip
of a tray is its face."
  (let* ((focus (and (b-focus backend) (native backend (b-focus backend))))
         (row (and focus (cursor-row backend focus))))
    (when focus
      (or (some (lambda (native)
                  (and (not (eq (kind-of native) :tray)) (prop native :tooltip)))
                (if row
                    (cons row (ancestors backend row))
                    (cons focus (ancestors backend focus))))
          (and (eq (kind-of focus) :link) (prop focus :href))))))

(defun place-hint (backend width)
  (let ((hint (hint backend)))
    (when hint
      (emit-text 0 (1- (frame-rows *frame*)) (substitute #\Space #\Newline (text-of hint))
                 (tp:make-style :faint t) (max 0 width)))))
