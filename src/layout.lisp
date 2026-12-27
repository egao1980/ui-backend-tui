(in-package #:ui-backend-tui)

;;; The screen: one pass per kind places a node and records how it is drawn.
;;;
;;; (place KIND backend native x y width) -> height [, own width] puts NATIVE
;;; at X, Y in WIDTH cells: in the same pass it records the draw operations
;;; (closures on a tui canvas) and the places a press can name (a tab's label,
;;; a table row, an alert's button). PLACE-NODE records the node's rectangle
;;; around that. UI-TUI-DRAW, UI-TUI-SCREEN, UI-TUI-RECT, BACKEND-CAPTURE and
;;; the mouse all read the one FRAME this gives, so they cannot disagree.
;;;
;;; Two layers. :CONTENT is the window's flow: it is laid out once, unscrolled,
;;; and the scroll offset is applied when a rectangle is read or the
;;; operations are replayed (clipped to the content rows). :SCREEN is what
;;; does not scroll: the title, the menu bar, the status row, dialogs, the
;;; chooser, alerts and menu popups.

(defstruct hit
  handle layer x y w h
  owner     ; the surface it belongs to (a handle), for a modal top
  tag
  (clips '())) ; the scroll panes it is in, as *CLIPS*

(defstruct frame
  cols rows
  window                       ; the NATIVE of the window on screen, or NIL
  measured                     ; true of a trial that is thrown away (MEASURE)
  (content-top 1) (content-rows 0) (content-height 0)
  (rects (make-hash-table))    ; handle -> the HIT of its rectangle
  (hits '())                   ; every HIT, the last placed first
  (ops '())                    ; (layer . function of canvas, dy), in draw order
  (popups '())
  (facts '()))                 ; (name . value): the sizes the view reports

(defvar *frame*)
(defvar *layer* :screen)
(defvar *owner* nil)

(defvar *clips* '()
  "The scroll panes around what is placed, the innermost first: (top . rows) of
the part each shows, in the rows of the layer.")

(defvar *given* nil
  "(native . rows): the rows that the container around NATIVE gives it, or NIL.")

(defun given-rows (native)
  "The rows NATIVE has to fill, or NIL when it takes what it needs."
  (and (eq native (car *given*)) (cdr *given*)))

(defparameter +gap-cells+ '((:none . 0) (:s . 1) (:m . 1) (:l . 2))
  "Cells between the children of a horizontal stack or a grid, by :GAP.")

(defparameter +gap-rows+ '((:l . 1))
  "Blank rows between the children of a vertical stack, by :GAP.")

(defun gap-cells (gap)
  (let ((cell (assoc gap +gap-cells+)))
    (if cell (cdr cell) 1)))

(defun gap-rows (gap)
  (let ((cell (assoc gap +gap-rows+)))
    (if cell (cdr cell) 0)))

;;; ---- recording ----

(defun faint-p (backend native)
  "True of a node that is disabled or waits for the program."
  (or (off-p backend native) (and (prop native :busy) t)))

(defun node-style (backend native &key bold inverse (focus t))
  "Brief: the focused node is drawn inverse, a disabled or a busy one faint.
FOCUS NIL: a part of NATIVE that does not show the focus."
  (tp:make-style :inverse (or inverse (and focus (focused-p backend native)))
                 :faint (faint-p backend native)
                 :bold bold))

(defun cells (string)
  "The cells STRING takes: a wide character two, a combining mark none."
  (tui:text-width string))

(defun clip (string width)
  "The start of STRING that fits into WIDTH cells, whole characters only."
  (if (> (cells string) width)
      (tw:runs-string (tw:truncate-runs (tw:as-runs string) (max 0 width) :ellipsis ""))
      string))

(defun clipped (function clips)
  "FUNCTION (a draw operation) on the rows that the panes CLIPS show."
  (dolist (clip clips function)
    (let ((inner function))
      (destructuring-bind (top . rows) clip
        (setf function
              (lambda (canvas dy)
                (let ((first (max 0 (+ top dy)))
                      (end (min (tui:canvas-rows canvas) (+ top rows dy))))
                  (when (< first end)
                    (funcall inner
                             (tui:sub-canvas canvas 0 first (tui:canvas-cols canvas)
                                             (- end first))
                             (- dy first))))))))))

(defun emit (function)
  "Record the draw operation FUNCTION -> its cell, which FILL-CELL can fill
later when FUNCTION is NIL."
  (push (cons *layer* (and function (clipped function *clips*))) (frame-ops *frame*)))

(defun fill-cell (cell function)
  (setf (cdar cell) (clipped function *clips*)))

(defun emit-text (x y string &optional style width)
  "Record STRING at X, Y, cut to WIDTH cells when given."
  (let ((string (if width (clip string width) string))
        (style (or style tp:+default-style+)))
    (when (plusp (length string))
      (emit (lambda (canvas dy)
              (tui:draw-text canvas x (+ y dy) string :style style))))))

(defun draw-box-rows (canvas x y w h title)
  "A box that is partly off CANVAS (scrolled): TUI:DRAW-BOX draws it whole on
a canvas of its own, and its rows go to CANVAS as text, which DRAW-TEXT clips.
The box is recorded before what is inside it, so the inside is drawn over."
  (let ((box (tui:make-canvas w h)))
    (if title
        (tui:draw-box box 0 0 w h :title title)
        (tui:draw-box box 0 0 w h))
    (loop for line in (tui:canvas-lines box)
          for row from y
          do (tui:draw-text canvas x row line))))

(defun box-function (x y w h &key title fill)
  (let ((title (and title (plusp (length title)) (clip title (max 0 (- w 4))))))
    (lambda (canvas dy)
      (let ((y (+ y dy)))
        (when fill
          (tui:fill-rect canvas x y w h))
        (when (and (>= w 2) (>= h 2))
          (cond ((not (and (>= y 0) (<= (+ y h) (tui:canvas-rows canvas))))
                 (draw-box-rows canvas x y w h title))
                (title (tui:draw-box canvas x y w h :title title))
                (t (tui:draw-box canvas x y w h))))))))

(defun emit-box (x y w h &key title fill)
  (emit (box-function x y w h :title title :fill fill)))

(defun shown-widget (native)
  "The text widget to draw NATIVE with: its own, or for a secret one that holds
marks, its caret and selection at the same characters. A capture tells neither."
  (let ((widget (widget native)))
    (if (not (secret-p native))
        widget
        (let ((marks (make-instance 'tw:text-input
                                    :prompt ""
                                    :value (shown native (substitute #\Space #\Newline
                                                                     (widget-text native)))
                                    :placeholder (tw:text-input-placeholder widget))))
          (unless *mask-length*
            (multiple-value-call #'tw:text-input-select marks (tw:text-input-selection widget)))
          marks))))

(defun emit-widget (backend native x y width)
  "Record NATIVE's text widget in WIDTH cells at X, Y."
  (let ((focused (focused-p backend native)))
    (when (plusp width)
      (emit (lambda (canvas dy)
              (let ((y (+ y dy))
                    (w (min width (- (tui:canvas-cols canvas) x)))
                    (widget (shown-widget native)))
                (when (and (>= y 0) (< y (tui:canvas-rows canvas)) (plusp w))
                  (setf (tw:widget-focused-p widget) focused)
                  (tw:widget-view widget (tui:sub-canvas canvas x y w 1)))))))))

(defun note-part (native tag x y w h)
  "A place inside NATIVE that a press can name: TAG."
  (push (make-hit :handle (native-handle native) :layer *layer* :x x :y y :w w :h h
                  :owner *owner* :tag tag :clips *clips*)
        (frame-hits *frame*)))

;;; ---- the pass ----

(defgeneric place (kind backend native x y width)
  (:documentation "Place NATIVE (of KIND) at X, Y in WIDTH cells and record its
drawing -> its height in rows and, when it does not take WIDTH, its own width."))

(defgeneric face (kind native)
  (:documentation "The one-row text of a kind that hugs its text, else NIL.")
  (:method (kind native) (declare (ignore kind native)) nil))

(defgeneric window-part (kind)
  (:documentation "Where a child of a window goes: :FLOW (the content area),
:BAR (row 1), :OVERLAY (over the window), :FLOAT (over the flow, at its anchor)
or NIL (drawn by its parent).")
  (:method (kind) (declare (ignore kind)) :flow)
  (:method ((kind (eql :menu-bar))) :bar)
  (:method ((kind (eql :dialog))) :overlay)
  (:method ((kind (eql :file-chooser))) :overlay)
  (:method ((kind (eql :alert))) :overlay)
  (:method ((kind (eql :popover))) :float)
  (:method ((kind (eql :menu))) nil)
  (:method ((kind (eql :menu-item))) nil)
  (:method ((kind (eql :menu-separator))) nil)
  (:method ((kind (eql :option))) nil)
  (:method ((kind (eql :tree-item))) nil))

(defun full-face (native)
  "The FACE of NATIVE, with an ellipsis while it is busy; or NIL."
  (let ((face (face (kind-of native) native)))
    (if (and face (prop native :busy))
        (concatenate 'string face " …")
        face)))

(defgeneric natural-width (kind backend native width)
  (:documentation "The width NATIVE would like in a row of WIDTH cells: its
text for the kinds that hug, the row for the others.")
  (:method (kind backend native width)
    (declare (ignore backend))
    (let ((face (full-face native)))
      (if face
          (max 1 (min width (cells face)))
          width))))

;;; ---- what is said about a node, under it ----

(defun notes (native)
  "The lines under NATIVE: its error, its description, that it is busy (a kind
with a FACE says that itself) -> a list of (text . emphasis)."
  (when (eq (window-part (kind-of native)) :flow)
    (append (when (prop native :error)
              (list (cons (format nil "! ~A" (text-of (prop native :error))) :bold)))
            (when (prop native :description)
              (list (cons (text-of (prop native :description)) :faint)))
            (when (and (prop native :busy) (null (face (kind-of native) native)))
              (list (cons "…" :faint))))))

(defun wanted-width (backend native width)
  "The natural width of NATIVE with its NOTES, at most WIDTH."
  (max (natural-width (kind-of native) backend native width)
       (min width (reduce #'max (notes native) :key (lambda (note) (cells (car note)))
                                               :initial-value 0))))

(defun place-notes (native x y width)
  "The notes of NATIVE from X, Y -> the rows taken, the widest line."
  (let ((row y)
        (widest 0))
    (loop for (text . emphasis) in (notes native)
          for lines = (wrap text width)
          do (emit-lines lines x row width (tp:make-style emphasis t))
             (setf widest (reduce #'max lines :key #'cells :initial-value widest))
             (incf row (length lines)))
    (values (- row y) (min width widest))))

(defgeneric yields-p (kind native)
  (:documentation "True when NATIVE loses nothing in fewer cells than its natural
width: a text wraps and a container lays out again; what hugs one row of text
is cut.")
  (:method (kind native)
    (null (face kind native)))
  (:method ((kind (eql :text-input)) native)
    (declare (ignore native))
    nil)
  (:method ((kind (eql :number-input)) native)
    (declare (ignore native))
    nil)
  (:method ((kind (eql :date-input)) native)
    (declare (ignore native))
    nil))

(defun place-node (backend native x y width)
  "Place NATIVE and record its rectangle -> its height (0: it has no place)."
  (cond ((or (hidden-p backend native) (< width 1)) 0)
        (t
         (let ((hit (make-hit :handle (native-handle native) :layer *layer*
                              :x x :y y :w width :h 0 :owner *owner* :clips *clips*)))
           (push hit (frame-hits *frame*))
           (setf (gethash (native-handle native) (frame-rects *frame*)) hit)
           (multiple-value-bind (height own-width)
               (place (kind-of native) backend native x y width)
             (multiple-value-bind (rows widest) (place-notes native x (+ y height) width)
               (setf (hit-h hit) (+ height rows))
               (when own-width (setf (hit-w hit) (max own-width widest)))
               (+ height rows)))))))

(defun flows-p (backend native)
  (and (not (hidden-p backend native))
       (eq (window-part (kind-of native)) :flow)))

(defun flow (backend natives x y width &optional (gap 0))
  "NATIVES down from X, Y, GAP blank rows between -> the rows taken."
  (let ((top y)
        (first t))
    (dolist (native natives (- y top))
      (when (flows-p backend native)
        (unless first (incf y gap))
        (setf first nil)
        (incf y (place-node backend native x y width))))))

(defun place-children (backend native x y width &optional (gap 0))
  (flow backend (child-natives backend native) x y width gap))

(defmethod place (kind backend native x y width)
  ;; a kind with no form of its own: its children, as a vertical stack
  (declare (ignore kind))
  (place-children backend native x y width))

(defun hug (backend native x y width &optional (style (node-style backend native)))
  (let ((face (full-face native)))
    (emit-text x y face style width)
    (values 1 (max 1 (min width (cells face))))))

(defun wrap (string width)
  "STRING wrapped at words to WIDTH cells: a list of at least one line."
  (or (loop for part in (lines string)
            append (or (mapcar #'tw:runs-string
                               (tw:wrap-runs (tw:as-runs part) (max 1 width)))
                       (list "")))
      (list "")))

(defun lines (string)
  "STRING split at newlines."
  (loop with start = 0
        for end = (position #\Newline string :start start)
        collect (subseq string start end)
        while end
        do (setf start (1+ end))))

(defun emit-lines (lines x y width style)
  (loop for line in lines
        for row from y
        do (emit-text x row (or line "") style width))
  (length lines))

;;; ---- text and controls ----

(defmethod natural-width ((kind (eql :text)) backend native width)
  "A text hugs its longest line."
  (declare (ignore backend))
  (max 1 (min width (reduce #'max (lines (text-of (prop native :string))) :key #'cells))))

(defmethod place ((kind (eql :text)) backend native x y width)
  (emit-lines (wrap (text-of (prop native :string)) width) x y width
              (node-style backend native)))

(defmethod face ((kind (eql :button)) native)
  (format nil "[ ~A ]" (text-of (prop native :label))))

(defmethod face ((kind (eql :submit-button)) native)
  (face :button native))

(defmethod face ((kind (eql :checkbox)) native)
  (format nil "[~A]~@[ ~A~]"
          (case (prop native :checked)
            ((nil) #\Space) (:hidden +mask+) (:mixed #\-) (t #\x))
          (prop native :label)))

(defmethod face ((kind (eql :badge)) native)
  (format nil "(~A)" (text-of (prop native :text))))

(defun option-key (option) (if (consp option) (car option) option))
(defun option-label (option) (text-of (if (consp option) (cdr option) option)))

(defmethod face ((kind (eql :select-input)) native)
  (let ((option (find (held native :value) (held native :options)
                      :key #'option-key :test #'equal)))
    (format nil "~@[~A: ~]‹ ~A ›" (prop native :label)
            (shown native (if option (option-label option) "")))))

(defmethod place ((kind (eql :button)) backend native x y width)
  (hug backend native x y width))

(defmethod place ((kind (eql :submit-button)) backend native x y width)
  (hug backend native x y width))

(defmethod place ((kind (eql :checkbox)) backend native x y width)
  (hug backend native x y width))

(defmethod place ((kind (eql :badge)) backend native x y width)
  (hug backend native x y width))

(defmethod place ((kind (eql :select-input)) backend native x y width)
  (hug backend native x y width))

(defun field-prefix (native)
  (format nil "~@[~A: ~]" (prop native :label)))

(defun place-field (backend native x y width)
  "Label: value, the value in the field's text widget."
  (let* ((prefix (field-prefix native))
         (label (cells prefix)))
    (emit-text x y prefix (node-style backend native) width)
    (emit-widget backend native (+ x label) y (- width label))
    1))

(defun field-width (native width)
  "A field hugs its text: the label, the value and the cursor's cell."
  (max 1 (min width (+ (cells (field-prefix native))
                       (cells (shown native (widget-text native)))
                       1))))

(defmethod natural-width ((kind (eql :text-input)) backend native width)
  (declare (ignore backend))
  (field-width native width))

(defmethod natural-width ((kind (eql :number-input)) backend native width)
  (declare (ignore backend))
  (field-width native width))

(defmethod natural-width ((kind (eql :date-input)) backend native width)
  (declare (ignore backend))
  (field-width native width))

(defmethod place ((kind (eql :text-input)) backend native x y width)
  (place-field backend native x y width))

(defmethod place ((kind (eql :number-input)) backend native x y width)
  (place-field backend native x y width))

(defmethod place ((kind (eql :date-input)) backend native x y width)
  (place-field backend native x y width))

(defmethod place ((kind (eql :textarea)) backend native x y width)
  (let* ((label (prop native :label))
         (rows (max 1 (or (prop native :rows) 3)))
         (lines (lines (shown native (widget-text native))))
         (shown (last lines rows))
         (style (node-style backend native))
         (top (if label (1+ y) y)))
    (when label
      (emit-text x y (format nil "~A:" label) style width))
    (emit-lines shown x top width (node-style backend native :inverse nil))
    (+ rows (- top y))))

(defmethod place ((kind (eql :details)) backend native x y width)
  (emit-text x y (format nil "~:[▸~;▾~] ~A" (prop native :open) (text-of (prop native :summary)))
             (node-style backend native) width)
  (1+ (place-children backend native (+ x 2) (1+ y) (- width 2))))

(defmethod place ((kind (eql :kv-list)) backend native x y width)
  (emit-lines (loop for (key . value) in (prop native :pairs)
                    collect (format nil "~A: ~A" (text-of key) (text-of value)))
              x y width (node-style backend native)))

(defmethod place ((kind (eql :code-block)) backend native x y width)
  (emit-lines (lines (text-of (prop native :text))) x y width (node-style backend native)))

;;; ---- containers ----

(defun place-boxed (backend native x y width title)
  "A box with TITLE in its top edge, the children inside."
  (let* ((cell (emit nil))
         (footer (prop native :footer))
         (inner (place-children backend native (1+ x) (1+ y) (- width 2)))
         (height (+ inner 2 (if footer 1 0))))
    (when footer
      (emit-text (1+ x) (+ y inner 1) (text-of footer) (node-style backend native) (- width 2)))
    (fill-cell cell (box-function x y width height :title (and title (text-of title))))
    height))

(defmethod place ((kind (eql :card)) backend native x y width)
  (place-boxed backend native x y width (prop native :title)))

(defmethod place ((kind (eql :fieldset)) backend native x y width)
  (place-boxed backend native x y width (prop native :legend)))

(defun solver ()
  "The engine of the row problems. Not OPTIMIZE:*OPTIMIZE-BACKEND*: that is the
first solver the image happened to load, and another one rounds otherwise."
  (make-instance 'optimize-backend-cassowary:cassowary-backend))

(defun place-row (backend natives x y width gap)
  "NATIVES share one row of WIDTH cells: the widths are the solution of
UI-TUI-ROW-PROBLEM; with no solution every child gets one cell."
  (let* ((natives (remove-if-not (lambda (native) (flows-p backend native)) natives))
         (spec (ui-tui-row-problem
                width gap
                (mapcar (lambda (native) (wanted-width backend native width)) natives)
                (mapcar (constantly 1) natives)
                :yields (mapcar (lambda (native) (yields-p (kind-of native) native)) natives)))
         (solution (and natives (optimize:solve (apply #'optimize:make-problem spec)
                                                :backend (solver))))
         (cells (and solution
                     (eq (optimize:solution-status solution) :optimal)
                     (mapcar (lambda (entry) (round (cdr entry)))
                             (optimize:solution-values solution))))
         (height 0))
    (loop for native in natives
          for i from 0
          for (left w) = (if cells
                             (list (nth (* 2 i) cells) (nth (1+ (* 2 i)) cells))
                             (list (* i (1+ gap)) 1))
          do (setf height (max height (place-node backend native (+ x left) y w))))
    height))

(defmethod place ((kind (eql :stack)) backend native x y width)
  (if (eq (prop native :direction) :horizontal)
      (place-row backend (child-natives backend native) x y width
                 (gap-cells (prop native :gap)))
      (place-children backend native x y width (gap-rows (prop native :gap)))))

(defmethod place ((kind (eql :grid)) backend native x y width)
  (let* ((columns (prop native :columns))
         (k (max 1 (cond ((integerp columns) columns)
                         ((listp columns) (length columns))
                         (t 1))))
         (gap (gap-cells (prop native :gap)))
         (column (max 1 (floor (- width (* gap (1- k))) k)))
         (natives (remove-if-not (lambda (child) (flows-p backend child))
                                 (child-natives backend native)))
         (top y))
    (loop while natives
          do (let ((height 0))
               (loop for i below k
                     for child = (pop natives)
                     while child
                     do (setf height
                              (max height
                                   (place-node backend child (+ x (* i (+ column gap))) y
                                               column))))
               (incf y height)))
    (- y top)))

(defmethod place ((kind (eql :tabs)) backend native x y width)
  (let ((column x)
        (active (prop native :active))
        (focused (focused-p backend native)))
    (loop for (key . label) in (prop native :tabs)
          for cell = (format nil " ~A " (text-of label))
          do (emit-text column y cell
                        (node-style backend native
                                    :inverse (equal key active)
                                    :bold (and focused (equal key active)))
                        (- (+ x width) column))
             (note-part native (list :tab key) column y (cells cell) 1)
             (incf column (1+ (cells cell))))
    (1+ (place-children backend native x (1+ y) width))))

(defun sort-mark (column sort)
  "The header of COLUMN (a plist) with the mark of the table's :SORT."
  (let ((name (getf column :name))
        (header (text-of (getf column :header))))
    (cond ((or (null name) (not (stringp sort))) header)
          ((string= sort name) (format nil "~A ▲" header))
          ((string= sort (format nil "-~A" name)) (format nil "~A ▼" header))
          (t header))))

(defmethod place ((kind (eql :table)) backend native x y width)
  (let* ((columns (prop native :columns))
         (rows (prop native :rows))
         (sort (prop native :sort))
         (selecting (mode native))
         (secret (secret-p native))
         ;; with a selection only the row of the cursor shows the focus
         (style (node-style backend native :focus (not selecting)))
         (cursor (and (focused-p backend native) (state native :row 0)))
         (left (if selecting (+ x 2) x))
         (room (if selecting (max 1 (- width 2)) width))
         (row y))
    (when (prop native :caption)
      (emit-text x row (text-of (prop native :caption)) style width)
      (incf row))
    (multiple-value-bind (lines kinds)
        (tw:table-render
         (tw:make-table
          :columns (loop for column in columns
                         collect (tw:make-table-column
                                  :header (sort-mark column sort)
                                  :no-wrap t
                                  :justify (or (getf column :align) :left)))
          :rows (loop for (nil . cells) in rows collect (mapcar #'text-of cells))
          :box nil)
         room)
      (loop with index = -1
            for line in lines
            for line-kind in kinds
            do (cond ((eq line-kind :row)
                      (incf index)
                      (let ((style (node-style backend native
                                               :inverse (eql index cursor)
                                               :focus (not selecting))))
                        (when selecting
                          (emit-text x row
                                     (cond (secret (format nil "~A " +mask+))
                                           ((member (car (nth index rows)) (chosen-keys native)
                                                    :test #'equal)
                                            "✓ ")
                                           (t "  "))
                                     style width))
                        (emit-text left row line style room))
                      (note-part native (list :row index) x row width 1))
                     (t (emit-text left row line style room)))
               (incf row)))
    (when (and (null rows) (prop native :empty))
      (emit-text x row (text-of (prop native :empty)) style width)
      (incf row))
    (let ((pages (prop native :page-count)))
      (when (and (integerp pages) (> pages 1))
        (emit-text x row (format nil "Page ~A/~A" (or (prop native :page) 1) pages) style width)
        (incf row)))
    (- row y)))

;;; ---- menus ----

(defun menu-label (native)
  (format nil "~A~:[~; …~]" (text-of (prop native :label)) (prop native :busy)))

(defmethod place ((kind (eql :menu-bar)) backend native x y width)
  (let ((column x))
    (dolist (menu (child-natives backend native))
      (unless (hidden-p backend menu)
        (let ((w (cells (menu-label menu))))
          (place-node backend menu column y (max 1 (min w (- (+ x width) column))))
          (incf column (+ w 2)))))
    1))

(defmethod place ((kind (eql :menu)) backend native x y width)
  ;; in a bar: its label, the popup under it; in a popup: a row, the popup
  ;; beside it
  (let* ((parent (parent-native backend native))
         (row-p (and parent (eq (kind-of parent) :menu)))
         (open (state native :open)))
    (emit-text x y (if row-p (format nil "  ~A" (menu-label native)) (menu-label native))
               (node-style backend native :inverse (and open (not row-p)))
               width)
    (when open
      (push (if row-p
                (list native (+ x width 1) (1- y) :below)
                (list native x (1+ y) :below))
            (frame-popups *frame*)))
    1))

(defun item-width (native)
  (+ 2 (cells (menu-label native))
     (let ((shortcut (prop native :shortcut)))
       (if shortcut (+ 2 (cells (text-of shortcut))) 0))))

(defmethod place ((kind (eql :menu-item)) backend native x y width)
  (let ((style (node-style backend native))
        (shortcut (prop native :shortcut)))
    (emit-text x y (format nil "~A ~A"
                           (cond ((member (prop native :checked) '(nil :hidden)) #\Space)
                                 ((eq (prop native :kind) :radio) #\•)
                                 (t #\✓))
                           (menu-label native))
               style width)
    (when shortcut
      (let ((text (text-of shortcut)))
        (emit-text (+ x (max 0 (- width (cells text)))) y text style width)))
    1))

(defmethod place ((kind (eql :menu-separator)) backend native x y width)
  (emit-text x y (make-string width :initial-element #\─) nil width)
  1)

(defun place-popup (backend menu x y direction)
  "The popup of MENU (open): a box of its rows. DIRECTION :BELOW: its top left
is X, Y; :ABOVE: its bottom right is X, Y."
  (let* ((rows (remove-if (lambda (child) (hidden-p backend child))
                          (child-natives backend menu)))
         (inner (reduce #'max rows :initial-value 1
                                   :key (lambda (row)
                                          (if (eq (kind-of row) :menu-separator)
                                              0
                                              (item-width row)))))
         (w (+ inner 2))
         (h (+ (length rows) 2))
         (cols (frame-cols *frame*))
         (left (max 0 (if (eq direction :above) (- x w) (min x (- cols w)))))
         (top (max 0 (if (eq direction :above)
                         (- y h)
                         (min y (max 0 (- (frame-rows *frame*) h))))))
         (*layer* :screen)
         (*owner* (native-handle menu)))
    (emit-box left top w h :fill t)
    (note-part menu :popup left top w h)
    (loop for row in rows
          for line from (1+ top)
          do (place-node backend row (1+ left) line inner))))

;;; ---- overlays ----

(defun measure (thunk)
  "The value of THUNK (a placing) with nothing recorded."
  (let ((*frame* (make-frame :cols (frame-cols *frame*) :rows (frame-rows *frame*)
                             :measured t)))
    (funcall thunk)))

(defun centre (size room)
  (max 0 (floor (- room size) 2)))

(defmethod place ((kind (eql :dialog)) backend native x y width)
  (declare (ignore x y width))
  (let* ((cols (frame-cols *frame*))
         (w (min cols (max 24 (- cols 8))))
         (inner (measure (lambda () (place-children backend native 0 0 (- w 2)))))
         (h (+ inner 2))
         (left (centre w cols))
         (top (centre h (frame-rows *frame*)))
         (hit (gethash (native-handle native) (frame-rects *frame*))))
    (setf (hit-x hit) left (hit-y hit) top)
    (emit-box left top w h :title (text-of (prop native :title)) :fill t)
    (place-children backend native (1+ left) (1+ top) (- w 2))
    (place-floats backend native)
    (values h w)))

(defun alert-buttons (native)
  "The labels of NATIVE's buttons; an alert with none shows OK."
  (or (mapcar #'option-key (prop native :buttons)) (list "OK")))

(defun button-rows (native width)
  "The buttons of the alert NATIVE in rows of at most WIDTH cells: lists of
(index face column), the column that of the face. Two cells before a face are the
place of the mark of the chosen one."
  (let ((rows '()) (row '()) (column 2))
    (loop for label in (alert-buttons native)
          for index from 0
          for face = (format nil "[ ~A ]" (text-of label))
          do (when (and row (> (+ column (cells face)) width))
               (push (nreverse row) rows)
               (setf row '() column 2))
             (push (list index face column) row)
             (incf column (+ (cells face) 3)))
    (nreverse (cons (nreverse row) rows))))

(defun buttons-width (native)
  "The cells the buttons of the alert NATIVE take side by side."
  (destructuring-bind (index face column)
      (first (last (first (button-rows native most-positive-fixnum))))
    (declare (ignore index))
    (+ column (cells face))))

(defun cut-lines (lines count)
  "LINES, at most COUNT (at least one) of them; the last then says how many are not shown."
  (let ((count (max 1 count)))
    (if (<= (length lines) count)
        lines
        (append (subseq lines 0 (1- count))
                (list (format nil "… ~D more line~:P" (- (length lines) (1- count))))))))

(defun told-choice-p (native)
  "False for a capture, which an agent reads, of a secret NATIVE: what the person is
about to choose is not told."
  (not (and *mask-length* (secret-p native))))

(defmethod place ((kind (eql :alert)) backend native x y width)
  (declare (ignore x y width))
  (let* ((cols (frame-cols *frame*))
         (rows (frame-rows *frame*))
         (text (text-of (prop native :text)))
         (w (min cols (max 30 (min (+ 4 (max (cells text) (buttons-width native)))
                                   (- cols 8)))))
         (button-rows (button-rows native (- w 4)))
         ;; a long text does not push the buttons off the screen
         (lines (cut-lines (wrap text (- w 4)) (- rows 3 (length button-rows))))
         (h (+ (length lines) (length button-rows) 3))
         (left (centre w cols))
         (top (centre h rows))
         (cursor (state native :button 0))
         (plain (node-style backend native :focus nil))
         (chosen (node-style backend native :focus nil :inverse t))
         (hit (gethash (native-handle native) (frame-rects *frame*))))
    (setf (hit-x hit) left (hit-y hit) top)
    (emit-box left top w h
              :title (text-of (or (prop native :title)
                                  (string-capitalize (prop native :kind :info))))
              :fill t)
    (emit-lines lines (+ left 2) (1+ top) (- w 4) plain)
    (loop for buttons in button-rows
          for row from (+ top (length lines) 2)
          do (loop for (index face offset) in buttons
                   for column = (+ left 2 offset)
                   for chosen-p = (eql index cursor)
                   ;; Enter presses the chosen one: a mark, for who sees no inverse
                   do (when (and chosen-p (told-choice-p native))
                        (emit-text (- column 2) row ">" plain))
                      (emit-text column row face (if chosen-p chosen plain)
                                 (max 0 (- (+ left w -1) column)))
                      (note-part native (list :button index) column row (cells face) 1)))
    (values h w)))

(defmethod place ((kind (eql :file-chooser)) backend native x y width)
  (declare (ignore x y width))
  (let* ((cols (frame-cols *frame*))
         (w (min cols 60))
         (left (centre w cols))
         (top (centre 3 (frame-rows *frame*)))
         (prefix "Path: ")
         (hit (gethash (native-handle native) (frame-rects *frame*))))
    (setf (hit-x hit) left (hit-y hit) top)
    (emit-box left top w 3
              :title (text-of (or (prop native :title)
                                  (string-capitalize (prop native :mode :open))))
              :fill t)
    (emit-text (1+ left) (1+ top) prefix nil (- w 2))
    (emit-widget backend native (+ left 1 (length prefix)) (1+ top)
                 (- w 2 (length prefix)))
    (values 3 w)))

;;; ---- the status row ----

(defmethod face ((kind (eql :tray)) native)
  (format nil "[~A]" (text-of (or (prop native :tooltip) (prop native :icon)))))

(defmethod place ((kind (eql :tray)) backend native x y width)
  (let ((menu (find :menu (child-natives backend native) :key #'kind-of)))
    (when (and menu (state menu :open))
      (push (list menu (+ x width) y :above) (frame-popups *frame*))))
  (hug backend native x y width))

(defun trays (backend)
  (remove-if-not (lambda (native)
                   (and (eq (kind-of native) :tray) (not (hidden-p backend native))))
                 (child-natives backend (native backend 0))))

(defun place-trays (backend)
  "The trays on the status row, right-aligned, in tree order."
  (let* ((trays (trays backend))
         (faces (mapcar (lambda (tray) (face :tray tray)) trays))
         (total (+ (reduce #'+ faces :key #'cells) (max 0 (1- (length trays)))))
         (column (max 0 (- (frame-cols *frame*) total)))
         (row (1- (frame-rows *frame*))))
    (place-hint backend (1- column))
    (loop for tray in trays
          for face in faces
          do (place-node backend tray column row (cells face))
             (incf column (1+ (cells face))))))

;;; ---- the window and the frame ----

(defun place-window (backend window)
  (let* ((frame *frame*)
         (cols (frame-cols frame))
         (rows (frame-rows frame))
         (children (child-natives backend window))
         (bar (find-if (lambda (child)
                         (and (eq (window-part (kind-of child)) :bar)
                              (not (hidden-p backend child))))
                       children))
         (windows (windows backend))
         (*owner* (native-handle window)))
    (setf (frame-content-top frame) (if bar 2 1)
          (frame-content-rows frame) (max 0 (- rows (frame-content-top frame) 1)))
    (let ((hit (make-hit :handle (native-handle window) :layer :screen
                         :x 0 :y 0 :w cols :h rows :owner *owner*)))
      (push hit (frame-hits frame))
      (setf (gethash (native-handle window) (frame-rects frame)) hit))
    (emit-text 0 0 (text-of (prop window :title)) (tp:make-style :bold t) cols)
    (when (rest windows)
      (let ((counter (format nil "~D/~D" (1+ (position window windows)) (length windows))))
        (emit-text (max 0 (- cols (length counter))) 0 counter nil cols)))
    (when bar
      (place-node backend bar 0 1 cols))
    (let ((*layer* :content)
          (top (frame-content-top frame)))
      (setf (frame-content-height frame) (flow backend children 0 top cols))
      ;; the content reaches as far down as what floats over it
      (setf (frame-content-height frame)
            (max (frame-content-height frame) (- (place-floats backend window) top))))
    (let ((ranks (scene-ranks (scene backend))))
      ;; the surfaces over the window, the highest rank last: it is drawn on top
      (dolist (child (stable-sort
                      (remove-if-not (lambda (child)
                                       (and (eq (window-part (kind-of child)) :overlay)
                                            (assoc (native-handle child) ranks)))
                                     children)
                      #'< :key (lambda (child) (cdr (assoc (native-handle child) ranks)))))
        (let ((*owner* (native-handle child)))
          (place-node backend child 0 0 cols))))
    (dolist (child children)
      ;; a context menu: at the cell it was opened at
      (when (and (eq (kind-of child) :menu) (state child :open))
        (destructuring-bind (x y) (state child :at '(0 1))
          (push (list child x y :below) (frame-popups frame)))))))

(defun lay-out (backend)
  "A new FRAME of the screen of BACKEND."
  (let* ((scene (scene backend))
         (window (and (scene-window scene) (native backend (scene-window scene))))
         (frame (make-frame :cols (b-cols backend) :rows (b-rows backend)
                            :window window))
         (*frame* frame)
         (*layer* :screen)
         (*owner* nil)
         (*clips* '())
         (*drawing* backend))
    (when window
      (place-window backend window))
    (place-trays backend)
    ;; a popup may open another (a nested menu): until none is left
    (loop while (frame-popups frame)
          do (destructuring-bind (menu x y direction) (pop (frame-popups frame))
               (place-popup backend menu x y direction)))
    (setf (frame-ops frame) (nreverse (frame-ops frame)))
    frame))

(defun report-facts (backend facts)
  "FACTS, ((name . value) ...), are the sizes on the display now: the run is told
what changed, and that a size is no more."
  (let ((before (b-facts backend))
        (run (b-run backend)))
    (unless (equal facts before)
      (setf (b-facts backend) facts)
      (loop for (name) in before
            unless (assoc name facts :test #'equal)
              do (tell-fact run name nil))
      (loop for (name . value) in facts
            do (tell-fact run name value)))))

(defun frame (backend)
  "The laid-out screen of BACKEND as it is now."
  (or (b-frame backend)
      (let ((frame (lay-out backend)))
        (when (b-reveal backend)
          ;; a pane that moves moves all below it: one at a time
          (loop repeat 8
                while (reveal-in-panes backend frame)
                do (setf frame (lay-out backend))))
        (setf (b-frame backend) frame)
        (reveal-focus backend frame)
        ;; a capture is no display
        (unless *mask-length*
          (report-facts backend (frame-facts frame)))
        frame)))

;;; ---- scrolling ----

(defun scroll-limit (frame)
  (max 0 (- (frame-content-height frame) (frame-content-rows frame))))

(defun scroll (backend frame)
  "The rows the content of FRAME's window is scrolled by, within its limits."
  (let ((window (frame-window frame)))
    (if window
        (max 0 (min (scroll-limit frame)
                    (or (cdr (assoc (native-handle window) (b-scrolls backend))) 0)))
        0)))

(defun (setf scroll) (rows backend frame)
  (let ((window (frame-window frame)))
    (when window
      (setf (b-scrolls backend)
            (acons (native-handle window) (max 0 (min (scroll-limit frame) rows))
                   (remove (native-handle window) (b-scrolls backend) :key #'car)))))
  rows)

(defun reveal-hit (backend frame room)
  "The HIT to bring into view in ROOM rows: the focused node; of a list that is
open or has more rows the row its cursor is on."
  (let* ((native (and (b-focus backend) (native backend (b-focus backend))))
         (hit (and native (gethash (native-handle native) (frame-rects frame))))
         (row (and hit
                   (or (> (hit-h hit) room) (listing-p backend native))
                   (cursor-row backend native))))
    (cond (row (or (gethash (native-handle row) (frame-rects frame)) hit))
          ((and hit (> (hit-h hit) room) (eq (kind-of native) :table))
           (or (find-if (lambda (part)
                          (and (eql (hit-handle part) (native-handle native))
                               (equal (hit-tag part)
                                      (list :row (row-index backend native)))))
                        (frame-hits frame))
               hit))
          (t hit))))

(defun least-move (first height rows)
  "How far a view of ROWS rows moves so that HEIGHT rows from FIRST are in it."
  (let ((height (max 1 (min height rows))))
    (cond ((< first 0) first)
          ((> (+ first height) rows) (- (+ first height) rows))
          (t 0))))

(defun move-pane (native delta)
  "The scroll pane NATIVE shows what is DELTA rows further -> true when it moved."
  (let* ((limit (or (third (state native :view)) 0))
         (before (state native :offset 0))
         (offset (clamp (+ before delta) 0 limit)))
    (setf (state native :offset) offset)
    (/= offset before)))

(defun reveal-in-panes (backend frame)
  "Move the innermost scroll pane around the focus that hides it -> true when one
moved."
  (let ((focus (and (b-focus backend) (native backend (b-focus backend)))))
    (when focus
      (dolist (pane (ancestors backend focus))
        (when (and (eq (kind-of pane) :scroll) (state pane :view))
          (destructuring-bind (top rows limit) (state pane :view)
            (declare (ignore limit))
            (let ((hit (reveal-hit backend frame rows)))
              (when (and hit
                         (move-pane pane (least-move (- (hit-y hit) top) (hit-h hit) rows)))
                (return t)))))))))

(defun reveal-focus (backend frame)
  "A focus action moved the focus: scroll it into view by the smallest move."
  (when (b-reveal backend)
    (setf (b-reveal backend) nil)
    (let* ((rows (frame-content-rows frame))
           (hit (reveal-hit backend frame rows)))
      (when (and hit (eq (hit-layer hit) :content))
        (let ((scroll (scroll backend frame)))
          (setf (scroll backend frame)
                (+ scroll
                   (least-move (- (hit-y hit) (frame-content-top frame) scroll)
                               (hit-h hit) rows))))))))

;;; ---- reading the frame ----

(defun hit-rect (backend frame hit)
  "HIT's rectangle on the screen (X Y W H), not clipped."
  (list (hit-x hit)
        (if (eq (hit-layer hit) :content)
            (- (hit-y hit) (scroll backend frame))
            (hit-y hit))
        (hit-w hit) (hit-h hit)))

(defun screen-rect (backend native)
  "NATIVE's rectangle on the screen, or NIL when it has no place now."
  (let* ((frame (frame backend))
         (hit (gethash (native-handle native) (frame-rects frame))))
    (and hit (hit-rect backend frame hit))))

(defun visible-rows (backend frame hit)
  "The screen rows of HIT that are on screen -> first row, end row (exclusive)."
  (destructuring-bind (x y w h) (hit-rect backend frame hit)
    (declare (ignore x w))
    (let* ((content (eq (hit-layer hit) :content))
           (top (if content (frame-content-top frame) 0))
           (first (max y top))
           (end (min (+ y h) (if content
                                 (+ top (frame-content-rows frame))
                                 (frame-rows frame)))))
      (loop for (clip-top . clip-rows) in (hit-clips hit)
            for clip-first = (- clip-top (- (hit-y hit) y))
            do (setf first (max first clip-first)
                     end (min end (+ clip-first clip-rows))))
      (values first end))))

(defun hit-at (backend x y)
  "What a press at cell X, Y names: the last placed HIT that holds it and is
on screen there; under a modal surface only that surface's own. Or NIL."
  (let* ((frame (frame backend))
         (scene (scene backend)))
    (find-if (lambda (hit)
               (and (or (not (scene-modal scene))
                        (eql (hit-owner hit) (scene-top scene)))
                    (<= (hit-x hit) x (+ (hit-x hit) (hit-w hit) -1))
                    (multiple-value-bind (first end) (visible-rows backend frame hit)
                      (and (<= first y) (< y end)))))
             (frame-hits frame))))

(defun draw-screen (backend canvas)
  "Draw the screen on CANVAS; a canvas of another size is the new size."
  (unless (and (= (tui:canvas-cols canvas) (b-cols backend))
               (= (tui:canvas-rows canvas) (b-rows backend)))
    (setf (b-cols backend) (tui:canvas-cols canvas)
          (b-rows backend) (tui:canvas-rows canvas))
    (invalidate backend))
  (let* ((frame (frame backend))
         (top (frame-content-top frame))
         (content (and (plusp (frame-content-rows frame))
                       (tui:sub-canvas canvas 0 top (frame-cols frame)
                                       (frame-content-rows frame))))
         (dy (- (+ top (scroll backend frame))))
         (*drawing* backend))
    (tui:fill-rect canvas 0 0 (frame-cols frame) (frame-rows frame))
    (loop for (layer . function) in (frame-ops frame)
          when function
            do (if (eq layer :content)
                   (when content (funcall function content dy))
                   (funcall function canvas 0)))
    canvas))

(defun screen-lines (backend)
  "The screen as text: one string per row, trailing blanks trimmed."
  (let ((canvas (tui:make-canvas (b-cols backend) (b-rows backend))))
    (draw-screen backend canvas)
    (mapcar (lambda (line) (string-right-trim " " line)) (tui:canvas-lines canvas))))

(defun call-with-capture-layout (backend thunk)
  "Call THUNK with BACKEND's screen laid out and drawn as an agent may see it."
  (let ((shown (frame backend))
        (*mask-length* +captured-marks+))
    (setf (b-frame backend) nil)
    (unwind-protect (funcall thunk)
      (setf (b-frame backend) shown))))
