(in-package #:ui-backend-tui)

;;; ui-layout's CONSTRAINED container (#7; the system ui-backend-tui/layout).
;;;
;;; A layout is solved in logical pixels, a cell being +CELL-WIDTH+ by
;;; +CELL-HEIGHT+. A rational answer goes to cells by its edges, not its sizes: each
;;; edge to the nearest one, a half up. Children that share an edge share it on the
;;; screen too, so they neither overlap nor leave a gap, and one whose size is a
;;; number of cells keeps that size wherever it is.
;;;
;;; The sizes of the contents are measured as in a capture, where a secret text is a
;;; fixed number of marks: they are told as view facts, and they move neighbours.

(pushnew '(ui-layout:constrained . :constrained) *extra-kinds* :test #'equal)

(defun cell-edge (pixels cell)
  "The cell of the edge at PIXELS, in cells of CELL pixels: the nearest, a half up."
  (values (floor (+ (/ (rational pixels) cell) 1/2))))

(defun cell-span (start size cell)
  "-> the first cell of SIZE pixels from START, and the number of cells."
  (let ((first (cell-edge start cell)))
    (values first (- (cell-edge (+ start size) cell) first))))

;;; ---- the sizes of the contents ----

(defconstant +any-width+ 100000
  "A row wide enough for every text: a kind that wants all of it has no width of its
own.")

(defun least-width (backend native)
  "The fewest cells NATIVE is of use in: what cannot wrap whole, of a text its
longest word, of a field its label and some cells to type in, of a container the
widest of its children."
  (case (kind-of native)
    (:text (longest-word (text-of (prop native :string))))
    ((:text-input :number-input :date-input) (+ (cells (field-prefix native)) 8))
    (t (let ((face (full-face native)))
         (if face
             (max 1 (cells face))
             (loop for child in (child-natives backend native)
                   when (flows-p backend child)
                     maximize (least-width backend child) into least
                   finally (return (max 1 (or least 1)))))))))

(defun longest-word (string)
  (loop with longest = 1
        for start = 0 then (1+ end)
        for end = (position-if (lambda (character) (member character '(#\Space #\Newline #\Tab)))
                               string :start start)
        do (setf longest (max longest (tui:text-width string :start start :end end)))
        while end
        finally (return longest)))

(defun content-widths (backend native)
  "The widths of the child NATIVE as content sizes. A field takes the width it is
given: what is typed in it moves nothing."
  (if (flows-p backend native)
      (let ((least (least-width backend native))
            (natural (if (member (kind-of native) '(:text-input :number-input :date-input))
                         +any-width+
                         (wanted-width backend native +any-width+))))
        (if (< natural +any-width+)
            (list :natural-width (* natural +cell-width+)
                  :min-width (* (min least natural) +cell-width+))
            (list :min-width (* least +cell-width+))))
      '(:natural-width 0)))

(defun content-height (backend native cols)
  "The height of the child NATIVE in COLS cells, in pixels."
  (if (and (plusp cols) (flows-p backend native))
      (* +cell-height+ (measure (lambda ()
                                  (let ((*given* nil))
                                    (place-node backend native 0 0 cols)))))
      0))

;;; ---- solving ----

(defstruct solving
  "A layout-session and what it was last asked."
  session asked feasible)

(defun update-solving (solving)
  (setf (solving-feasible solving) t)
  (handler-bind ((ui-layout:layout-infeasible
                   (lambda (condition)
                     (setf (solving-feasible solving) nil)
                     (invoke-restart (find-restart 'continue condition)))))
    (ui-layout:update-layout (solving-session solving))))

(defun solve-once (solving constraints keys width height content)
  "-> the rectangles of the last layout that could hold."
  (let ((asked (list constraints keys content width height))
        (before (solving-asked solving)))
    (unless (equal asked before)
      (setf (solving-asked solving) nil)
      (if (and before (equal (subseq asked 0 3) (subseq before 0 3)))
          (ui-layout:layout-resize (solving-session solving) width height)
          (let ((layout (ui-layout:make-layout :children keys :constraints constraints
                                               :width width :height height :content content)))
            (if (solving-session solving)
                (ui-layout:layout-session-follow (solving-session solving) layout)
                (setf (solving-session solving) (ui-layout:make-layout-session layout)))))
      (update-solving solving)
      (setf (solving-asked solving) asked))
    (ui-layout:layout-session-rectangles (solving-session solving))))

(defun solve-contents (backend solving constraints keyed width height widths)
  "Solve with the contents as high as they are at the widths they get. KEYED: ((key .
child) ...); WIDTHS: their CONTENT-WIDTHS. -> the rectangles, the content sizes."
  (let ((keys (mapcar #'car keyed))
        (heights (mapcar (constantly 0) keyed))
        (rectangles '())
        (content '()))
    (flet ((solve ()
             (setf content (loop for key in keys
                                 for sizes in widths
                                 for pixels in heights
                                 collect (list* key :natural-height pixels sizes))
                   rectangles (solve-once solving constraints keys width height content))))
      ;; begin where the last solve ended: then most frames ask nothing new
      (let ((last (third (solving-asked solving))))
        (setf heights (loop for key in keys
                            collect (getf (cdr (assoc key last :test #'equal)) :natural-height 0))))
      (solve)
      ;; a constraint may tie a width to a height, so a height can change a width
      (loop repeat 3
            for now = (loop for (key . child) in keyed
                            for rectangle = (cdr (assoc key rectangles :test #'equal))
                            collect (if rectangle
                                        (content-height backend child
                                                        (nth-value 1 (cell-span (first rectangle)
                                                                                (third rectangle)
                                                                                +cell-width+)))
                                        0))
            until (equal now heights)
            do (setf heights now)
               (solve)))
    (values rectangles content)))

;;; ---- the container ----

(defstruct box
  "What a container keeps between frames."
  (natural (make-solving))     ; as high as its contents: how many rows it needs
  (placed (make-solving))      ; at its size
  (bounds nil)                 ; (keys . INSIDE-CONSTRAINTS)
  (warned nil))                ; true once it is logged that no layout can hold

(defun inside-constraints (box keys)
  "Wishes that KEYS lie inside the container: with no height given, constraints from
the bottom would else be met above the top."
  (cdr (if (and (box-bounds box) (equal keys (car (box-bounds box))))
           (box-bounds box)
           (setf (box-bounds box)
                 (cons keys
                       (flet ((wish (form)
                                (list :constraint (make-symbol "INSIDE") form :strength :strong)))
                         (loop for key in keys
                               collect (wish `(>= (ui-layout:top ,key) 0))
                               collect (wish `(<= (ui-layout:bottom ,key)
                                                  (ui-layout:height :self))))))))))

(defun natural-rows (backend box constraints keyed width widths)
  "The rows the contents need in WIDTH pixels."
  (let ((solving (box-natural box)))
    (solve-contents backend solving
                    (append constraints (inside-constraints box (mapcar #'car keyed)))
                    keyed width :natural widths)
    ;; no size while no layout has held
    (ceiling (or (second (ui-layout:layout-session-size (solving-session solving))) 0)
             +cell-height+)))

(defun rows-left (backend native y)
  "The rows from Y to the end of the window, less what comes after NATIVE; 0 when
NATIVE is not the container that fills its window."
  (let* ((parent (parent-native backend native))
         (flowing (remove-if-not (lambda (child) (flows-p backend child))
                                 (child-natives backend parent))))
    (if (and (eq (kind-of parent) :window)
             (eq native (find :constrained flowing :key #'kind-of)))
        (- (+ (frame-content-top *frame*) (frame-content-rows *frame*))
           y
           (loop for after in (rest (member native flowing))
                 sum (measure (lambda ()
                                (place-node backend after 0 0 (frame-cols *frame*))))))
        0)))

(defun warn-once (backend box native)
  "Log the report of a layout that cannot hold, once until one holds again."
  (cond ((solving-feasible (box-placed box)) (setf (box-warned box) nil))
        ((or (box-warned box) *mask-length*))
        (t (setf (box-warned box) t)
           (log-protocol:warn (ui-layout:layout-report-text
                               (ui-layout:layout-session-report
                                (solving-session (box-placed box))))
                              :container (key-path backend (b-run backend) (native-handle native))))))

(defun note-facts (backend native keyed width height content)
  (let ((path (key-path backend (b-run backend) (native-handle native))))
    (flet ((fact (path what value)
             (push (cons (ui-layout:layout-fact-name path what) value) (frame-facts *frame*))))
      (fact path :width width)
      (fact path :height height)
      (loop for (key) in keyed
            for (nil . sizes) in content
            do (loop for (what value) on sizes by #'cddr
                     do (fact (append path (list key)) what value))))))

(defun place-solved (backend keyed rectangles x y)
  "Place the children at their RECTANGLES, cut at them."
  (loop for (key left top width height) in rectangles
        for child = (cdr (assoc key keyed :test #'equal))
        do (multiple-value-bind (column cols) (cell-span left width +cell-width+)
             (multiple-value-bind (row rows) (cell-span top height +cell-height+)
               (when (and (plusp cols) (plusp rows) (flows-p backend child))
                 (let ((*given* (cons child rows))
                       (*clips* (cons (cons (+ y row) rows) *clips*)))
                   (place-node backend child (+ x column) (+ y row) cols))
                 (let ((hit (gethash (native-handle child) (frame-rects *frame*))))
                   (setf (hit-w hit) cols
                         (hit-h hit) rows)))))))

(defmethod place ((kind (eql :constrained)) backend native x y width)
  ;; HELD: the constraints of a secret container are the program's, not its text
  (let* ((box (or (state native :box) (setf (state native :box) (make-box))))
         (constraints (held native :constraints))
         (keyed (loop for child in (child-natives backend native)
                      collect (cons (ui:ui-handle-key (b-run backend) (native-handle child))
                                    child)))
         (pixels (* width +cell-width+))
         (widths '())
         (given (given-rows native)))
    (flet ((as-captured (thunk)
             (let ((*mask-length* +captured-marks+))
               (funcall thunk))))
      (as-captured
       (lambda ()
         (setf widths (loop for (nil . child) in keyed
                            collect (content-widths backend child)))))
      (let ((rows (or given
                      (as-captured
                       (lambda ()
                         (let ((natural (natural-rows backend box constraints keyed pixels widths)))
                           (if (frame-measured *frame*)
                               natural
                               (max natural (rows-left backend native y)))))))))
        (unless (frame-measured *frame*)
          (multiple-value-bind (rectangles content)
              (as-captured
               (lambda ()
                 (solve-contents backend (box-placed box) constraints keyed
                                 pixels (* rows +cell-height+) widths)))
            (note-facts backend native keyed pixels (* rows +cell-height+) content)
            (warn-once backend box native)
            (if (or rectangles (null keyed))
                (place-solved backend keyed rectangles x y)
                ;; no layout has held yet
                (setf rows (max rows (place :stack backend native x y width))))))
        rows))))
