(in-package #:ui-backend-tui)

;;; Rows, the cursor and the selection of a listbox, a tree, a combobox and a
;;; table: what the layout draws and the gestures (src/gestures.lisp) move.
;;;
;;; A row is known by its index among the rows that are shown. The cursor is
;;; the view's: a table keeps its index (:ROW), the others the handle of the
;;; row (:CURSOR), so it stays on its row when the program changes the window.
;;; The cursor is not the selection, and neither is the focus: the node that
;;; has the rows keeps that.

(defun row-list-p (native)
  "True of a node whose rows are nodes."
  (member (kind-of native) '(:listbox :tree :combobox)))

(defun branch-p (backend native)
  "True when the tree item NATIVE has children, or may have (lazy)."
  (or (child-natives backend native)
      (not (eql (held native :total) 0))))

(defun rows-of (backend native)
  "The rows NATIVE shows, in order: of a tree also those of its open items."
  (loop for row in (child-natives backend native)
        unless (hidden-p backend row)
          collect row
          and when (and (eq (kind-of row) :tree-item) (held row :expanded))
                append (rows-of backend row)))

(defun row-count (backend native)
  (if (row-list-p native)
      (length (rows-of backend native))
      (length (held native :rows))))

(defun row-key (backend native row)
  "The selection key of the node ROW of NATIVE: its key, in a tree its key path
from the tree."
  (let ((run (b-run backend)))
    (if (eq (kind-of native) :tree)
        (nthcdr (length (key-path backend run (native-handle native)))
                (key-path backend run (native-handle row)))
        (ui:ui-handle-key run (native-handle row)))))

(defun row-keys (backend native)
  "The selection keys of the rows NATIVE shows, in order."
  (if (row-list-p native)
      (mapcar (lambda (row) (row-key backend native row)) (rows-of backend native))
      (mapcar #'car (held native :rows))))

(defun chosen-keys (native)
  "The selection keys of NATIVE that are chosen."
  (if (eq (kind-of native) :combobox)
      (and (held native :value) (list (held native :value)))
      (held native :selected)))

(defun collection-of (backend row)
  "The listbox, the tree or the combobox that the node ROW is a row of, or NIL."
  (find-if #'row-list-p (ancestors backend row)))

;;; ---- the cursor ----

(defun take-wanted (backend native)
  "A move past the edge of a window asked for more rows (ASK-WINDOW): the cursor
goes to the row it was moving to, once that is mounted."
  (destructuring-bind (&optional handle . index) (state native :wanted)
    (let* ((parent (and handle (native backend handle)))
           (at (and parent (- index (or (held parent :offset) 0))))
           (row (and at (>= at 0) (nth at (child-natives backend parent)))))
      (when row
        (setf (state native :cursor) (native-handle row)
              (state native :wanted) nil)))))

(defun row-index (backend native)
  "The index of the cursor among the rows NATIVE shows: where it was put, else the
first chosen row (of a secret list that would tell the choice: the first row)."
  (cond ((not (row-list-p native))
         (clamp (state native :row 0) 0 (max 0 (1- (row-count backend native)))))
        (t
         (take-wanted backend native)
         (or (position (state native :cursor) (rows-of backend native) :key #'native-handle)
             (and (not (ui:ui-node-secrecy (b-run backend) (native-handle native)))
                  (chosen-keys native)
                  (position-if (lambda (key) (member key (chosen-keys native) :test #'equal))
                               (row-keys backend native)))
             0))))

(defun cursor-row (backend native)
  "The node of the row the cursor of NATIVE is on, or NIL."
  (and (row-list-p native)
       (nth (row-index backend native) (rows-of backend native))))

(defun move-cursor (backend native index)
  "The cursor of NATIVE goes to the row at INDEX, and into view."
  (if (row-list-p native)
      (let ((row (nth index (rows-of backend native))))
        (when row
          (setf (state native :cursor) (native-handle row)
                (state native :wanted) nil)))
      (setf (state native :row) index))
  (setf (b-reveal backend) t))

(defun listing-p (backend native)
  "True while the list of the combobox NATIVE is open."
  (and (state native :list) (focused-p backend native)))
