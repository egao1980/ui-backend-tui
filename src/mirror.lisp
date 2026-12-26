(in-package #:ui-backend-tui)

;;; The native mirror: what the reconciler's ops built, as data.
;;;
;;; One NATIVE per handle. PROPS is kept as the headless backend keeps it (a
;;; copy at create; a set replaces the cell or appends one; a user's change is
;;; echoed into a cell that exists), so UI-TUI-SNAPSHOT equals the headless
;;; UI-SNAPSHOT by construction. KIND is the class name as a keyword: the fact
;;; (:node H KIND) and the dispatch key of PLACE (src/layout.lisp). STATE is
;;; what only a terminal has: the field's text widget, the table's and the
;;; alert's cursors, a menu's open popup.

(defstruct (native (:constructor make-native (handle class kind props)))
  handle class kind props (children '()) (parent nil) (state '()))

(defmethod initialize-instance :after ((backend ui-tui-backend) &key)
  (setf (gethash 0 (b-natives backend)) (make-native 0 nil :app '())))

(defun native (backend handle)
  "The NATIVE of HANDLE, or NIL."
  (values (gethash handle (b-natives backend))))

(defun prop (native name &optional default)
  "The value of prop NAME of NATIVE; DEFAULT when it has no such cell. While a
screen is laid out, as it may be drawn: marks for a secret (src/secrets.lisp)."
  (let* ((cell (assoc name (native-props native)))
         (value (if cell (cdr cell) default)))
    (if *drawing* (drawn native name value) value)))

(defun held (native name)
  "The value of prop NAME of NATIVE itself, also while a screen is laid out: for
a secret one only SHOWN may go to the screen."
  (let ((*drawing* nil))
    (prop native name)))

(defun take-prop (native name value)
  "Echo: NATIVE's cell NAME takes VALUE, when it has that cell."
  (let ((cell (assoc name (native-props native))))
    (when cell (setf (cdr cell) value))))

(defun state (native name &optional default)
  (getf (native-state native) name default))

(defun (setf state) (value native name)
  (setf (getf (native-state native) name) value))

(defun kind-of (native)
  (native-kind native))

(defun child-natives (backend native)
  "The mounted children of NATIVE, in order."
  (loop for handle in (native-children native)
        for child = (native backend handle)
        when child collect child))

(defun parent-native (backend native)
  (and (native-parent native) (native backend (native-parent native))))

(defun ancestor-of-kind (backend native kind)
  "The nearest ancestor of NATIVE of KIND, or NIL."
  (loop for parent = (parent-native backend native) then (parent-native backend parent)
        while parent
        when (eq (kind-of parent) kind) return parent))

(defun key-path (backend run handle)
  "The key path of HANDLE: the keys from its root down to it; NIL for the app."
  (let ((path '()))
    (loop for native = (native backend handle) then (parent-native backend native)
          while (and native (not (eql (native-handle native) 0)))
          do (push (ui:ui-handle-key run (native-handle native)) path))
    path))

(defun map-tree (function backend &optional (root (native backend 0)))
  "Call FUNCTION on each native under ROOT (not ROOT itself), depth first."
  (dolist (child (child-natives backend root))
    (funcall function child)
    (map-tree function backend child)))

(defun invalidate (backend)
  "The mirror or the native state changed: judge and lay out again when asked."
  (setf (b-scene backend) nil
        (b-frame backend) nil))

(defun text-of (value)
  "VALUE as a field shows it: a string; NIL is the empty string."
  (cond ((null value) "")
        ((stringp value) value)
        (t (princ-to-string value))))

;;; ---- the text widget of a field ----

(defun widget (native)
  "The TW:TEXT-INPUT that holds the text of NATIVE (a field, a textarea, a
file chooser), made at its first use from the prop the text starts as."
  (or (state native :widget)
      (setf (state native :widget)
            (make-instance 'tw:text-input
                           :prompt ""
                           :placeholder (text-of (held native :placeholder))
                           :value (text-of (held native (if (eq (kind-of native) :file-chooser)
                                                            :directory
                                                            :value)))))))

(defun widget-text (native)
  (tw:text-input-value (widget native)))

(defun show-text (native value)
  "NATIVE's widget shows VALUE. The value it already shows changes nothing
(the cursor stays)."
  (let ((text (text-of value)))
    (unless (string= text (widget-text native))
      (setf (tw:text-input-value (widget native)) text))))

;;; ---- the reconciler's ops ----

(defmethod ui:backend-create ((backend ui-tui-backend) handle node props)
  (let ((class (class-name (class-of node))))
    (setf (gethash handle (b-natives backend))
          (make-native handle class (intern (symbol-name class) :keyword)
                       (copy-alist props))))
  (invalidate backend)
  handle)

(defmethod ui:backend-set ((backend ui-tui-backend) handle prop value node)
  (declare (ignore node))
  (let ((native (native backend handle)))
    (when native
      (let ((cell (assoc prop (native-props native))))
        (if cell
            (setf (cdr cell) value)
            (setf (native-props native)
                  (append (native-props native) (list (cons prop value))))))
      (when (state native :widget)
        ;; the widget shows what the props say
        (when (eq prop :value)
          (show-text native value))
        (when (eq prop :placeholder)
          (setf (tw:text-input-placeholder (widget native)) (text-of value))))
      (invalidate backend)))
  nil)

(defmethod ui:backend-insert ((backend ui-tui-backend) parent handle index)
  (let ((entry (native backend parent))
        (child (native backend handle)))
    (when (and entry child)
      (let* ((children (remove handle (native-children entry)))
             (at (min index (length children))))
        (setf (native-children entry)
              (append (subseq children 0 at) (list handle) (nthcdr at children))
              (native-parent child) parent))
      (invalidate backend)))
  nil)

(defmethod ui:backend-remove ((backend ui-tui-backend) parent handle)
  (let ((entry (native backend parent))
        (child (native backend handle)))
    (when entry
      (setf (native-children entry) (remove handle (native-children entry))))
    (when (and child (eql (native-parent child) parent))
      (setf (native-parent child) nil))
    (invalidate backend))
  nil)

(defmethod ui:backend-destroy ((backend ui-tui-backend) handle)
  (labels ((forget (h)
             (let ((entry (native backend h)))
               (when entry
                 (mapc #'forget (native-children entry))
                 (remhash h (b-natives backend))))))
    (unless (eql handle 0)
      (forget handle)
      (setf (b-scrolls backend) (remove handle (b-scrolls backend) :key #'car))))
  (invalidate backend)
  nil)

(defmethod ui:backend-commit ((backend ui-tui-backend))
  (invalidate backend)
  nil)

;;; ---- reading it back ----

(defun snapshot (backend run)
  "The mirror in the shape of the headless UI-SNAPSHOT."
  (labels ((snap (native)
             (list (native-class native)
                   (ui:ui-handle-key run (native-handle native))
                   (copy-alist (native-props native))
                   (mapcar #'snap (child-natives backend native)))))
    (mapcar #'snap (child-natives backend (native backend 0)))))

(defun form-fields (backend form)
  "The field plist of the input descendants of FORM, in tree order: what a
submit sends (the same plist the headless backend builds)."
  (let ((fields '()))
    (map-tree (lambda (native)
                (let ((class (native-class native)))
                  (when (and (find-class class nil)
                             (subtypep class 'canvas:input-component))
                    (let ((key (intern (string-upcase (prop native :name)) :keyword))
                          (value (or (prop native :value) "")))
                      (if (subtypep class 'canvas:checkbox)
                          (when (prop native :checked)
                            (push key fields)
                            (push value fields))
                          (progn (push key fields)
                                 (push value fields)))))))
              backend form)
    (nreverse fields)))

;;; ---- what the backend can show ----

(defparameter +kinds+
  '(:window :text :button :submit-button :checkbox :text-input :number-input
    :date-input :textarea :select-input :details :card :fieldset :form :stack
    :grid :tabs :table :kv-list :badge :code-block :menu-bar :menu :menu-item
    :menu-separator :dialog :alert :file-chooser :tray)
  "The kinds with a terminal form (brief: the mapping table).")

(defmethod ui:backend-supports-p ((backend ui-tui-backend) class)
  (let ((name (if (symbolp class) class (class-name class))))
    (and (member (symbol-package name)
                 (list (find-package '#:ui-protocol) (find-package '#:canvas-protocol)))
         (find-class name nil)
         (member (intern (symbol-name name) :keyword) +kinds+)
         t)))

(defmethod ui:backend-capabilities ((backend ui-tui-backend))
  (list :multiple-windows t :tray t :capture :text))
