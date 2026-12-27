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

(defun set-prop (native name value)
  "NATIVE's cell NAME takes VALUE; a cell it has not is made."
  (let ((cell (assoc name (native-props native))))
    (if cell
        (setf (cdr cell) value)
        (setf (native-props native)
              (append (native-props native) (list (cons name value)))))
    value))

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

(defun ancestors (backend native)
  "The natives above NATIVE, the nearest first."
  (loop for parent = (parent-native backend native) then (parent-native backend parent)
        while parent collect parent))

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
          do (push (node-key run (native-handle native)) path))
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

(defun clamp (value low high)
  (max low (min high value)))

(defun text-of (value)
  "VALUE as a field shows it: a string; NIL is the empty string."
  (cond ((null value) "")
        ((stringp value) value)
        (t (princ-to-string value))))

;;; ---- the text widget of a field ----

(defun widget (native)
  "The TW:TEXT-INPUT that holds the text of NATIVE (a field, a textarea, a
file chooser), made at its first use from the prop the text starts as. That
of a combobox starts empty: SHOW-CHOICE fills it."
  (or (state native :widget)
      (setf (state native :widget)
            (make-instance 'tw:text-input
                           :prompt ""
                           :placeholder (text-of (held native :placeholder))
                           :value (case (kind-of native)
                                    (:combobox "")
                                    (:file-chooser (text-of (held native :directory)))
                                    (t (text-of (held native :value))))))))

(defun widget-text (native)
  (tw:text-input-value (widget native)))

(defun show-text (native value)
  "NATIVE's widget shows VALUE. The value it already shows changes nothing. In
another text the caret stays between the characters it was between, when the text
changed on one side of it only; else at its index, or at the end when it was
there or the text is too short. The undo steps are gone."
  (let ((text (text-of value))
        (widget (widget native))
        (before (widget-text native)))
    (unless (string= text before)
      (let* ((length (length text))
             (grown (- length (length before)))
             (head (or (mismatch before text) (length before)))
             (tail (or (mismatch before text :from-end t) 0)))
        (flet ((place (index)
                 (cond ((= index (length before)) length)
                       ((<= index head) (min index length))
                       ((>= index tail) (max head (+ index grown)))
                       (t (min index length)))))
          (multiple-value-bind (anchor caret) (tw:text-input-selection widget)
            (setf (tw:text-input-value widget) text)
            (tw:text-input-select widget (place anchor) (place caret))))))))

;;; ---- what the view owns, and the field of a combobox ----

(defun reported-prop (native event)
  "The prop that EVENT of NATIVE reports, or NIL."
  (second (assoc event (ui:ui-reported-props (native-class native)))))

(defun start-owned (native)
  "A view-owned prop (its :INITIAL-P is given) starts at that value -> true when
NATIVE has one."
  (let ((owned nil))
    (loop for (nil prop initial) in (ui:ui-reported-props (native-class native))
          for cell = (assoc initial (native-props native))
          when cell
            do (set-prop native prop (cdr cell))
               (setf owned t))
    owned))

(defun restore-owned (backend native)
  "NATIVE was mounted just now: the display's restoration record, when it has
its path, wins over the initial value."
  (let* ((run (b-run backend))
         (path (and run (key-path backend run (native-handle native)))))
    (when path
      (loop for (prop value) on (restored-state run native path) by #'cddr
            unless (eq value :redacted)
              do (set-prop native prop value)))))

(defun show-choice (backend native)
  "The field of the combobox NATIVE follows its props: a new :TEXT is shown, else
a new :VALUE by the label of its option (by the value itself with no such option
mounted). What did not change leaves the text that was typed."
  (let* ((value (held native :value))
         (text (text-of (held native :text)))
         (last (state native :shown))
         (option (and value
                      (find value (child-natives backend native)
                            :key (lambda (child)
                                   (node-key (b-run backend) (native-handle child)))
                            :test #'equal)))
         (label (cond ((null value) "")
                      ;; the option may be filtered away while a person types
                      ((and last (equal value (second last))) (third last))
                      (option (text-of (held option :label)))
                      (t (text-of value))))
         (new-text (not (equal text (first last)))))
    (setf (state native :shown) (list text value label))
    (cond ((and new-text (string/= text "")) (show-text native text))
          ((or new-text (not (equal value (second last)))) (show-text native label)))))

;;; ---- the reconciler's ops ----

(defun mount (backend handle class props)
  "The node HANDLE, an instance of CLASS with PROPS as they are told, is mounted."
  (let ((native (make-native handle class (class-kind class) (copy-alist props))))
    (setf (gethash handle (b-natives backend)) native)
    (when (start-owned native)
      (push handle (b-fresh backend))))
  (invalidate backend)
  handle)

(defmethod ui:backend-create ((backend ui-tui-backend) handle node props)
  (mount backend handle (class-name (class-of node)) props))

(defun ask-anew (native &optional (prop :text))
  "An alert NATIVE was answered, or its PROP changed: what it asks from now on is another
question, also in the same words. It starts at its first button, and in a loop it is
unread until it is drawn (UNREAD-QUESTION-P)."
  (when (and (eq (kind-of native) :alert) (member prop '(:text :title :kind :buttons)))
    (setf (state native :button) 0
          (state native :read) nil)))

(defmethod ui:backend-set ((backend ui-tui-backend) handle prop value node)
  (declare (ignore node))
  (let ((native (native backend handle)))
    (when native
      (unless (equal value (prop native prop))
        (ask-anew native prop))
      (set-prop native prop value)
      (when (state native :widget)
        ;; the widget shows what the props say
        (when (and (eq prop :value) (not (eq (kind-of native) :combobox)))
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
  ;; what needs the whole tree of the batch: a path in the record, an option
  (dolist (handle (shiftf (b-fresh backend) '()))
    (let ((native (native backend handle)))
      (when native (restore-owned backend native))))
  (map-tree (lambda (native)
              (when (eq (kind-of native) :combobox)
                (show-choice backend native)))
            backend)
  (invalidate backend)
  nil)

;;; ---- reading it back ----

(defun snapshot (backend run)
  "The mirror in the shape of the headless UI-SNAPSHOT."
  (labels ((snap (native)
             (list (native-class native)
                   (node-key run (native-handle native))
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
                      (if (member (native-kind native) '(:checkbox :switch))
                          (when (prop native :checked)
                            (push key fields)
                            (push value fields))
                          (progn (push key fields)
                                 (push value fields)))))))
              backend form)
    (nreverse fields)))

(defmethod ui:backend-text-selection ((backend ui-tui-backend) handle)
  (let ((native (native backend handle)))
    (when (and native (member (kind-of native) '(:text-input :textarea)))
      (multiple-value-bind (anchor caret) (tw:text-input-selection (widget native))
        (values (widget-text native) anchor caret)))))

;;; ---- what the backend can show ----

(defparameter +kinds+
  '(:window :text :button :submit-button :checkbox :text-input :number-input
    :date-input :textarea :select-input :details :card :fieldset :form :stack
    :grid :tabs :table :kv-list :badge :code-block :menu-bar :menu :menu-item
    :menu-separator :dialog :alert :file-chooser :tray
    :heading :separator :progress :image :icon :link :item-list :toolbar
    :status-bar :scroll :split :slider :switch :radio-group :popover
    :listbox :option :tree :tree-item :combobox)
  "The kinds with a terminal form (brief: the mapping table).")

(defvar *extra-kinds* '()
  "((class-name . kind) ...): the classes of other libraries that a system beside
this one draws.")

(defun class-kind (name)
  "The kind the class NAME is drawn as, or NIL. A class of another library that is a
stack, such as ui-layout's CONSTRAINED, is a stack unless a system draws it."
  (let ((kind (intern (symbol-name name) :keyword)))
    (cond ((null (find-class name nil)) nil)
          ((cdr (assoc name *extra-kinds*)))
          ((and (member (symbol-package name)
                        (list (find-package '#:ui-protocol) (find-package '#:canvas-protocol)))
                (member kind +kinds+))
           kind)
          ((subtypep name 'ui:stack) :stack))))

(defmethod ui:backend-supports-p ((backend ui-tui-backend) class)
  (and (class-kind (if (symbolp class) class (class-name class)))
       t))

(defmethod ui:backend-capabilities ((backend ui-tui-backend))
  ;; no gesture of a terminal drags a node: :DROP stays an agent's action
  (list :multiple-windows t :tray t :capture :text
        :tooltip t :context-menu t :popover t :drag-and-drop nil
        :text-selection t))
