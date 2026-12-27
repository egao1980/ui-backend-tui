(in-package #:ui-backend-tui)

;;; What is drawn of a secret node (#11, #13, #15).
;;;
;;; A node is secret when it, or a node above it, is marked :A11Y (:SECRET T); the
;;; run says so (UI:UI-NODE-SECRECY). The person at the terminal sees what an agent
;;; is told of the node (UI:UI-TOLD-PROP: the button labels of an alert marked
;;; itself), the caption of a field, and marks for the rest of its text, one per
;;; character, the feedback of typing. A capture goes to an agent, so it is laid out
;;; anew and shows what the agent is told and a fixed number of marks for the rest:
;;; the rows and the places of the neighbours say nothing of the length.

(defparameter +mask+ (code-char #x2022))

(defparameter +captured-marks+ 8
  "The marks a capture has for any secret text.")

(defparameter +captioned-kinds+
  '(:text-input :number-input :date-input :textarea :select-input :checkbox
    :switch :slider :radio-group :combobox)
  "The kinds whose caption (:LABEL, the :LEGEND of a radio group) stands beside
what is typed or chosen.")

(defvar *drawing* nil
  "The backend whose screen is laid out or drawn: PROP then answers what may be shown.")

(defvar *mask-length* nil
  "How many marks stand for a secret text; NIL: one per character.")

(defun secret-p (native)
  "Only while a screen is laid out or drawn."
  (ui:ui-node-secrecy (b-run *drawing*) (native-handle native)))

(defun marks (text)
  "The marks for TEXT, its lines kept."
  (if *mask-length*
      (make-string *mask-length* :initial-element +mask+)
      (map 'string (lambda (char) (if (char= char #\Newline) char +mask+)) text)))

(defun shown (native text)
  "TEXT of NATIVE as it is drawn."
  (if (secret-p native) (marks text) text))

(defun masked (name value)
  "VALUE, a hidden prop NAME, with marks for its texts. In a capture one entry
stands for any number of them."
  (labels ((mark (value) (marks (text-of value)))
           (entries (function list)
             (mapcar function (if *mask-length* (subseq list 0 (min 1 (length list))) list))))
    (cond ((member name '(:active :sort :page :page-count)) nil)
          ((or (functionp value) (keywordp value) (eq value t)) value)
          ((and (member name '(:columns :rows)) (integerp value)) value)
          (t (case name
               (:tabs (entries (lambda (tab) (cons (car tab) (mark (cdr tab)))) value))
               (:pairs (entries (lambda (pair) (cons (mark (car pair)) (mark (cdr pair)))) value))
               (:buttons (entries (lambda (button) (mark (option-key button))) value))
               (:columns (entries (lambda (column) (list* :header (mark (getf column :header)) column))
                                  value))
               (:rows (entries (lambda (row) (cons (car row) (entries #'mark (cdr row)))) value))
               (t (mark value)))))))

(defun drawn (native name value)
  "VALUE, of prop NAME of NATIVE, as it may be drawn."
  (cond ((not (secret-p native)) value)
        ;; on or off, the choice is not shown
        ((eq name :checked) :hidden)
        ((null value) nil)
        ;; what an agent is told, the person sees too
        ((not (eq :redacted (ui:ui-told-prop (b-run *drawing*) (native-handle native) name value)))
         value)
        ((and (not *mask-length*) (member name '(:label :legend)) (member (kind-of native) +captioned-kinds+))
         value)
        (t (masked name value))))
