;;; The programs of the console tests: loaded by the tests and by the child Lisp,
;;; so that both run the same one.
(defpackage #:ui-backend-tui/console-programs
  (:use #:cl)
  (:local-nicknames (#:ui #:stack-ui) (#:gallery #:stack-ui-gallery))
  (:export #:console-program))

(in-package #:ui-backend-tui/console-programs)

(defclass desk () ()
  (:documentation "What a terminal can get wrong on one screen: wide characters,
emoji, combining marks, colours, a field, a button for the mouse, shortcuts."))

(defmethod ui:ui-init ((program desk))
  (list :name "" :presses 0 :chord "none" :size "none"))

(defmethod ui:ui-view ((program desk) model)
  (ui:window
   (list (ui:text "寿司 and 한글, café, 🍣 🎉 end" :key "wide")
         (ui:stack (list (ui:badge "good" :status :ok :key "good")
                         (ui:badge "注意" :status :warn :key "warn")
                         (ui:badge "bad" :status :error :key "bad"))
                   :direction :horizontal :gap :s :key "badges")
         (ui:text-input "name" :label "Name" :key "name" :value (getf model :name)
                               :on-change '(:set :name))
         (ui:text (format nil "Hello, ~a!" (getf model :name)) :key "hello")
         (ui:button "Press 押す" :key "press" :on-click :press)
         (ui:text (format nil "Presses: ~d" (getf model :presses)) :key "presses")
         (ui:text (format nil "Chord: ~a" (getf model :chord)) :key "chord"))
   :key "main" :title "Desk 机"))

(defmethod ui:ui-update ((program desk) model message)
  (flet ((with (key value) (list* key value (loop for (k v) on model by #'cddr
                                                  unless (eq k key) append (list k v)))))
    (cond ((eq message :press) (with :presses (1+ (getf model :presses))))
          ((eq message :quit) (values model :quit))
          ((eq message :crash) (error "the desk broke"))
          ((and (consp message) (eq (first message) :set))
           (with (second message) (third message)))
          ((and (consp message) (eq (first message) :chord))
           (with :chord (second message)))
          (t model))))

(defmethod ui:ui-subscriptions ((program desk) model)
  (declare (ignore model))
  (append '((:shortcut "Ctrl+q" :quit) (:shortcut "Ctrl+x" :crash))
          (loop for chord in '("Ctrl+s" "Ctrl+é" "Alt+ж" "Alt+x" "F5" "Ctrl+ArrowRight")
                collect (list :shortcut chord (list :chord chord)))))

(defun console-program (name)
  "The program NAME: :DESK, or one of the gallery of ui-protocol."
  (if (eq name :desk) (make-instance 'desk) (gallery:gallery-program name)))
