(in-package #:ui-backend-tui)

;;; The loop (brief: "Loop and threads").
;;;
;;; One host program, UI-TUI-PROGRAM, for both loops: the one someone else
;;; runs (MAKE-UI-TUI-PROGRAM: TUI-INIT makes and starts the run) and the one
;;; BACKEND-RUN-LOOP runs (the run is already started). The loop's thread is
;;; the UI thread. Another thread reaches the loop with TUI-SEND only
;;; (BACKEND-WAKE): it never touches the native state.

(defstruct (wake-message (:include tui:message))
  "Sent to the loop by BACKEND-WAKE: the run has work queued.")

;;; ---- lifecycle and threads ----

(defmethod ui:backend-start ((backend ui-tui-backend) run)
  (setf (b-run backend) run)
  nil)

(defmethod ui:backend-stop ((backend ui-tui-backend))
  ;; the terminal is RUN-TUI's: it stops it on every way out
  nil)

(defmethod ui:backend-ui-thread-p ((backend ui-tui-backend))
  (let ((run (b-run backend)))
    (and run (eq (bt:current-thread) (ui:ui-run-ui-thread run)))))

(defmethod ui:backend-call ((backend ui-tui-backend) thunk)
  (ui:ui-run-enqueue-call (b-run backend) thunk))

(defun wake (backend)
  (let ((tui (b-tui backend)))
    (when tui
      (tui:tui-send (make-wake-message) tui)))
  nil)

(defmethod ui:backend-wake ((backend ui-tui-backend) run)
  (declare (ignore run))
  (wake backend))

(defmethod ui:backend-quit ((backend ui-tui-backend))
  (wake backend))

;;; ---- the host program ----

(defun step-run (host)
  (let ((run (host-run host)))
    (when (ui:ui-run-live-p run)
      (ui:ui-run-step run))))

(defun arm-tick (backend)
  "The tui command that brings the loop back for the next timer of the real
clock, or NIL: one tick is armed at a time."
  (let ((timer (and (not (virtual-p backend)) (earliest-timer backend))))
    (when (and timer
               (or (null (b-armed backend)) (< (first timer) (b-armed backend))))
      (setf (b-armed backend) (first timer))
      (tui:tick (max 0 (- (first timer) (real-seconds)))))))

(defun next-command (host)
  "What the loop does next: :QUIT once the run has ended."
  (if (ui:ui-run-live-p (host-run host))
      (arm-tick (host-backend host))
      :quit))

(defmethod tui:tui-init ((host ui-tui-program))
  (let ((backend (host-backend host)))
    (unless (host-run host)
      (let ((run (apply #'ui:make-ui-run (host-program host) backend (host-options host))))
        (ui:ui-run-start run)
        (setf (host-run host) run
              (host-own-p host) t)))
    (setf (b-tui backend) tui:*tui*)
    (step-run host)
    (values host (next-command host))))

(defgeneric host-message (message host backend run)
  (:documentation "What the hosted run does with MESSAGE of the loop.")
  (:method (message host backend run)
    (declare (ignore host))
    (take-message backend run message))
  (:method ((message wake-message) host backend run)
    (declare (ignore host backend run))
    nil)
  (:method ((message tui:tick-message) host backend run)
    (declare (ignore host run))
    (setf (b-armed backend) nil))
  (:method ((message tui:resize-message) host backend run)
    ;; the first size is not an event
    (cond ((host-drawn host) (call-next-method))
          (t (setf (b-cols backend) (max 1 (tui:resize-message-cols message))
                   (b-rows backend) (max 1 (tui:resize-message-rows message)))
             (invalidate backend)))))

(defmethod tui:tui-update ((host ui-tui-program) model message)
  (let ((backend (host-backend host))
        (run (host-run host)))
    (when (ui:ui-run-live-p run)
      (host-message message host backend run)
      (run-due-timers backend)
      (step-run host))
    (values model (next-command host))))

(defmethod tui:tui-view ((host ui-tui-program) model canvas)
  (declare (ignore model))
  (setf (host-drawn host) t)
  (draw-screen (host-backend host) canvas)
  (note-drawn (host-backend host)))

(defmethod tui:tui-end ((host ui-tui-program) model reason)
  (declare (ignore model))
  (let ((run (host-run host)))
    (setf (b-tui (host-backend host)) nil)
    ;; the loop ended and the run did not: the input ended (a hang-up), and that
    ;; ends the run as :QUIT does. After an error RUN-UI ends its run itself.
    (when (and run (ui:ui-run-live-p run)
               (or (host-own-p host) (not (eq reason :error))))
      (ui:ui-stop run)
      (ui:ui-run-step run))))

;;; ---- run-ui on a terminal ----

(defmethod ui:backend-run-loop ((backend ui-tui-backend) run)
  (handler-case
      (tui:run-tui (make-instance 'ui-tui-program :program (ui:ui-run-program run)
                                                  :backend backend :run run)
                   :backend (or (b-terminal backend) tui:*tui-backend*)
                   :alt-screen (b-alt-screen backend)
                   :mouse (b-mouse backend))
    (tui:tui-backend-error (condition)
      (error 'ui:ui-backend-error
             :message "the terminal is missing or failed"
             :backend backend
             :operation 'ui:backend-run-loop
             :cause condition)))
  nil)
