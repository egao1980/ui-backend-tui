(in-package #:ui-backend-tui)

;;; Clock, timers, clipboard (brief: "Clock, timers, clipboard").
;;;
;;; :VIRTUAL is the headless backend's clock: it starts at 0 and only
;;; BACKEND-WAIT moves it. :REAL is real seconds: timers fire through the loop
;;; (src/program.lisp arms one tui tick at a time) or through BACKEND-WAIT,
;;; whose every wait is bounded. Timers are touched on the UI thread only.

(defun real-seconds ()
  (/ (get-internal-real-time) (float internal-time-units-per-second 1d0)))

(defun virtual-p (backend)
  (eq (b-clock backend) :virtual))

(defmethod ui:backend-clock ((backend ui-tui-backend))
  (if (virtual-p backend)
      (b-now backend)
      (real-seconds)))

(defmethod ui:backend-schedule ((backend ui-tui-backend) seconds thunk)
  (let ((token (incf (b-seq backend))))
    (push (list (+ (ui:backend-clock backend) seconds) token token thunk)
          (b-timers backend))
    token))

(defmethod ui:backend-cancel-scheduled ((backend ui-tui-backend) token)
  (setf (b-timers backend) (remove token (b-timers backend) :key #'third))
  nil)

(defun earliest-timer (backend &optional newest)
  "The timer that is due first (ties: scheduling order), or NIL. NEWEST: of the
timers up to that token."
  (let ((best nil))
    (dolist (timer (b-timers backend) best)
      (when (and (or (null newest) (<= (second timer) newest))
                 (or (null best)
                     (< (first timer) (first best))
                     (and (= (first timer) (first best)) (< (second timer) (second best)))))
        (setf best timer)))))

(defun next-timer (backend target &optional newest)
  "The earliest timer due by TARGET, removed, or NIL. NEWEST: only timers up to
that token."
  (let ((timer (earliest-timer backend newest)))
    (when (and timer (<= (first timer) target))
      (setf (b-timers backend) (remove timer (b-timers backend)))
      timer)))

(defun run-due-timers (backend)
  "Run the timers of the real clock that are due now -> true when one ran. One
that is scheduled meanwhile waits for the next call, also when it is due at
once: a timer that arms itself again does not keep the loop (#3)."
  (unless (virtual-p backend)
    (loop with now = (real-seconds)
          with newest = (b-seq backend)
          for timer = (next-timer backend now newest)
          while timer
          do (funcall (fourth timer))
          count t into ran
          finally (return (plusp ran)))))

(defmethod ui:backend-wait ((backend ui-tui-backend) run seconds)
  (if (virtual-p backend)
      ;; as the headless backend: nothing passes while something is queued;
      ;; else the next timer due within SECONDS runs with the clock at its due
      ;; time; else the clock moves by SECONDS
      (cond ((ui:ui-run-wait run 0) t)
            (t (let ((timer (next-timer backend (+ (b-now backend) seconds))))
                 (cond (timer
                        (setf (b-now backend) (first timer))
                        (funcall (fourth timer))
                        t)
                       (t (incf (b-now backend) seconds)
                          nil)))))
      ;; real time: queued work or a due timer returns at once; else wait for
      ;; work, in slices that end at the next timer and at the deadline
      (let ((deadline (+ (real-seconds) seconds)))
        (loop
          (when (ui:ui-run-wait run 0) (return t))
          (when (run-due-timers backend) (return t))
          (let* ((now (real-seconds))
                 (timer (earliest-timer backend))
                 (until (if timer (min deadline (first timer)) deadline)))
            (when (>= now deadline) (return nil))
            (when (ui:ui-run-wait run (max 0 (min 0.05d0 (- until now))))
              (return t)))))))

(defmethod ui:backend-clipboard-read ((backend ui-tui-backend))
  (b-clipboard backend))

(defmethod ui:backend-clipboard-write ((backend ui-tui-backend) text)
  (setf (b-clipboard backend) text))
