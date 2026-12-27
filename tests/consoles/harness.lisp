(in-package #:ui-backend-tui/consoles)

;;; A console is a child Lisp on a pseudo terminal (ConPTY on Windows) whose bytes
;;; go through a terminal emulator. Its twin is the same program in this image on
;;; a backend without a terminal. Both get the bytes a terminal would send, and
;;; their screens must be the same, cell for cell.

(defparameter *start-timeout* 180 "Seconds for a child to load; the first may compile.")
(defparameter *step-timeout* 15)

(defstruct console
  pty report term (eof nil) (decoder (tui:make-input-decoder)) (twin nil)
  (sleeper nil))

(defun source-registry ()
  "Every directory this image loaded a system from."
  `(:source-registry
    ,@(remove-duplicates
       (loop for name in (asdf:already-loaded-systems)
             for directory = (asdf:system-source-directory name)
             when directory collect (list :directory (uiop:native-namestring directory)))
       :test #'equal)
    :ignore-inherited-configuration))

(defun child-command (mode name report &rest options)
  "The command of a child Lisp that calls the child's MAIN."
  (let ((asdf (merge-pathnames "contrib/asdf.fasl" (sb-int:sbcl-homedir-pathname)))
        (directory (asdf:system-relative-pathname "ui-backend-tui/consoles" "tests/consoles/")))
    (append
     (list (uiop:native-namestring sb-ext:*runtime-pathname*)
           "--core" (uiop:native-namestring sb-ext:*core-pathname*)
           "--noinform" "--non-interactive" "--no-sysinit" "--no-userinit")
     (loop for form in (list (if (probe-file asdf)
                                 (format nil "(load ~s)" (uiop:native-namestring asdf))
                                 "(require :asdf)")
                             (with-standard-io-syntax
                               (format nil "(uiop:symbol-call :asdf :initialize-source-registry '~s)"
                                       (source-registry)))
                             "(let ((*standard-output* (make-broadcast-stream)))
                                (dolist (s '(\"ui-backend-tui\" \"ui-protocol/gallery\" \"tui-backend-tty\"))
                                  (uiop:symbol-call :asdf :load-system s)))"
                             (format nil "(load ~s)" (uiop:native-namestring
                                                      (merge-pathnames "programs.lisp" directory)))
                             (format nil "(load ~s)" (uiop:native-namestring
                                                      (merge-pathnames "child.lisp" directory)))
                             (with-standard-io-syntax
                               (format nil "(uiop:symbol-call :ui-backend-tui/console-child :main ~{'~s~^ ~})"
                                       (list* mode name report options))))
           append (list "--eval" form)))))

(defun fresh-report ()
  (uiop:with-temporary-file (:pathname path :prefix "ui-console" :keep t)
    (delete-file path)
    (uiop:native-namestring path)))

(defun make-emulator (cols rows)
  (tp:make-terminal :cols cols :rows rows
                    :backend (make-instance 'terminal-backend-lisp:lisp-backend)))

(defun start-console (mode name &key (cols 80) (rows 24) (clock :virtual) victim)
  "A child on a console of its own. VICTIM: the child hosts a second one that
runs the program, so that the console outlives it."
  (let* ((report (fresh-report))
         (command (if victim
                      (child-command :host name report :command
                                     (child-command mode name (concatenate 'string report ".victim")
                                                    :clock clock))
                      (child-command mode name report :clock clock))))
    (make-console :pty (pty:spawn-pty command :cols cols :rows rows)
                  :report report :term (make-emulator cols rows))))

(defun drain (console &optional (timeout 0.02))
  "What the child wrote goes to the emulator, and its replies to the child."
  (unless (console-eof console)
    (let ((octets (pty:pty-read (console-pty console) :timeout timeout)))
      (cond ((null octets) (setf (console-eof console) t))
            ((plusp (length octets))
             (tp:terminal-feed (console-term console) octets)
             (let ((replies (tp:terminal-take-replies (console-term console))))
               (when (plusp (length replies)) (write-octets console replies))))))))

(defun write-octets (console octets)
  (pty:pty-write (console-pty console) (coerce octets '(vector (unsigned-byte 8)))))

(defun wait-for (console predicate &optional (timeout *step-timeout*))
  "Drain until PREDICATE is true -> its value, or NIL after TIMEOUT seconds or
when the child is gone."
  (loop with end = (+ (get-internal-real-time) (* timeout internal-time-units-per-second))
        for gone = (console-eof console)
        do (drain console)
           (let ((value (funcall predicate)))
             (when value (return value)))
        until gone
        while (< (get-internal-real-time) end)))

(defun report-of (console key &key victim (timeout *step-timeout*))
  "The plist the child, or its VICTIM, reported under KEY, or NIL."
  (let ((path (if victim
                  (concatenate 'string (console-report console) ".victim")
                  (console-report console))))
    (wait-for console
              (lambda ()
                (when (probe-file path)
                  (with-open-file (s path :external-format :utf-8)
                    (loop for line = (read-line s nil)
                          while line
                          do (let ((form (ignore-errors
                                           (with-standard-io-syntax (read-from-string line)))))
                               (when (and (consp form) (eq (first form) key))
                                 (return (rest form))))))))
              timeout)))

(defun exit-code (console)
  "Drain to the last byte (a pseudo console says things of its own at the end)
-> the exit code of the child."
  (wait-for console (lambda () (console-eof console)))
  (values (pty:pty-wait (console-pty console) :timeout *step-timeout*)))

(defun stop-console (console)
  (unless (console-eof console)
    ;; on macOS PTY-CLOSE may wait for ever for a child whose output nobody has
    ;; read (pty-backend-native#9), so end it and read to the end first
    (ignore-errors (pty:pty-signal (console-pty console) :kill))
    (ignore-errors (wait-for console (lambda () (console-eof console)) 5)))
  (ignore-errors (pty:pty-close (console-pty console)))
  (dolist (suffix '("" ".victim"))
    (uiop:delete-file-if-exists (concatenate 'string (console-report console) suffix))))

(defmacro with-console ((console &rest arguments) &body body)
  `(let ((,console (start-console ,@arguments)))
     (unwind-protect (progn ,@body)
       (stop-console ,console))))

;;; ---- the twin ----

(defun start-twin (console name)
  (multiple-value-bind (cols rows) (tp:terminal-size (console-term console))
    (let ((run (ui:make-ui-run (ui-backend-tui/console-programs:console-program name)
                               (uit:make-ui-tui-backend :cols cols :rows rows :clock :virtual))))
      (ui:ui-run-start run)
      (ui:ui-run-step run)
      (setf (console-twin console) run))))

(defun twin-snapshot (run)
  "The screen of RUN as the emulator shows it."
  (let* ((backend (ui:ui-run-backend run))
         (cols (uit:ui-tui-backend-cols backend)) (rows (uit:ui-tui-backend-rows backend))
         (term (make-emulator cols rows)))
    (tp:terminal-feed term (tui:render-full (uit:ui-tui-draw run (tui:make-canvas cols rows))))
    (tp:terminal-snapshot term)))

(defun differences (snapshot expected)
  "(X Y CELL EXPECTED-CELL) of the cells that differ, or :SIZE."
  (flet ((plain (cell)
           ;; a blank cell may be empty or a space
           (let ((copy (copy-structure cell)))
             (if (string= (tp:cell-text cell) " ")
                 (tp:make-cell :text "" :width (tp:cell-width cell) :style (tp:cell-style cell))
                 copy))))
    (if (and (= (getf snapshot :cols) (getf expected :cols))
             (= (getf snapshot :rows) (getf expected :rows)))
        (loop for y from 0
              for row across (getf snapshot :cells)
              for expected-row across (getf expected :cells)
              nconc (loop for x from 0
                          for cell across row
                          for expected-cell across expected-row
                          unless (equalp (plain cell) (plain expected-cell))
                            collect (list x y cell expected-cell)))
        :size)))

(defun screen-differences (console)
  "Wait until the console shows what its twin does -> NIL, or what still differs."
  (let ((expected (twin-snapshot (console-twin console))) (left :none))
    (wait-for console (lambda ()
                        (null (setf left (differences (tp:terminal-snapshot (console-term console))
                                                      expected)))))
    left))

(defun type-octets (console octets)
  "OCTETS from the terminal, to the child and to its twin."
  (write-octets console octets)
  (let ((run (console-twin console)))
    (dolist (message (append (tui:decode-input (console-decoder console) octets)
                             (tui:flush-input (console-decoder console))))
      (uit:ui-tui-input run message)
      (ui:ui-run-step run))))

(defun type-key (console key &rest options)
  "KEY as the emulator encodes it in the modes the child has set."
  (type-octets console (apply #'tp:encode-key (console-term console) key options)))

(defun type-string (console string)
  (loop for char across string
        do (type-octets console (sb-ext:string-to-octets (string char) :external-format :utf-8))))

(defun click (console x y)
  (dolist (action '(:press :release))
    (type-octets console (tp:encode-mouse (console-term console) :left action x y))))

(defun resize (console cols rows)
  (tp:terminal-resize (console-term console) cols rows)
  (pty:pty-resize (console-pty console) cols rows)
  (let ((run (console-twin console)))
    (uit:ui-tui-input run (tui:make-resize-message :cols cols :rows rows))
    (ui:ui-run-step run)))

(defun kill (console)
  "Kill the process that runs the program, with nothing left to it to do."
  (process:signal-pid (getf (report-of console :before :victim t) :pid) :kill))

(defparameter *modes* '(:mouse-event-normal :mouse-event-button :mouse-event-any :mouse-format-sgr
                        :focus-event :bracketed-paste :cursor-keys :synchronized-output)
  "What a full-screen program turns on.")

(defun terminal-state (console)
  "What the program left of the terminal itself."
  (let ((term (console-term console)))
    (list :screen (tp:terminal-active-screen term)
          :cursor-visible (tp:terminal-mode term :cursor-visible)
          :modes (remove-if-not (lambda (mode) (tp:terminal-mode term mode)) *modes*))))
