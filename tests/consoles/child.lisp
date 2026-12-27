;;; Loaded by the child Lisp that the tests start on a pseudo terminal. What it
;;; has to say goes to a report file: the terminal belongs to the program.
(defpackage #:ui-backend-tui/console-child
  (:use #:cl)
  (:local-nicknames (#:ui #:stack-ui) (#:uit #:ui-backend-tui) (#:tty #:tui-backend-tty)
                    (#:programs #:ui-backend-tui/console-programs))
  (:export #:main))

(in-package #:ui-backend-tui/console-child)

(defvar *report* nil "The namestring of the report file.")

(defun report (key &rest plist)
  (with-open-file (s *report* :direction :output :if-exists :append
                              :if-does-not-exist :create :external-format :utf-8)
    (with-standard-io-syntax
      (let ((*print-readably* nil))
        (format s "~s~%" (cons key plist))))))

;;; The modes of the console, as the system tells them.

#-windows
(defun console-state ()
  "What `stty -g` prints."
  (string-trim '(#\Newline)
               (with-output-to-string (s)
                 (sb-ext:run-program "stty" '("-g") :search t :input t :output s :error nil))))

#+windows
(progn
  (cffi:defcfun ("CreateFileW" %create-file) :pointer
    (name (:string :encoding :utf-16le)) (access :uint32) (share :uint32)
    (security :pointer) (disposition :uint32) (flags :uint32) (template :pointer))
  (cffi:defcfun ("GetConsoleMode" %get-console-mode) :int32 (handle :pointer) (mode :pointer))
  (cffi:defcfun ("CloseHandle" %close-handle) :int32 (handle :pointer))
  (cffi:defcfun ("GetConsoleCP" %input-code-page) :uint32)
  (cffi:defcfun ("GetConsoleOutputCP" %output-code-page) :uint32)

  (defun console-mode (name)
    "The mode of CONIN$ or CONOUT$, or NIL."
    (let ((handle (%create-file name #xC0000000 3 (cffi:null-pointer) 3 0 (cffi:null-pointer))))
      (unless (= (cffi:pointer-address handle) (ldb (byte 64 0) -1))
        (unwind-protect
             (cffi:with-foreign-object (mode :uint32)
               (and (/= 0 (%get-console-mode handle mode)) (cffi:mem-ref mode :uint32)))
          (%close-handle handle)))))

  (defun console-state ()
    (list :in (console-mode "CONIN$") :out (console-mode "CONOUT$")
          :code-pages (list (%input-code-page) (%output-code-page)))))

;;; What it runs.

(defun run (name clock)
  (ui:run-ui (programs:console-program name)
             :backend (uit:make-ui-tui-backend :terminal (tty:make-tty-backend) :clock clock)))

(defun main (mode name report &key (clock :virtual) command)
  "MODE :RUN: the program NAME, or one after the other of a list, and how it
ended. :UNCAUGHT: an error of it ends the process. :HOST: COMMAND, a list, on
this console, and the state it leaves."
  (setf *report* report)
  (report :before :state (console-state) :pid (sb-unix:unix-getpid))
  (ecase mode
    (:run (let ((how (handler-case (dolist (name (uiop:ensure-list name) :returned)
                                     (run name clock))
                       (error (c) (princ-to-string c)))))
            (report :after :state (console-state) :how how)))
    (:uncaught (run name clock))
    (:host (uiop:wait-process (uiop:launch-program command :input :interactive
                                                           :output :interactive
                                                           :error-output :interactive))
           (report :after :state (console-state)))))
