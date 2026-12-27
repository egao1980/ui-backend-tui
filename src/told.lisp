(in-package #:ui-backend-tui)

;;; What the backend asks of the run it shows, and tells it. The run is a
;;; UI-PROTOCOL:UI-RUN, or, with the system ui-backend-tui/wire, a WIRED-RUN: a
;;; run at the other end of a wire (src/wire.lisp).

(defgeneric shown-by (run)
  (:documentation "The UI-TUI-BACKEND that shows RUN here.")
  (:method ((run ui:ui-run)) (ui:ui-run-backend run)))

(defgeneric node-key (run handle)
  (:documentation "The key of the node mounted at HANDLE.")
  (:method ((run ui:ui-run) handle) (ui:ui-handle-key run handle)))

(defgeneric node-secrecy (run handle)
  (:documentation "As UI-PROTOCOL:UI-NODE-SECRECY: :OWN, :INSIDE or NIL.")
  (:method ((run ui:ui-run) handle) (ui:ui-node-secrecy run handle)))

(defgeneric prop-as-told (run native name value)
  (:documentation "VALUE of prop NAME of the secret NATIVE, or :REDACTED when it says what the
node holds (UI-PROTOCOL:UI-TOLD-PROP).")
  (:method ((run ui:ui-run) native name value)
    (ui:ui-told-prop run (native-handle native) name value)))

(defgeneric restored-state (run native path)
  (:documentation "The view-owned props of NATIVE, mounted at PATH, as this view had
them: a plist.")
  (:method ((run ui:ui-run) native path)
    (declare (ignore native))
    (handler-case (ui:ui-node-state path :run run)
      (ui:ui-not-actionable () '()))))

(defgeneric tell-event (run native event payload)
  (:documentation "The user made EVENT on NATIVE -> true when the run takes it.")
  (:method ((run ui:ui-run) native event payload)
    (apply #'ui:ui-dispatch run (native-handle native) event payload)))

(defgeneric tell-fact (run name value)
  (:documentation "The view fact NAME is VALUE now; NIL: it is no more.")
  (:method ((run ui:ui-run) name value)
    (ui:ui-set-view-fact run :display name value)))
