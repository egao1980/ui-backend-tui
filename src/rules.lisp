(in-package #:ui-backend-tui)

;;; The rules of the terminal backend (brief: "Terminal backend rules (U6)",
;;; "Rules"). Workspace rule: rules go through the logic family.
;;;
;;; GIVEN and implemented: the rule data and UI-TUI-RULES. The solver does not
;;; change this file; it builds the facts and performs the intents (backend.lisp).
;;;
;;; Which surface is on top, what is hidden or disabled by an ancestor, which
;;; nodes take the focus and in which order, and what a key press, a paste or a
;;; mouse press does are one logic-protocol rule set, evaluated on
;;; LOGIC-PROTOCOL:*LOGIC-BACKEND* (the Datalog backend, which the system
;;; depends on, sets it when it loads). (ui-tui-rules) -> a fresh list of the
;;; default (rule HEAD :- BODY...) forms; a backend takes :RULES (default:
;;; those) and (ui-tui-backend-rules backend) reads them. Relation names are
;;; keywords, so a program appends rules read in its own package.
;;;
;;; Facts the backend gives. H, P are handles (integers; 0 is the app).
;;;   (:node H KIND)      a mounted node; KIND is its ui class name as a
;;;                       keyword (:window :button :text-input ...)
;;;   (:child P H)        H is a child of P (roots: P = 0)
;;;   (:position H N)     N is H's place in tree order (depth first), from 0
;;;   (:enabled H) (:visible H)   the node's own props are true
;;;   (:read-only H)      its :READ-ONLY prop is true
;;;   (:current H)        the window on screen
;;;   (:expanded H)       a DETAILS that is open
;;;   (:open H)           a MENU whose popup is open
;;;   (:shortcut H CHORD) a MENU-ITEM with that shortcut prop
;;;   (:subscribed CHORD) an active (shortcut CHORD message) subscription
;;;   (:focus H)          the node that has the focus, when one has
;;; and, for the message being judged, one of
;;;   (:key CHORD)        a key press or repeat, CHORD as UI-TUI-CHORD gives it;
;;;                       with (:plain 1) when the key carries text and has no
;;;                       Ctrl, Alt or Meta modifier (typing)
;;;   (:paste 1)          a bracketed paste
;;;   (:mouse BUTTON H)   a mouse press: BUTTON is :left :middle :right
;;;                       :wheel-up :wheel-down; H is the deepest node of the
;;;                       top surface whose rectangle holds the cell, 0 for none
;;;
;;; What the rules derive, and the backend reads:
;;;   (:top H)            the surface that takes the keys: of the surfaces
;;;                       (:surface H RANK) the one of the highest rank, the
;;;                       last in tree order among equals. Ranks: 10 the
;;;                       current window, 20 a dialog, 30 a file-chooser, 40 an
;;;                       alert (visible children of the current window), 50 an
;;;                       open menu
;;;   (:hidden H) (:off H)  not visible / not enabled, by itself or an ancestor;
;;;                       hidden also under a DETAILS that is not open
;;;   (:focus-order N H)  the nodes that take the focus now, by tree position:
;;;                       the focusable kinds within the top surface, not
;;;                       hidden, not off, not inside a closed menu; an alert or
;;;                       a file-chooser on top is its own only entry
;;;   (:intent RANK ACTION H)   what the message does: the intent of the lowest
;;;                       RANK is performed, the first in logic-protocol's
;;;                       order among equals; H is the target (0: the app).
;;;                       No intent: the message does nothing.
;;; Default ranks: 20 a binding of the focused node's kind and a mouse press on
;;; a node; 25 a binding of the top surface's kind; 30 a menu item's shortcut;
;;; 40 a subscribed shortcut; 50 the global bindings; 60 a key that reaches
;;; the focused text field as editing. A program's own rules use ranks below 20
;;; to win and above 60 to catch what is left.
;;; The actions are the backend's vocabulary (brief: the intent table).

;;; The tables a program most often adds to or replaces:
;;;   (:binding KIND CHORD ACTION)          CHORD on the focused node of KIND
;;;   (:surface-binding KIND CHORD ACTION)  CHORD while a surface of KIND is on top
;;;   (:global CHORD ACTION)                CHORD anywhere; the target is the app
;;;   (:window-global CHORD ACTION)         the same, but a modal surface (a
;;;                                         dialog, a file-chooser or an alert on
;;;                                         top) stops it: F6, Shift+F6, F10, F9
;;;   (:mouse-binding KIND BUTTON ACTION)   a press of BUTTON on a node of KIND
;;;   (:global-mouse BUTTON ACTION)         a press of BUTTON anywhere
;;;   (:focus-kind KIND) (:self-focus-kind KIND) (:text-kind KIND)
;;;   (:overlay-kind KIND RANK)
;;;   (:changing ACTION)                    ACTION changes the value of a field: not
;;;                                         done on a read-only one
;;;   (:reading-key CHORD)                  an editing key that only moves the
;;;                                         cursor: works in a read-only field
;;;
;;; The actions (the backend's vocabulary; an unknown action does nothing):
;;;   :click :check :toggle :submit :newline :edit :focus :point
;;;   :option-next :option-previous :tab-next :tab-previous
;;;   :row-next :row-previous :column-next :column-previous :activate :sort
;;;   :page-next :page-previous
;;;   :button-next :button-previous :dismiss :close :choose :cancel
;;;   :open-menu :close-menu :menu-next :menu-previous :menu-bar :tray
;;;   :focus-next :focus-previous :window-next :window-previous :close-window
;;;   :scroll-down :scroll-up :shortcut
;;; What each does: the brief, "Keys and mouse".

;;; The wider vocabulary (0.5.0). More facts:
;;;   (:expanded H)       also a TREE-ITEM that is open
;;;   (:mode H MODE)      what else the keys of H do now: :selecting, a listbox,
;;;                       tree or table with a selection; :listing, a combobox
;;;                       whose list is open
;;;   (:light H)          a popover or dialog with :DISMISS :ANY
;;;   (:firm H)           one with :DISMISS :NONE
;;;   (:anchor P H)       H is the sibling the popover P names as its anchor
;;; more tables:
;;;   (:mode-binding KIND MODE CHORD ACTION)  a binding of KIND while in MODE,
;;;                       in the place of the (:binding KIND CHORD ...) there is
;;; and more that the backend reads:
;;;   (:dismissed H)      a left press falls outside H, a light popover or dialog
;;;                       that is up: it gets :CLOSE before the press goes on. Its
;;;                       anchor is not outside.
;;; Rank 22: Escape closes the popover in front (the last in tree order), before
;;; the binding of the surface and after that of the focused node: the list of a
;;; combobox in a popover closes first.

(defparameter +rules+
  '(;; ---- tables ----
    (logic:rule (:focus-kind :button))
    (logic:rule (:focus-kind :submit-button))
    (logic:rule (:focus-kind :checkbox))
    (logic:rule (:focus-kind :text-input))
    (logic:rule (:focus-kind :textarea))
    (logic:rule (:focus-kind :number-input))
    (logic:rule (:focus-kind :date-input))
    (logic:rule (:focus-kind :select-input))
    (logic:rule (:focus-kind :details))
    (logic:rule (:focus-kind :tabs))
    (logic:rule (:focus-kind :table))
    (logic:rule (:focus-kind :menu-item))
    (logic:rule (:focus-kind :link))
    (logic:rule (:focus-kind :switch))
    (logic:rule (:focus-kind :slider))
    (logic:rule (:focus-kind :radio-group))
    (logic:rule (:focus-kind :listbox))
    (logic:rule (:focus-kind :tree))
    (logic:rule (:focus-kind :combobox))
    (logic:rule (:focus-kind :scroll))
    (logic:rule (:focus-kind :split))
    (logic:rule (:self-focus-kind :alert))
    (logic:rule (:self-focus-kind :file-chooser))
    (logic:rule (:text-kind :text-input))
    (logic:rule (:text-kind :textarea))
    (logic:rule (:text-kind :number-input))
    (logic:rule (:text-kind :date-input))
    (logic:rule (:text-kind :combobox))
    (logic:rule (:text-kind :file-chooser))
    (logic:rule (:overlay-kind :dialog 20))
    (logic:rule (:overlay-kind :file-chooser 30))
    (logic:rule (:overlay-kind :alert 40))
    ;; (:binding KIND CHORD ACTION): CHORD on the focused node of KIND
    (logic:rule (:binding :button "Enter" :click))
    (logic:rule (:binding :button "Space" :click))
    (logic:rule (:binding :submit-button "Enter" :click))
    (logic:rule (:binding :submit-button "Space" :click))
    (logic:rule (:binding :menu-item "Enter" :click))
    (logic:rule (:binding :menu-item "Space" :click))
    (logic:rule (:binding :menu "Enter" :open-menu))
    (logic:rule (:binding :menu "Space" :open-menu))
    (logic:rule (:binding :checkbox "Space" :check))
    (logic:rule (:binding :details "Enter" :toggle))
    (logic:rule (:binding :details "Space" :toggle))
    (logic:rule (:binding :text-input "Enter" :submit))
    (logic:rule (:binding :number-input "Enter" :focus-next))
    (logic:rule (:binding :date-input "Enter" :focus-next))
    (logic:rule (:binding :textarea "Enter" :newline))
    (logic:rule (:binding :select-input "ArrowDown" :option-next))
    (logic:rule (:binding :select-input "ArrowUp" :option-previous))
    (logic:rule (:binding :tabs "ArrowRight" :tab-next))
    (logic:rule (:binding :tabs "ArrowLeft" :tab-previous))
    (logic:rule (:binding :table "ArrowDown" :row-next))
    (logic:rule (:binding :table "ArrowUp" :row-previous))
    (logic:rule (:binding :table "ArrowRight" :column-next))
    (logic:rule (:binding :table "ArrowLeft" :column-previous))
    (logic:rule (:binding :table "Enter" :activate))
    (logic:rule (:binding :table "Space" :sort))
    (logic:rule (:binding :table "PageDown" :page-next))
    (logic:rule (:binding :table "PageUp" :page-previous))
    (logic:rule (:binding :link "Enter" :click))
    (logic:rule (:binding :switch "Space" :check))
    (logic:rule (:binding :slider "ArrowRight" :increase))
    (logic:rule (:binding :slider "ArrowUp" :increase))
    (logic:rule (:binding :slider "ArrowLeft" :decrease))
    (logic:rule (:binding :slider "ArrowDown" :decrease))
    (logic:rule (:binding :slider "Home" :lowest))
    (logic:rule (:binding :slider "End" :highest))
    (logic:rule (:binding :split "ArrowRight" :increase))
    (logic:rule (:binding :split "ArrowDown" :increase))
    (logic:rule (:binding :split "ArrowLeft" :decrease))
    (logic:rule (:binding :split "ArrowUp" :decrease))
    (logic:rule (:binding :radio-group "ArrowDown" :option-next))
    (logic:rule (:binding :radio-group "ArrowRight" :option-next))
    (logic:rule (:binding :radio-group "ArrowUp" :option-previous))
    (logic:rule (:binding :radio-group "ArrowLeft" :option-previous))
    (logic:rule (:binding :listbox "ArrowDown" :row-next))
    (logic:rule (:binding :listbox "ArrowUp" :row-previous))
    (logic:rule (:binding :listbox "Home" :row-first))
    (logic:rule (:binding :listbox "End" :row-last))
    (logic:rule (:binding :listbox "Enter" :activate))
    (logic:rule (:binding :tree "ArrowDown" :row-next))
    (logic:rule (:binding :tree "ArrowUp" :row-previous))
    (logic:rule (:binding :tree "ArrowRight" :expand))
    (logic:rule (:binding :tree "ArrowLeft" :collapse))
    (logic:rule (:binding :tree "Home" :row-first))
    (logic:rule (:binding :tree "End" :row-last))
    (logic:rule (:binding :tree "Enter" :activate))
    (logic:rule (:binding :combobox "ArrowDown" :open-list))
    (logic:rule (:binding :combobox "Alt+ArrowDown" :open-list))
    (logic:rule (:binding :combobox "Enter" :commit))
    (logic:rule (:binding :scroll "ArrowDown" :pane-down))
    (logic:rule (:binding :scroll "ArrowUp" :pane-up))
    (logic:rule (:binding :scroll "Home" :pane-first))
    (logic:rule (:binding :scroll "End" :pane-last))
    ;; (:mode-binding KIND MODE CHORD ACTION): CHORD on the focused node of KIND
    ;; while it is in MODE; it takes the place of the kind's own binding
    (logic:rule (:mode-binding :listbox :selecting "Space" :pick))
    (logic:rule (:mode-binding :listbox :selecting "Shift+ArrowDown" :extend-next))
    (logic:rule (:mode-binding :listbox :selecting "Shift+ArrowUp" :extend-previous))
    (logic:rule (:mode-binding :listbox :selecting "Ctrl+a" :pick-all))
    (logic:rule (:mode-binding :tree :selecting "Space" :pick))
    (logic:rule (:mode-binding :tree :selecting "Shift+ArrowDown" :extend-next))
    (logic:rule (:mode-binding :tree :selecting "Shift+ArrowUp" :extend-previous))
    (logic:rule (:mode-binding :tree :selecting "Ctrl+a" :pick-all))
    (logic:rule (:mode-binding :table :selecting "Space" :pick))
    (logic:rule (:mode-binding :table :selecting "Shift+ArrowDown" :extend-next))
    (logic:rule (:mode-binding :table :selecting "Shift+ArrowUp" :extend-previous))
    (logic:rule (:mode-binding :table :selecting "Ctrl+a" :pick-all))
    (logic:rule (:mode-binding :table :selecting "s" :sort))
    (logic:rule (:mode-binding :combobox :listing "ArrowDown" :row-next))
    (logic:rule (:mode-binding :combobox :listing "ArrowUp" :row-previous))
    (logic:rule (:mode-binding :combobox :listing "Enter" :commit))
    (logic:rule (:mode-binding :combobox :listing "Escape" :close-list))
    (logic:rule (:replaced ?h ?c)
                :- (:mode ?h ?m) (:node ?h ?k) (:mode-binding ?k ?m ?c ?a))
    (logic:rule (:binding :alert "ArrowRight" :button-next))
    (logic:rule (:binding :alert "Tab" :button-next))
    (logic:rule (:binding :alert "ArrowLeft" :button-previous))
    (logic:rule (:binding :alert "Shift+Tab" :button-previous))
    (logic:rule (:binding :alert "Enter" :dismiss))
    (logic:rule (:binding :alert "Space" :dismiss))
    (logic:rule (:binding :alert "Escape" :close))
    (logic:rule (:binding :file-chooser "Enter" :choose))
    (logic:rule (:binding :file-chooser "Escape" :cancel))
    ;; what a person cannot do to a read-only field, and the editing keys left
    (logic:rule (:changing :check))
    (logic:rule (:changing :newline))
    (logic:rule (:changing :option-next))
    (logic:rule (:changing :option-previous))
    (logic:rule (:changing :increase))
    (logic:rule (:changing :decrease))
    (logic:rule (:changing :lowest))
    (logic:rule (:changing :highest))
    (logic:rule (:changing :commit))
    (logic:rule (:changing :choose-at))
    (logic:rule (:reading-key "ArrowLeft"))
    (logic:rule (:reading-key "ArrowRight"))
    (logic:rule (:reading-key "ArrowUp"))
    (logic:rule (:reading-key "ArrowDown"))
    (logic:rule (:reading-key "Home"))
    (logic:rule (:reading-key "End"))
    (logic:rule (:reading-key "Ctrl+a"))
    (logic:rule (:reading-key "Ctrl+e"))
    (logic:rule (:reading-key "Ctrl+ArrowLeft"))
    (logic:rule (:reading-key "Ctrl+ArrowRight"))
    (logic:rule (:reading-key "Alt+ArrowLeft"))
    (logic:rule (:reading-key "Alt+ArrowRight"))
    (logic:rule (:reading-key "Alt+b"))
    (logic:rule (:reading-key "Alt+f"))
    ;; with Shift they select
    (logic:rule (:reading-key "Shift+ArrowLeft"))
    (logic:rule (:reading-key "Shift+ArrowRight"))
    (logic:rule (:reading-key "Shift+ArrowUp"))
    (logic:rule (:reading-key "Shift+ArrowDown"))
    (logic:rule (:reading-key "Shift+Home"))
    (logic:rule (:reading-key "Shift+End"))
    (logic:rule (:reading-key "Ctrl+Shift+ArrowLeft"))
    (logic:rule (:reading-key "Ctrl+Shift+ArrowRight"))
    (logic:rule (:reading-key "Alt+Shift+ArrowLeft"))
    (logic:rule (:reading-key "Alt+Shift+ArrowRight"))
    (logic:rule (:kept ?h ?a) :- (:read-only ?h) (:changing ?a))
    (logic:rule (:no-edit ?h) :- (:read-only ?h) (:paste 1))
    (logic:rule (:no-edit ?h) :- (:read-only ?h) (:key ?c) (not (:reading-key ?c)))
    ;; (:surface-binding KIND CHORD ACTION): CHORD while a surface of KIND is on top
    (logic:rule (:surface-binding :dialog "Escape" :close))
    (logic:rule (:surface-binding :menu "Escape" :close-menu))
    (logic:rule (:surface-binding :menu "F10" :close-menu))
    (logic:rule (:surface-binding :menu "ArrowDown" :focus-next))
    (logic:rule (:surface-binding :menu "ArrowUp" :focus-previous))
    (logic:rule (:surface-binding :menu "ArrowRight" :menu-next))
    (logic:rule (:surface-binding :menu "ArrowLeft" :menu-previous))
    ;; (:global CHORD ACTION): the target is the app (0)
    (logic:rule (:global "Tab" :focus-next))
    (logic:rule (:global "Shift+Tab" :focus-previous))
    (logic:rule (:window-global "F6" :window-next))
    (logic:rule (:window-global "Shift+F6" :window-previous))
    (logic:rule (:window-global "F10" :menu-bar))
    (logic:rule (:window-global "F9" :tray))
    (logic:rule (:global "Ctrl+c" :close-window))
    (logic:rule (:global "PageDown" :scroll-down))
    (logic:rule (:global "PageUp" :scroll-up))
    (logic:rule (:global "Shift+F10" :context-menu))
    (logic:rule (:global "F8" :context-menu))
    ;; (:mouse-binding KIND BUTTON ACTION): a press of BUTTON on a node of KIND
    (logic:rule (:mouse-binding :button :left :click))
    (logic:rule (:mouse-binding :submit-button :left :click))
    (logic:rule (:mouse-binding :menu-item :left :click))
    (logic:rule (:mouse-binding :menu :left :open-menu))
    (logic:rule (:mouse-binding :tray :left :tray))
    (logic:rule (:mouse-binding :checkbox :left :check))
    (logic:rule (:mouse-binding :details :left :toggle))
    (logic:rule (:mouse-binding :tabs :left :point))
    (logic:rule (:mouse-binding :table :left :point))
    (logic:rule (:mouse-binding :alert :left :point))
    (logic:rule (:mouse-binding :text-input :left :focus))
    (logic:rule (:mouse-binding :textarea :left :focus))
    (logic:rule (:mouse-binding :number-input :left :focus))
    (logic:rule (:mouse-binding :date-input :left :focus))
    (logic:rule (:mouse-binding :select-input :left :focus))
    (logic:rule (:mouse-binding :file-chooser :left :focus))
    (logic:rule (:mouse-binding :link :left :click))
    (logic:rule (:mouse-binding :switch :left :check))
    (logic:rule (:mouse-binding :slider :left :choose-at))
    (logic:rule (:mouse-binding :radio-group :left :choose-at))
    (logic:rule (:mouse-binding :listbox :left :focus))
    (logic:rule (:mouse-binding :tree :left :focus))
    (logic:rule (:mouse-binding :option :left :point))
    (logic:rule (:mouse-binding :tree-item :left :point))
    (logic:rule (:mouse-binding :combobox :left :point))
    (logic:rule (:mouse-binding :scroll :left :focus))
    (logic:rule (:mouse-binding :split :left :focus))
    (logic:rule (:global-mouse :wheel-up :scroll-up))
    (logic:rule (:global-mouse :wheel-down :scroll-down))
    (logic:rule (:global-mouse :right :context-menu))
    ;; a global binding that a modal surface stops
    (logic:rule (:intent 50 ?a 0) :- (:key ?c) (:window-global ?c ?a) (not (:modal 1)))
    ;; ---- hidden and off are inherited ----
    (logic:rule (:hidden ?h) :- (:node ?h ?k) (not (:visible ?h)))
    (logic:rule (:hidden ?h) :- (:child ?p ?h) (:hidden ?p))
    (logic:rule (:hidden ?h) :- (:child ?d ?h) (:node ?d :details) (not (:expanded ?d)))
    (logic:rule (:hidden ?h) :- (:child ?d ?h) (:node ?d :tree-item) (not (:expanded ?d)))
    (logic:rule (:off ?h) :- (:node ?h ?k) (not (:enabled ?h)))
    (logic:rule (:off ?h) :- (:child ?p ?h) (:off ?p))
    ;; ---- surfaces and the one on top ----
    (logic:rule (:surface ?h 10) :- (:current ?h))
    (logic:rule (:surface ?h ?r)
     :- (:current ?w) (:child ?w ?h) (:node ?h ?k) (:overlay-kind ?k ?r) (:visible ?h))
    (logic:rule (:surface ?h 50) :- (:open ?h))
    (logic:rule (:is-surface ?h) :- (:surface ?h ?r))
    (logic:rule (:top-rank ?r) :- (aggregate :max ?r ?x (:surface ?y ?x)))
    (logic:rule (:top-candidate ?h ?n) :- (:top-rank ?r) (:surface ?h ?r) (:position ?h ?n))
    (logic:rule (:top-position ?n) :- (aggregate :max ?n ?x (:top-candidate ?y ?x)))
    (logic:rule (:top ?h) :- (:top-position ?n) (:top-candidate ?h ?n))
    (logic:rule (:modal 1) :- (:top ?s) (:node ?s ?k) (:overlay-kind ?k ?r))
    (logic:rule (:within ?s ?h) :- (:is-surface ?s) (:child ?s ?h) (not (:is-surface ?h)))
    (logic:rule (:within ?s ?h) :- (:within ?s ?p) (:child ?p ?h) (not (:is-surface ?h)))
    (logic:rule (:in-closed ?h) :- (:node ?m :menu) (not (:open ?m)) (:child ?m ?h))
    (logic:rule (:in-closed ?h) :- (:in-closed ?p) (:child ?p ?h))
    ;; ---- focus ----
    (logic:rule (:focusable ?h)
     :- (:top ?s) (:within ?s ?h) (:node ?h ?k) (:focus-kind ?k)
     (not (:hidden ?h)) (not (:off ?h)) (not (:in-closed ?h)))
    ;; the row of a nested menu in an open menu
    (logic:rule (:focusable ?h)
     :- (:top ?s) (:node ?s :menu) (:child ?s ?h) (:node ?h :menu)
     (not (:hidden ?h)) (not (:off ?h)))
    (logic:rule (:focusable ?s) :- (:top ?s) (:node ?s ?k) (:self-focus-kind ?k))
    (logic:rule (:focus-order ?n ?h) :- (:focusable ?h) (:position ?h ?n))
    ;; ---- intents ----
    (logic:rule (:intent 20 ?a ?h)
                :- (:key ?c) (:focus ?h) (:node ?h ?k) (:binding ?k ?c ?a)
                (not (:kept ?h ?a)) (not (:replaced ?h ?c)))
    (logic:rule (:intent 20 :edit ?h)
     :- (:paste 1) (:focus ?h) (:node ?h ?k) (:text-kind ?k) (not (:no-edit ?h)))
    (logic:rule (:intent 20 ?a ?h)
     :- (:mouse ?b ?h) (:node ?h ?k) (:mouse-binding ?k ?b ?a)
     (not (:hidden ?h)) (not (:off ?h)) (not (:kept ?h ?a)))
    ;; a press on a read-only checkbox gives it the focus, as on a text field
    (logic:rule (:intent 20 :focus ?h)
     :- (:mouse ?b ?h) (:node ?h ?k) (:mouse-binding ?k ?b ?a) (:kept ?h ?a)
     (not (:hidden ?h)) (not (:off ?h)))
    (logic:rule (:intent 20 ?a ?h)
                :- (:key ?c) (:focus ?h) (:mode ?h ?m) (:node ?h ?k)
                (:mode-binding ?k ?m ?c ?a) (not (:kept ?h ?a)))
    (logic:rule (:intent 25 ?a ?s)
                :- (:key ?c) (:top ?s) (:node ?s ?k) (:surface-binding ?k ?c ?a)
                (not (:held ?s ?a)))
    (logic:rule (:held ?s :close) :- (:firm ?s))
    ;; ---- popovers, and what a press outside closes ----
    (logic:rule (:showing ?h)
                :- (:top ?s) (:within ?s ?h) (:node ?h :popover) (not (:hidden ?h)))
    (logic:rule (:showing ?h) :- (:top ?h) (:node ?h :dialog))
    (logic:rule (:showing ?h) :- (:open ?h))
    ;; Escape: the popover in front, the last in tree order
    (logic:rule (:escapable ?h ?n)
                :- (:showing ?h) (:node ?h :popover) (not (:firm ?h)) (:position ?h ?n))
    (logic:rule (:escaped ?n) :- (aggregate :max ?n ?x (:escapable ?y ?x)))
    (logic:rule (:intent 22 :close ?h) :- (:key "Escape") (:escaped ?n) (:escapable ?h ?n))
    (logic:rule (:holds ?h ?h) :- (:light ?h))
    (logic:rule (:holds ?h ?a) :- (:light ?h) (:anchor ?h ?a))
    (logic:rule (:holds ?h ?c) :- (:holds ?h ?p) (:child ?p ?c))
    (logic:rule (:dismissed ?h)
                :- (:mouse :left ?m) (:light ?h) (:showing ?h) (not (:holds ?h ?m)))
    (logic:rule (:typing 1) :- (:plain 1) (:focus ?h) (:node ?h ?k) (:text-kind ?k))
    (logic:rule (:in-window ?w ?h) :- (:node ?w :window) (:child ?w ?h))
    (logic:rule (:in-window ?w ?h) :- (:in-window ?w ?p) (:child ?p ?h))
    (logic:rule (:elsewhere ?h) :- (:in-window ?w ?h) (not (:current ?w)))
    (logic:rule (:intent 30 :click ?h)
     :- (:key ?c) (:shortcut ?h ?c) (not (:typing 1)) (not (:modal 1))
     (not (:hidden ?h)) (not (:off ?h)) (not (:elsewhere ?h)))
    (logic:rule (:intent 40 :shortcut 0)
     :- (:key ?c) (:subscribed ?c) (not (:typing 1)))
    (logic:rule (:intent 50 ?a 0) :- (:key ?c) (:global ?c ?a))
    (logic:rule (:intent 50 ?a 0) :- (:mouse ?b ?h) (:global-mouse ?b ?a))
    (logic:rule (:intent 60 :edit ?h)
     :- (:key ?c) (:focus ?h) (:node ?h ?k) (:text-kind ?k) (not (:no-edit ?h))))
  "The default rules of the terminal backend (file header).")

(defun ui-tui-rules ()
  "A fresh list of the default rules, as logic-protocol rule forms (file header)."
  (copy-tree +rules+))
