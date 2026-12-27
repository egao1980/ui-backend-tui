# ui-backend-tui

A terminal backend for [ui-protocol](https://github.com/egao1980/ui-protocol): the same
`ui-init` / `ui-update` / `ui-view` program that opens a window on the webview or IUP
backends runs in a terminal, drawn in cells through
[tui-protocol](https://github.com/egao1980/tui-protocol).

Status: **0.7.0, implemented**. The whole contract suite passes (384 tests; the gallery
probes: 9 of 9 programs equal the headless snapshot after every commit).
The contract is the section "Terminal backend rules (U6)" of the cl-stack brief
[`docs/capabilities/ui.md`](https://github.com/egao1980/cl-stack/blob/main/docs/capabilities/ui.md)
and the tests under `tests/`.

## Three ways to run a program

```lisp
;; 1. run-ui on a terminal: any tui-protocol backend (the tty of tui-backend-tty here)
(ui:run-ui (make-instance 'my-program)
           :backend (ui-backend-tui:make-ui-tui-backend
                     :terminal (tui-backend-tty:make-tty-backend)))

;; 2. hosted in a tui-protocol loop you already run
(tui:run-tui (ui-backend-tui:make-ui-tui-program (make-instance 'my-program)))

;; 3. no loop: you feed messages and draw (tests, agents, embedding)
(let* ((backend (ui-backend-tui:make-ui-tui-backend :cols 60 :rows 16 :clock :virtual))
       (run (ui:make-ui-run (make-instance 'my-program) backend)))
  (ui:ui-run-start run)
  (ui:ui-run-step run)
  (ui-backend-tui:ui-tui-input run (tui:make-key-message :key :enter))
  (ui:ui-run-step run)
  (ui-backend-tui:ui-tui-screen run))      ; => ("Counter" "Count: 1" "[ Inc ]" ...)
```

## What you get

- Every ui-protocol node that has a terminal form is drawn in cells: windows, dialogs,
  alerts, a file chooser (a path field), menu bar and menus, a tray on the status row,
  stacks, grids, cards, fieldsets, forms, details, tabs, tables, texts, badges, code
  blocks, key-value lists, buttons, checkboxes, selects and the text fields, and the wider
  vocabulary below.
- `chart`, `drawing-view` and raw HTML have none: `backend-supports-p` says so and
  ui-protocol signals `ui-unsupported-node` with `use-placeholder` and `skip-node`.
- Keys and mouse become node events through one logic-protocol rule set that is data:
  `(ui-tui-rules)` returns it, `make-ui-tui-backend :rules` replaces or extends it.
- Agents drive it as any backend: `ui-tree`, `ui-act`, `ui-wait-for`, and `ui-capture`,
  which returns the node's rows of text.
- **Layout by constraints** (0.7.0): ui-layout's `constrained` container. It is in a system of
  its own, `ui-backend-tui/layout`; a program without one does not load ui-layout.

  ```lisp
  ;; :depends-on ("ui-backend-tui/layout")
  (ui-layout:constrained
   (list (ui:text-input "name" :key "field" :label "Name") (ui:button "Save" :key "save"))
   :key "form"
   :constraints '((= (left "field") 0) (= (top "field") 0)
                  (= (right "field") (- (left "save") 8))
                  (= (right "save") (width :self)) (= (top "save") 0)))
  ```

  - Constraints are in logical pixels, a cell is 8 by 16. Each edge goes to the nearest cell, a
    half up: neighbours that share an edge neither overlap nor leave a gap.
  - A child is cut at its rectangle. A `scroll` fills the height it is given. A field takes the
    width it is given and never moves its neighbours while someone types. A container inside is at
    least as wide as its longest word: give it a width.
  - The first container of a window fills it; elsewhere, and when its window is too small, a
    container is as high as its contents.
  - The sizes are view facts of the view `:display` (`ui-layout:layout-fact-name`), so a program
    can change its layout with the width. They are told when the screen is drawn. A secret text
    counts as 8 marks, for the facts and for the places of its neighbours.
  - A layout that cannot hold keeps the last rectangles (a stack when there are none yet) and
    logs ui-layout's report as a warning, once until a layout holds again.
  - A new width takes about 1 ms for the two programs of `ui-layout/gallery`.
  - Without the system, a `constrained` container and any other subclass of `stack` is a stack;
    before 0.7.0 `ui-unsupported-node` was signalled.
- **Caret and selection of a text field** (0.6.0), for the person and for an agent.
  - Shift with an arrow, Home or End selects; typing and a paste replace the selection.
    Ctrl+z undoes, Ctrl+y or Ctrl+Shift+z does it again; a run of typed letters is one step.
    A program's own `(:shortcut "Ctrl+z" …)` goes first.
  - An agent reads `:caret` and `:selection` of a `text-input` or `textarea` in `ui-tree` and
    does `:select-text (ANCHOR CARET)` and `:insert-text STRING`. An insert goes in place of the
    selection as it is at that moment, so a letter the person typed meanwhile stays, and one
    Ctrl+z takes all of it back.
  - The indices count Lisp characters. The caret of the terminal stands between whole
    grapheme clusters: a place inside one is moved to the nearest boundary, and the tree says so.
  - A program that sets another `:value` leaves the caret at its index (before: the end), and
    the undo steps are gone.
  - A secret field tells an agent neither, and takes no `:select-text`.
- **Shortcuts above ASCII** (0.6.0). `Ctrl+é`, `Alt+ж` and the other chords of canvas-protocol
  work in `:shortcut` and in `(:shortcut CHORD MESSAGE)`, and `Mod+s` is `Ctrl+s` in a terminal.
  `?` and `!` are chords without Shift, as in a browser. What a terminal sends decides: most
  report Ctrl only with an ASCII letter, and Alt with any character.
- **A run ends with its loop** (0.6.0). A program hosted with `make-ui-tui-program` ends when
  the loop does: the input is gone, or an error went through it. Before, only `run-ui` did that.
- **The wider vocabulary** (0.5.0): see [the table](#the-wider-vocabulary).
- **A row gives way in order** (0.4.0). In a horizontal `stack` a `text` takes the width of its
  longest line, so a button after it keeps its label. When the row is too narrow the texts and
  containers shrink first, the buttons and fields last: `ui-tui-row-problem` takes `:yields`.
- **Its own engines** (0.4.0). Rows are solved by Cassowary and rules judged by Datalog whatever
  `*optimize-backend*` and `*logic-backend*` another library of the image has set.
- **Read-only fields** (0.3.0). A field with `:read-only t` takes the focus and the keys that
  move its cursor; typing, a paste, Space on a checkbox and the arrows of a select change
  nothing and send no event. The program changes the field as before. It is three relations of
  the rule set: `(:read-only H)`, `(:changing ACTION)` and `(:reading-key CHORD)`.
- **Secrets.** `:a11y (:secret t)` marks a node and everything below it (0.2.0).
  - The person at the terminal sees `•` for all text of such a node, one mark per character,
    and the caption of a field. A checkbox shows `[•]`, on or off.
  - An alert marked itself shows its button labels, to the person and in a capture; its title
    and message are marks (0.2.1). Below a secret container the labels are marks too.
  - `ui-capture` shows what `ui-tree` tells an agent of the node, and 8 marks for any other
    text. One entry stands for all pairs, rows, columns, tabs or buttons, so an agent learns
    neither the text nor its length nor how many there are.
  - Nothing here copies a field to the clipboard, and a selection made in the terminal itself
    holds the marks. `ui-tui-snapshot` is the program's own view and has the values.
- The tests need no console on any OS: they run on the in-memory terminal of
  `tui-backend-terminal` and on a scripted terminal.

## The wider vocabulary

Every node, prop and event of slice UN of ui-protocol, since 0.5.0. All of it works from the
keyboard; a press of the left button does what is natural on each.

| Node | On screen | Keys |
|------|-----------|------|
| `heading`, `separator`, `status-bar`, `item-list`, `toolbar` | text, a rule, wrapped rows, `•` or numbers | |
| `progress` | `███░░░░░░░ 30%`; `…` when the end is unknown | |
| `image`, `icon` | `▢` and the alt text; the label | |
| `link` | underlined; the status row shows the address | Enter: `:click`. The backend opens nothing itself |
| `slider` | `━━━━●───── 5` | arrows one step, Home, End |
| `switch` | `[on ]`, `[off]` | Space |
| `radio-group` | `(•) Small` | arrows |
| `scroll` | a pane of at most half the rows (all it is given in a `constrained` container), with a scroll bar | arrows, PageUp, PageDown, Home, End; the wheel; the focus is scrolled into view |
| `split` | two panes and a divider | arrows move the divider by 5% |
| `listbox`, `tree` | `✓` before a chosen row, `▸` `▾` before a branch | arrows, Home, End; Space chooses, Enter activates; ArrowRight and ArrowLeft open and close a branch |
| the same with `:selection-mode :multiple`, and `table` | | also Shift+arrows extend, Ctrl+a takes all |
| `combobox` | a field with `▾` and an open list of at most 8 rows | type to search, ArrowDown opens, Enter chooses, Escape closes the list |
| `popover` | a box at its anchor, over the flow | the focus goes in and may leave; Escape closes it |

- `:context-menu`: Shift+F10, F8 or the right button. The menu's `:open` names the node.
- `:tooltip` of the focused node is on the status row. `:error` (`! Too short`), `:description`
  and `:busy` (`…`) are lines under the node.
- `:dismiss` of a dialog or a popover: `:any` also closes on a press outside, `:none` not even
  on Escape.
- A `table` with a `:selection-mode` has a column for `✓`; there Space chooses and `s` sorts.
  Without one Space sorts, as before.
- Moving past the edge of a windowed list sends `:range` for the rows beyond, and the cursor
  goes on when they are there. A lazy tree item asks for its children when it is opened.
- **Drag and drop**: no terminal gesture. `(getf (ui:backend-capabilities backend) :drag-and-drop)`
  is `NIL`, and an agent can still `:drop`. Offer a context menu or a button for people.
  The `:on-drop-text` of a window (ui-protocol 0.23.0) never fires either: a terminal gives
  dropped text as a paste, which goes to the focused field.
- Nothing scrolls sideways: content always fits the width.
- For existing programs: `:error` and `:description` of a field, which were not shown before,
  now take lines. `backend-supports-p` is true for the classes above, so a placeholder a
  program chose for them no longer appears.

## Tests

```sh
cl-repo test
```

MIT.
