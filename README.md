# ui-backend-tui

A terminal backend for [ui-protocol](https://github.com/egao1980/ui-protocol): the same
`ui-init` / `ui-update` / `ui-view` program that opens a window on the webview or IUP
backends runs in a terminal, drawn in cells through
[tui-protocol](https://github.com/egao1980/tui-protocol).

Status: **0.4.0, implemented**. The whole contract suite passes (296 tests; the gallery
probes: 7 of 7 programs equal the headless snapshot after every commit).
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
  blocks, key-value lists, buttons, checkboxes, selects and the text fields.
- `chart`, `drawing-view` and raw HTML have none: `backend-supports-p` says so and
  ui-protocol signals `ui-unsupported-node` with `use-placeholder` and `skip-node`.
- Keys and mouse become node events through one logic-protocol rule set that is data:
  `(ui-tui-rules)` returns it, `make-ui-tui-backend :rules` replaces or extends it.
- Agents drive it as any backend: `ui-tree`, `ui-act`, `ui-wait-for`, and `ui-capture`,
  which returns the node's rows of text.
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

## Tests

```sh
cl-repo test
```

MIT.
