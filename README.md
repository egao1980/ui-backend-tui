# ui-backend-tui

A terminal backend for [ui-protocol](https://github.com/egao1980/ui-protocol): the same
`ui-init` / `ui-update` / `ui-view` program that opens a window on the webview or IUP
backends runs in a terminal, drawn in cells through
[tui-protocol](https://github.com/egao1980/tui-protocol).

Status: **contract**. The package, the signatures, the rule data (`src/rules.lisp`) and the
Rove tests are final; the functions signal "not implemented" until the U6 slice is solved.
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
- The tests need no console on any OS: they run on the in-memory terminal of
  `tui-backend-terminal` and on a scripted terminal.

## Tests

```sh
cl-repo test
```

MIT.
