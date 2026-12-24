# ui-backend-tui

A terminal backend for [ui-protocol](https://github.com/egao1980/ui-protocol): the same
`ui-init` / `ui-update` / `ui-view` program that opens a window on the webview or IUP
backends runs in a terminal, drawn in cells through
[tui-protocol](https://github.com/egao1980/tui-protocol).

Status: skeleton. The contract is the section "Terminal backend rules" of the cl-stack
brief [`docs/capabilities/ui.md`](https://github.com/egao1980/cl-stack/blob/main/docs/capabilities/ui.md)
and the Rove tests under `tests/`.

```sh
cl-repo test
```

MIT.