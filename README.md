# dsh-emash

A thin, **TUI-first** Emacs frontend for [DeepSeek Harness](https://github.com/deepseek-ai/deepseek-harness) (`dsh`), combining the terminal-first UI and keyboard-centric interaction from [`agy-emash`](../agy-emash) with the `dsh web` HTTP/RPC + WebSocket backend protocol from `dsh-emacs`.

Requires **Emacs 28.1+** with **zero third-party Emacs package dependencies**.

## Design Goals

- **Terminal Emacs (`emacs -nw`) first**: no SVG, image, posframe, or Nerd Font PUA dependencies; clean Unicode/ASCII fallbacks (`┃`, `┆`, `●`, `✶`, `▸`/`▾`), native `completing-read`, and standard `completion-at-point`.
- **`dsh web` transport**: auto-probes/starts `dsh web --no-open`, exchanges launch tokens (`/?token=...` → `dsh-auth-*` cookie), calls unary `/api/<namespace>/<method>` RPCs, and multiplexes `session/follow`, `session/control`, `workspace/follow`, and `$events` over `/api/remote.mux`.
- **Keyboard-centric UX**:
  - Input-scoped Undo (transcript writes never pollute `buffer-undo-list`)
  - Typing from the read-only transcript automatically jumps to the `❯ ` composer
  - Viewport following that never yanks you down while reading older history
  - Collapsible thinking & tool call cards (`RET`/`TAB`) with `M-,` xref return navigation
  - Non-intrusive approval & question queuing (`C-c C-a`) with per-chat auto-approve rules (`C-c C-t`)

## Quick Start

1. Make sure `dsh` is installed (`npm install -g @deepseek-ai/dsh`) or set `dsh-emash-base-url` to a running `dsh web` server.
2. Add `dsh-emash` to `load-path`:

```elisp
(add-to-list 'load-path "~/avalon/dsh-emash")
(require 'dsh-emash)
```

3. Run `M-x dsh-emash` to open the session list, or `M-x dsh-emash-new-session` to start chatting immediately.

## Keybindings

### Session List (`*dsh-emash-sessions*`)

| Key | Action |
|---|---|
| `RET` | Open session (`session/follow`) |
| `c` | Create new session in the directory at point |
| `r` | Rename session at point |
| `a` | Archive session at point |
| `w` | Open `dsh web` in browser |
| `g` | Refresh session list (`session/list`) |
| `q` | Quit window |

### Chat Buffer (`dsh-emash-mode`)

| Key | Action |
|---|---|
| `C-c C-c` | Send prompt (queue if busy, `C-u` to steer, cancel if busy with empty input) |
| `C-c C-b` | Cancel running turn (`session/cancel`) |
| `C-c C-a` | Review & answer queued approval or question (`$events/result`) |
| `C-c C-t` | Toggle per-chat auto-approve (`off` ↔ `all-safe`; `C-u` picks `off`/`rules`/`all-safe`/`all`) |
| `C-c C-m` | Switch model (`session/modelCatalog` + `session/selectModel`) |
| `C-c C-e` | Switch reasoning effort (`session/selectModel`) |
| `C-c C-p` | Switch permission preset (`permissionPresets/catalog`) |
| `C-c C-l` | Open session list |
| `C-c C-r` | Reload current session (`C-u C-c C-r` loads fuller history) |
| `C-c >` | Jump to composer bottom |
| `M-p` / `M-n` | Recall previous / next prompt |
| `TAB` | Complete `/` commands & skills or `@` workspace files (or toggle fold on card header) |
| `RET` | Toggle fold on card header, or open `file://` link (`M-,` returns) |
| `o` | On a tool card header with a file location, open the file (`M-,` returns) |

## Architecture

```text
dsh-emash/
├── dsh-emash-dsh.el       # dsh server lifecycle, auth cookie, HTTP RPC, WS /api/remote.mux
├── dsh-emash-ui.el        # TUI faces, atomic collapsible fragments, xref navigation
├── dsh-emash-markdown.el  # Terminal-safe Markdown highlighter & clickable links
├── dsh-emash-render.el    # dsh event / assistant-stream renderer & mode-line status
├── dsh-emash-input.el     # `❯ ' composer, history, CAPF (`/' & `@'), waterfall interactions
├── dsh-emash-session.el   # Session list buffer grouped by cwd with Recents
├── dsh-emash.el           # Entrypoint, `dsh-emash-mode`, and interactive commands
├── test/dsh-emash-test.el # Offline ERT unit tests (mocked RPC & mux frames)
└── scripts/verify.sh      # Byte-compile, clean-load, and ERT test gate
```

## Verification (Offline)

```sh
bash scripts/verify.sh
```
