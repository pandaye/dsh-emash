# dsh-emash

A **TUI-first** Emacs client for **DeepSeek Harness (`dsh web`)** built on [`emash-core`](https://github.com/pandaye/emash-core).

Requires **Emacs 28.1+** and **`emash-core`**.

## Design

- **Terminal Emacs (`emacs -nw`) first**: shared UI, Markdown tables/lists, collapsible cards, composer, and session views live in `emash-core`.
- **Direct `dsh web` backend transport** (`dsh-emash-dsh.el`):
  - Auto-probes / auto-starts `dsh web --no-open`, exchanges launch token, maintains `dsh-auth-*` session cookies
  - Unary Remote RPC (`POST /api/<namespace>/<method>`) + pure-Elisp RFC 6455 WebSocket multiplexer over `/api/remote.mux`
- **Shared `emash-mode` UX**: derives `dsh-emash-mode` from `emash-mode`, with input-scoped Undo, non-intrusive waterfall approvals/questions, smart viewport following, and `M-,` xref return.

## Quick Start

```elisp
(use-package emash-core
  :vc (:url "https://github.com/pandaye/emash-core.git" :branch "main" :rev "main"))

(use-package dsh-emash
  :vc (:url "https://github.com/pandaye/dsh-emash.git" :branch "main" :rev "main")
  :after emash-core
  :custom
  (dsh-emash-default-agent-preset "terse")
  :commands (dsh-emash dsh-emash-new-session dsh-emash-open-web dsh-emash-disconnect dsh-emash-answer-permission))
```

Or clone both manually and add to `load-path`:

```elisp
(add-to-list 'load-path "~/path/to/emash-core")
(add-to-list 'load-path "~/path/to/dsh-emash")
(require 'dsh-emash)
```

Run `M-x dsh-emash` to open the session list, or `M-x dsh-emash-new-session` to start chatting immediately.

## Keybindings

### Session List (`*dsh-emash-sessions*`)

| Key | Action |
|---|---|
| `RET` | Open / replay session (`session/follow`) |
| `c` | Create new session in directory at point |
| `r` | Rename session |
| `a` | Archive session |
| `w` | Open `dsh` web UI in browser |
| `g` | Refresh session list |
| `q` | Quit window |

### Chat Buffer (`dsh-emash-mode`, derived from `emash-mode`)

| Key | Action |
|---|---|
| `C-c C-c` | Send prompt (`queue`; `C-u C-c C-c` steers when busy; empty while busy cancels) |
| `C-c C-b` | Cancel running turn |
| `C-c C-a` | Review & answer queued approval or question (`M-x dsh-emash-answer-permission` globally) |
| `C-c C-t` | Toggle per-chat auto-approve (`off` ↔ `all-safe`; `C-u C-c C-t` picks policy) |
| `C-c C-m` | Switch model (`session/selectModel`) |
| `C-c C-e` | Switch reasoning effort (`session/selectModel`) |
| `C-c C-p` | Switch permission preset (`permissionPresets/catalog`) |
| `C-c C-l` | Open session list |
| `C-c C-r` | Reload current session (`C-u C-c C-r` loads fuller history) |
| `C-c C-w` | Open `dsh` web UI in browser |
| `C-c >` | Jump to composer bottom |
| `M-p` / `M-n` | Recall previous / next prompt |
| `TAB` | Complete `/` commands/skills or `@` workspace files (or toggle card fold) |
| `RET` | Toggle folded card or open `file://` link (`M-,` returns) |

## Architecture

```text
dsh-emash/
├── dsh-emash-dsh.el       # HTTP RPC, cookie auth & WebSocket mux (`/api/remote.mux`)
├── dsh-emash.el           # Entrypoint, `dsh-emash-mode' (`emash-mode'), event/stream mapping
├── test/dsh-emash-test.el # Offline ERT unit tests against `emash-core'
└── scripts/verify.sh      # Byte-compile, clean-load, and ERT test gate
```

## Verification (Offline)

```sh
bash scripts/verify.sh
```
