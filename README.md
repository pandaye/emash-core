# emash-core

Shared, TUI-first Emacs frontend library for AI harness clients (`agy-emash`, `dsh-emash`, etc.).

## Modules

- `emash-ui.el` — terminal-safe faces, marker-indexed collapsible fragments, width-following re-render on window resize, viewport anchor preservation, `M-,` xref file jump, and optional Hyperbole integration
- `emash-markdown.el` — zero-dependency TUI Markdown highlighter with CJK-accurate Unicode tables and nested lists
- `emash-transcript.el` — user blocks, thinking fragments, 50ms coalesced streaming with Markdown previews after a 500ms pause, `Copy` + token footer, LCS unified diffs, and shared tool cards (the newest thinking/tool fragment folds once above 20 body lines (customize `emash-process-auto-fold-lines`, nil disables this limit), otherwise starts expanded and folds when the reply or the next block starts; tool JSON arguments render one key per line; card titles are truncated and long shell commands hang under the `$ ' prompt at display time, so both follow the window width; reasoning deltas are timer-coalesced so long thinking streams do not freeze the buffer)
- `emash-composer.el` — `❯ ` editable composer, prompt history, `/` command & `@` file CAPF, safety rules, and non-intrusive interaction queue
- `emash-session.el` — Recents + `cwd`-grouped session list view
- `emash-chat.el` — base `emash-mode` major mode and keymap
- `emash-core.el` — library entrypoint

## Approval and completion

Approval defaults to manual. Use `C-u C-c C-t` to select `rules` for the
current chat. It allows read-only tool names and simple literal commands
from the configured list. Edits, writes and shell expressions require review
by default under `rules`. Plain `C-c C-t` still toggles the broader `all-safe`
denylist policy.

`@` completion uses the project file list when available. New input can
interrupt enumeration. If project lookup fails, the directory scan stops at
`emash-composer-max-files` and skips VCS metadata and symlinked directories.

## Verification

```bash
bash scripts/verify.sh
```
