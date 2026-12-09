# emash-core

Shared, TUI-first Emacs frontend library for AI harness clients (`agy-emash`, `dsh-emash`, etc.).

## Modules

- `emash-ui.el` — terminal-safe faces, O(1) collapsible fragment upserts, width-following re-render on window resize, viewport anchor preservation, `M-,` xref file jump, and optional Hyperbole integration
- `emash-markdown.el` — zero-dependency TUI Markdown highlighter with CJK-accurate Unicode tables and nested lists
- `emash-transcript.el` — user blocks, thinking fragments, 50ms coalesced streaming, `Copy` + token footer, LCS unified diffs, and shared tool cards (the newest thinking/tool fragment auto-expands and folds when the reply or the next block starts; tool JSON arguments render one key per line; card titles are truncated and long shell commands hang under the `$ ' prompt at display time, so both follow the window width; reasoning deltas are timer-coalesced so long thinking streams do not freeze the buffer)
- `emash-composer.el` — `❯ ` editable composer, prompt history, `/` command & `@` file CAPF, safety rules, and non-intrusive interaction queue
- `emash-session.el` — Recents + `cwd`-grouped session list view
- `emash-chat.el` — base `emash-mode` major mode and keymap
- `emash-core.el` — library entrypoint

## Verification

```bash
bash scripts/verify.sh
```
