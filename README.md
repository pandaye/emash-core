# emash-core

Shared, TUI-first Emacs frontend library for AI harness clients (`agy-emash`, `dsh-emash`, etc.).

## Modules

- `emash-ui.el` — terminal-safe faces, O(1) collapsible fragment upserts, viewport anchor preservation, `M-,` xref file jump, and optional Hyperbole integration
- `emash-markdown.el` — zero-dependency TUI Markdown highlighter with CJK-accurate Unicode tables and nested lists
- `emash-transcript.el` — user blocks, thinking fragments, 50ms coalesced streaming, `Copy` + token footer, LCS unified diffs, and shared tool cards
- `emash-composer.el` — `❯ ` editable composer, prompt history, `/` command & `@` file CAPF, safety rules, and non-intrusive interaction queue
- `emash-session.el` — Recents + `cwd`-grouped session list view
- `emash-chat.el` — base `emash-mode` major mode and keymap
- `emash-ibuffer.el` — unified `M-x emash-ibuffer` (`*Emash-Ibuffer*`) session manager across all backends & live buffers
- `emash-core.el` — library entrypoint

## Verification

```bash
bash scripts/verify.sh
```
