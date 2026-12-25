# emash-core

Shared, TUI-first Emacs frontend and local MCP delegation core for AI harness clients.

## Clients

- [dsh-emash](https://github.com/pandaye/dsh-emash) — DeepSeek Harness (`dsh web`) HTTP/WebSocket client
- [codex-emash](https://github.com/pandaye/codex-emash) — Codex CLI (`codex app-server`) JSON-RPC client
- [agy-emash](https://github.com/pandaye/agy-emash) — Antigravity CLI (`agy acp --stdio`) ACP client
- [codebuddy-emash](https://github.com/pandaye/codebuddy-emash) — CodeBuddy CLI (`codebuddy --acp`) ACP client

## Modules

- `emash-ui.el` — terminal-safe faces, marker-indexed collapsible fragments, width-change-only re-render on window resize, viewport anchor preservation, `M-,` xref file jump, and optional Hyperbole integration
- `emash-markdown.el` — zero-dependency TUI Markdown highlighter with CJK-accurate Unicode tables and nested lists
- `emash-transcript.el` — user blocks, thinking fragments, 50ms coalesced streaming with Markdown previews after a 500ms pause, `Copy` + token footer, LCS unified diffs, and shared tool cards (the newest thinking/tool fragment folds once above 20 body lines (customize `emash-process-auto-fold-lines`, nil disables this limit), otherwise starts expanded and folds when the reply or the next block starts; tool JSON arguments render one key per line; card titles are truncated and long shell commands hang under the `$ ' prompt at display time, so both follow the window width; reasoning deltas are timer-coalesced so long thinking streams do not freeze the buffer)
- `emash-composer.el` — `❯ ` editable composer, prompt history, `/` command & `@` file CAPF, safety rules, and non-intrusive interaction queue
- `emash-session.el` — Recents + `cwd`-grouped session list view
- `emash-chat.el` — base `emash-mode` major mode and keymap
- `emash-agent.el` — background delegated session lifecycle, round queueing, pending question exposure/answering, and finished buffer pruning (`emash-agent-max-finished-buffers`, `M-x emash-agent-cleanup`)
- `emash-mcp.el` — local Unix-socket MCP server exposing delegation tools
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

## Optional local delegation

Set `emash-agent-allowed-roots` and `emash-agent-profiles` (both empty by
default). Set the roots option to `t` to allow all existing local directories
or supply a list of directory trees to restrict delegation.
Run `M-x emash-mcp-start` with a new socket inside a private 0700
directory. Each trusted local client runs `socat STDIO UNIX-CONNECT:/absolute/path`
as an MCP stdio server. OpenSSL generates opaque task IDs. Keep
`emash-agent-confirm` enabled for shared clients. Use `C-c C-a` to approve
permissions in Emash. Pending `question` interactions are returned in `wait`
so the delegator can answer them via `answer` or ask the user. The optional
[dispatch skill](skills/emash-dispatch/SKILL.md) describes the review cycle.

| Tool | Example arguments |
|---|---|
| list_agents | `{}` |
| delegate | `{"agent":"codex-reviewer","cwd":"/project","task":"Review the diff"}` |
| wait | `{"task_id":"<id>","round":1,"timeout_seconds":20}` |
| send | `{"task_id":"<id>","message":"Recheck the fix"}` |
| answer | `{"task_id":"<id>","interaction_id":"<qid>","answers":[{"id":"q1","selected":["Yes"]}]}` |
| cancel | `{"task_id":"<id>"}` |

Use the returned round for each wait (0–30 seconds, default 30). A timeout
returns current state. Follow-ups queue on the same session. Anyone with
the ID can send, answer pending questions, or cancel. `answer` only handles
question interactions (or `reject: true`) and never approves permissions.
Codex requires read-only access and DSH requires a trusted workspace-write
preset with manual approval. The directory list controls launch only. Save
files before review. Cancel does not undo edits. Finished non-visible
delegated buffers are pruned past `emash-agent-max-finished-buffers`
(default `8`, `nil` keeps all); run `M-x emash-agent-cleanup` to clean
manually (with `C-u` to include visible buffers).
`M-x emash-mcp-stop` drops connections, keeping tasks until Emacs exits.
