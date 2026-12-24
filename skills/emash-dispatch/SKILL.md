---
name: emash-dispatch
description: 查询 Emash 可用角色，按用户指定的分工向 Codex 或 DSH（DeepSeek）委派任务，跟进或取消已有任务。
---

# Emash 协作

## 选择操作

- **查询角色**：调用 `list_agents`（DSH 中为 `mcp__emash__list_agents`），报告可用角色和权限后结束。
- **新委派**：仅在用户明确要求跨 Agent 协作时，先用 `list_agents` 匹配指定角色和所需权限。角色缺失或权限不符时说明原因并停止。匹配后调用 `delegate`，传入角色名、本地工作目录的绝对路径和任务说明。只传必要的上下文，不传密钥或完整对话。
- **跟进已有任务**：沿用原 `task_id`。查进度用 `wait`，继续同一会话用 `send`，用户要求终止时用 `cancel`。取消会丢弃排队消息，已写入的改动仍需核对。

模型、思考强度和权限由用户的 Profile 决定。子会话不得再次委派。协作只走 Emash MCP，无需查找本机 CLI。不要代替用户审批，也不要运行 Elisp 或修改配置来绕过权限。

## 等待当前轮次

多个会话操作同一工作目录时，文件改动彼此可见。避免同时修改同一文件。

保存 `delegate` 或 `send` 返回的 `task_id` 和 `round`，用 `wait(task_id, round, timeout_seconds)` 查询该轮，每次最多 30 秒。超时或断线后按原标识继续查询，避免重复派发。

| 返回状态 | 下一步 |
|---|---|
| `waiting-user`（`reason: "input-needed"` 且含 `interactions`） | 读取 `interactions` 中的问题与选项：若结合已知需求/代码库即可确定答案，直接调用 `answer(task_id, interaction_id, answers)`（或 `reject: true`）后继续 `wait`；若涉及用户偏好、需求取舍或不确定决策，先向用户确认，再调用 `answer` 或提示用户在 Emash 按 `C-c C-a`。 |
| `waiting-user`（`reason: "permission"`）或含 `blocked_by` | 权限审批只能由用户处理：提醒用户在 Emash 按 `C-c C-a`，待用户处理后再查原轮次。若 `blocked_by` 含 `interactions` 提问，可按上一行先处理问题。 |
| `starting`、`running`、`queued`、`cancelling` | 继续等待该轮。 |
| `failed`、`cancelled` | 停止等待，核对已有改动，报告原因和未完成项。 |
| `completed` | 本轮已结束。根据用户的目标和分工判断结果是否充分。需要继续时，用 `send(task_id, message)` 并等待返回的新轮次。 |
