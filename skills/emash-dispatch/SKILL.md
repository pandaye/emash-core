---
name: emash-dispatch
description: Use only when the user explicitly asks to delegate implementation or review to another Emash agent, including follow-up review.
---

# Emash 协作

只有用户明确要求跨 Agent 协作时才派发。普通问答直接处理。收到委派的子会话不得再委派。只使用 emash 的五个 MCP 工具，禁止通过 Elisp 执行、代批或修改配置绕过权限。

1. 调用 `list_agents`，从返回值选择用户要求的角色。若角色缺失或权限不合适，说明原因并停止派发。模型、思考强度和权限由用户的 Profile 决定。
2. 用 `delegate(agent, cwd, task, title)` 指定工程的实际本地绝对目录、目标文件、范围、禁止事项和验收标准。发送必要上下文，省略密钥、完整聊天和推理。双方共享磁盘，写入期间避免修改同一文件，评审期间保持文件稳定。
3. 保存返回的 `task_id` 和 `round`。用 `wait(task_id, round, timeout_seconds)` 等待至多 30 秒。遇到 starting、running、queued 或 cancelling，继续等待原轮次。出现 waiting-user 或 blocked_by 时提醒用户在 Emash 按 C-c C-a，等用户处理后再查。超时或连接中断时按原 ID 查询，禁止重复派发。用户要求终止时用 `cancel(task_id)`，核对终态和已写入的文件。
4. completed 仅表示收到答复。逐项检查差异、复现证据和测试结果。用户希望集中评审时可合并关联变更。若测试失败、存在阻塞项或验证缺失，明确说明验收未通过。
5. DSH 主导时，要求 Codex 只读评审并按严重度给出文件、行号、依据和验证缺口。自行核实并修订。通过 `send(task_id, message)` 向原评审会话发送修改摘要、测试证据和复查范围，再等待返回的新轮次。
6. Codex 主导时，委派 DSH 实现。亲自检查磁盘差异和测试，必要时向原 DSH 会话 send 修订要求并等待新轮次，再独立验收。无需复审时可直接报告结果。
7. failed、cancelled、争议或反复无进展时停止，说明已做的改动和未决项。向用户报告结论、验证证据和剩余风险。
