;;; emash-core.el --- Shared TUI-first frontend and local MCP delegation core for emash clients -*- lexical-binding: t; -*-

;; Author: emash contributors
;; Version: 0.1.0
;; Package-Requires: ((emacs "28.1"))
;; Keywords: tools, ai
;; URL: https://github.com/pandaye/emash-core

;;; Commentary:
;; `emash-core' provides the shared, backend-agnostic TUI-first frontend
;; and local MCP delegation core used by AI harness clients (`dsh-emash',
;; `codex-emash', `agy-emash', `codebuddy-emash'):
;; - `emash-ui'         — terminal-safe faces, collapsible fragments, Hyperbole
;; - `emash-markdown'   — zero-dependency Markdown + CJK table renderer
;; - `emash-transcript' — user blocks, thinking, 50ms streaming, LCS diff, footer
;; - `emash-composer'   — `❯ ' input, history, CAPFs, safety rules & queue
;; - `emash-session'    — Recents + cwd-grouped session list view
;; - `emash-chat'       — base `emash-mode' major mode and keymap
;; - `emash-agent'      — delegated session lifecycle, question answering, pruning
;; - `emash-mcp'        — local Unix-socket MCP server for delegation tools

;;; Code:

(require 'emash-ui)
(require 'emash-markdown)
(require 'emash-transcript)
(require 'emash-composer)
(require 'emash-session)
(require 'emash-chat)
(require 'emash-agent)
(require 'emash-mcp)

;;;###autoload
(defun emash-core-reload ()
  "Reload all local `emash-core' modules and refresh default faces."
  (interactive)
  (let* ((dir (file-name-directory (or (locate-library "emash-core.el")
                                       (locate-library "emash-core")
                                       (user-error "Cannot locate emash-core source"))))
         (files '("emash-ui.el"
                  "emash-markdown.el"
                  "emash-transcript.el"
                  "emash-composer.el"
                  "emash-session.el"
                  "emash-chat.el"
                  "emash-agent.el"
                  "emash-mcp.el"
                  "emash-core.el")))
    (dolist (face (face-list))
      (when (string-prefix-p "emash-" (symbol-name face))
        (put face 'face-defface-spec nil)))
    (dolist (f files)
      (load (expand-file-name f dir) nil t))
    (dolist (face (face-list))
      (when (string-prefix-p "emash-" (symbol-name face))
        (face-spec-recalc face nil)))
    (dolist (buf (buffer-list))
      (when (buffer-live-p buf)
        (with-current-buffer buf
          (when (derived-mode-p 'emash-mode)
            (force-mode-line-update)))))
    (message "Reloaded emash-core from %s" dir)))

(provide 'emash-core)
;;; emash-core.el ends here
