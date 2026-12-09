;;; emash-chat.el --- Base major mode and dispatchers for emash chat buffers -*- lexical-binding: t; -*-

;; Author: emash contributors
;; Version: 0.1.0
;; Package-Requires: ((emacs "28.1"))

;;; Commentary:
;; Defines `emash-mode' and backend-dispatched interactive commands shared by
;; `agy-emash-mode' and `dsh-emash-mode'.

;;; Code:

(require 'cl-lib)
(require 'project)
(require 'subr-x)
(require 'emash-ui)
(require 'emash-transcript)
(require 'emash-composer)

(defvar-local emash-chat--backend nil
  "Backend identifier string (e.g. \"agy\", \"dsh\") bound to this chat buffer.")

(defvar-local emash-chat--session-id nil
  "Backend session ID bound to this chat buffer.")

(defvar-local emash-chat--send-fn nil
  "Backend function (&optional PREFIX-ARG) invoked by `C-c C-c'.")

(defvar-local emash-chat--cancel-fn nil
  "Backend function () invoked by `C-c C-b'.")

(defvar-local emash-chat--answer-fn nil
  "Backend function () overriding `C-c C-a' when set.")

(defvar-local emash-chat--select-model-fn nil
  "Backend function () invoked by `C-c C-m'.")

(defvar-local emash-chat--select-effort-fn nil
  "Backend function () invoked by `C-c C-e'.")

(defvar-local emash-chat--select-mode-fn nil
  "Backend function () invoked by `C-c C-p'.")

(defvar-local emash-chat--sessions-fn nil
  "Backend function () invoked by `C-c C-l'.")

(defvar-local emash-chat--reload-fn nil
  "Backend function (&optional PREFIX-ARG) invoked by `C-c C-r'.")

(defvar-local emash-chat--kill-fn nil
  "Backend cleanup function () run from `kill-buffer-hook'.")

(defun emash-send-or-cancel (&optional arg)
  "Send input or cancel when busy with empty input; delegates to backend."
  (interactive "P")
  (if (functionp emash-chat--send-fn)
      (funcall emash-chat--send-fn arg)
    (user-error "No active backend in this buffer")))

(defun emash-cancel ()
  "Cancel the running turn in the current chat buffer."
  (interactive)
  (if (functionp emash-chat--cancel-fn)
      (funcall emash-chat--cancel-fn)
    (user-error "No active backend in this buffer")))

(defun emash-answer-permission ()
  "Answer the next pending approval or question (preferring current chat)."
  (interactive)
  (if (functionp emash-chat--answer-fn)
      (funcall emash-chat--answer-fn)
    (emash-composer-answer-pending
     (when (derived-mode-p 'emash-mode) (current-buffer)))))

(defun emash-select-model ()
  "Switch the active model in the current chat buffer."
  (interactive)
  (if (functionp emash-chat--select-model-fn)
      (funcall emash-chat--select-model-fn)
    (user-error "Model selection not supported in this buffer")))

(defun emash-select-effort ()
  "Switch reasoning effort / thinking level in the current chat buffer."
  (interactive)
  (if (functionp emash-chat--select-effort-fn)
      (funcall emash-chat--select-effort-fn)
    (user-error "Effort selection not supported in this buffer")))

(defun emash-select-mode ()
  "Switch permission mode / preset in the current chat buffer."
  (interactive)
  (if (functionp emash-chat--select-mode-fn)
      (funcall emash-chat--select-mode-fn)
    (user-error "Mode selection not supported in this buffer")))

(defun emash-open-sessions ()
  "Open the session list for the current buffer's backend."
  (interactive)
  (if (functionp emash-chat--sessions-fn)
      (funcall emash-chat--sessions-fn)
    (user-error "No session list handler in this buffer")))

(defun emash-reload-session (&optional arg)
  "Reload transcript history from the backend (C-u loads fuller history)."
  (interactive "P")
  (if (functionp emash-chat--reload-fn)
      (funcall emash-chat--reload-fn arg)
    (user-error "No reload handler in this buffer")))

(defvar emash-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c C-c") #'emash-send-or-cancel)
    (define-key map (kbd "C-c C-b") #'emash-cancel)
    (define-key map (kbd "C-c C-a") #'emash-answer-permission)
    (define-key map (kbd "C-c C-t") #'emash-composer-toggle-auto-approve)
    (define-key map (kbd "C-c C-m") #'emash-select-model)
    (define-key map (kbd "C-c C-e") #'emash-select-effort)
    (define-key map (kbd "C-c C-p") #'emash-select-mode)
    (define-key map (kbd "C-c C-l") #'emash-open-sessions)
    (define-key map (kbd "C-c C-r") #'emash-reload-session)
    (define-key map (kbd "C-c >") #'emash-composer-goto-bottom)
    (define-key map (kbd "C-a") #'emash-composer-beginning-of-line)
    (define-key map (kbd "M-p") #'emash-composer-history-prev)
    (define-key map (kbd "M-n") #'emash-composer-history-next)
    (define-key map (kbd "TAB") #'completion-at-point)
    map)
  "Base keymap shared by all `emash-mode' chat buffers.")

(defun emash-chat--on-kill-buffer ()
  "Cancel queued interactions and run backend cleanup when buffer is killed."
  (emash-composer-cancel-pending-for-buffer (current-buffer))
  (when (functionp emash-chat--kill-fn)
    (funcall emash-chat--kill-fn)))

(define-derived-mode emash-mode text-mode "Emash"
  "Base TUI-first chat major mode shared by `agy-emash' and `dsh-emash'."
  (setq-local truncate-lines nil)
  (setq-local word-wrap t)
  (setq-local mode-line-misc-info
              (append (copy-sequence (default-value 'mode-line-misc-info))
                      '((:eval (emash-transcript-mode-line)))))
  (add-hook 'completion-at-point-functions #'emash-composer-file-capf nil t)
  (add-hook 'completion-at-point-functions #'emash-composer-command-capf nil t)
  (add-hook 'kill-buffer-hook #'emash-chat--on-kill-buffer nil t)
  (emash-transcript-reset-state)
  (emash-composer-setup))

(defun emash-chat-default-cwd ()
  "Return the current project root or `default-directory'."
  (let ((proj (ignore-errors (project-current nil default-directory))))
    (expand-file-name (if proj (project-root proj) default-directory))))

(defun emash-chat-short-title (session-id &optional title)
  "Return a compact display string from TITLE or SESSION-ID."
  (let ((raw (and (stringp title) (string-trim title))))
    (if (and raw (not (string-empty-p raw)))
        (truncate-string-to-width raw 28 nil nil "…")
      (substring session-id 0 (min 8 (length session-id))))))

(provide 'emash-chat)
;;; emash-chat.el ends here
