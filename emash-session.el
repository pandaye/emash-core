;;; emash-session.el --- Shared session list view for emash -*- lexical-binding: t; -*-

;; Author: emash contributors
;; Version: 0.1.0
;; Package-Requires: ((emacs "28.1"))

;;; Commentary:
;; Pure-text, TUI-friendly session list buffer shared across `emash' backends.
;; Displays a top Recents block followed by sessions grouped by `cwd'.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'emash-ui)

(defcustom emash-session-recents-limit 10
  "Maximum number of sessions shown in the top Recents section (0 hides it)."
  :type 'integer
  :group 'emash)

(defvar-local emash-session--cwd nil
  "Hint directory associated with this session list buffer.")

(defvar-local emash-session--items nil
  "Cached list of normalized session plists in this session list buffer.")

(defvar-local emash-session--open-fn nil
  "Buffer-local function (SID CWD TITLE) to open the selected session.")

(defvar-local emash-session--new-fn nil
  "Buffer-local function (CWD) to create a new session.")

(defvar-local emash-session--refresh-fn nil
  "Buffer-local function () to refresh the session list buffer.")

(defvar emash-session-list-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'emash-session-open-at-point)
    (define-key map (kbd "c") #'emash-session-create-at-point)
    (define-key map (kbd "g") #'emash-session-refresh)
    (define-key map (kbd "n") #'next-line)
    (define-key map (kbd "p") #'previous-line)
    map)
  "Base keymap for `emash-session-list-mode'.")

(define-derived-mode emash-session-list-mode special-mode "Emash-Sessions"
  "Major mode for browsing and opening `emash' backend sessions."
  (setq truncate-lines t))

(defun emash-session-format-time (val)
  "Format epoch ms number or ISO-8601 string VAL as compact MM-DD HH:MM."
  (cond
   ((numberp val)
    (format-time-string "%m-%d %H:%M" (seconds-to-time (/ (float val) 1000.0))))
   ((and (stringp val)
         (string-match "\\`[0-9]\\{4\\}-\\([0-9]\\{2\\}-[0-9]\\{2\\}\\)T\\([0-9]\\{2\\}:[0-9]\\{2\\}\\)"
                       val))
    (format "%s %s" (match-string 1 val) (match-string 2 val)))
   ((stringp val) val)
   (t "")))

(defun emash-session--insert-row (item &optional show-cwd)
  "Insert one selectable session row from normalized plist ITEM.
Keys: `:id', `:cwd', `:title', `:updated', `:running'."
  (let* ((sid (or (plist-get item :id) ""))
         (cwd (or (plist-get item :cwd) ""))
         (title (or (plist-get item :title) "Untitled"))
         (running (plist-get item :running))
         (updated (emash-session-format-time (plist-get item :updated)))
         (dir-tag (when (and show-cwd (not (string-empty-p cwd)))
                    (propertize (format "  [%s]" (file-name-nondirectory
                                                  (directory-file-name cwd)))
                                'face 'emash-meta-face)))
         (dot (propertize "● " 'face (if running
                                         'emash-tool-pending-face
                                       'emash-meta-face)))
         (line (concat "  "
                       dot
                       (propertize title 'face 'bold)
                       (or dir-tag "")
                       (unless (string-empty-p updated)
                         (propertize (format "  %s" updated)
                                     'face 'emash-meta-face))
                       "\n")))
    (insert (propertize line
                        'emash-session-id sid
                        'emash-session-cwd cwd
                        'emash-session-title title
                        'mouse-face 'highlight))))

(cl-defun emash-session-render (items &key heading help empty-message)
  "Render normalized session plist ITEMS into the current list buffer.
HEADING and HELP customize the header; EMPTY-MESSAGE sets empty text."
  (let ((inhibit-read-only t))
    (setq emash-session--items items)
    (erase-buffer)
    (insert (propertize (or heading "emash Sessions") 'face 'bold)
            (propertize (or help "   [RET: open  c: new  g: refresh  q: quit]\n")
                        'face 'emash-meta-face)
            (propertize "────────────────────────────────────────────────────────\n\n"
                        'face 'emash-divider-face))
    (if (null items)
        (insert (propertize
                 (or empty-message
                     "  No sessions found. Press `c' to start a new session.\n")
                 'face 'emash-meta-face))
      (when (> emash-session-recents-limit 0)
        (insert (propertize "Recents\n" 'face 'emash-prompt-face))
        (let ((count 0))
          (dolist (s items)
            (when (< count emash-session-recents-limit)
              (emash-session--insert-row s t)
              (setq count (1+ count)))))
        (insert "\n"))
      (let ((groups (make-hash-table :test 'equal))
            (order nil))
        (dolist (s items)
          (let ((cwd (or (plist-get s :cwd) "(unknown)")))
            (unless (gethash cwd groups)
              (push cwd order))
            (push s (gethash cwd groups))))
        (dolist (cwd (nreverse order))
          (insert (propertize (concat (abbreviate-file-name cwd) "\n")
                              'face 'emash-prompt-face
                              'emash-group-cwd cwd))
          (dolist (s (nreverse (gethash cwd groups)))
            (emash-session--insert-row s nil))
          (insert "\n"))))
    (goto-char (point-min))
    (forward-line 3)))

(defun emash-session-open-at-point ()
  "Open the session on the current line."
  (interactive)
  (let ((sid (get-text-property (point) 'emash-session-id))
        (cwd (get-text-property (point) 'emash-session-cwd))
        (title (get-text-property (point) 'emash-session-title)))
    (cond
     ((not sid) (user-error "No session on this line"))
     ((functionp emash-session--open-fn)
      (funcall emash-session--open-fn sid cwd title))
     (t (user-error "No session opener bound in this buffer")))))

(defun emash-session-create-at-point ()
  "Create a new session in the directory at point or current default directory."
  (interactive)
  (let ((cwd (or (get-text-property (point) 'emash-session-cwd)
                 (get-text-property (point) 'emash-group-cwd)
                 emash-session--cwd
                 default-directory)))
    (if (functionp emash-session--new-fn)
        (funcall emash-session--new-fn cwd)
      (user-error "No session creator bound in this buffer"))))

(defun emash-session-refresh ()
  "Refresh the current session list buffer via `emash-session--refresh-fn'."
  (interactive)
  (if (functionp emash-session--refresh-fn)
      (funcall emash-session--refresh-fn)
    (user-error "No refresh handler bound in this buffer")))

(provide 'emash-session)
;;; emash-session.el ends here
