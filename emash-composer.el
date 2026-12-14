;;; emash-composer.el --- Shared composer input, CAPF, safety rules, and queue -*- lexical-binding: t; -*-

;; Author: emash contributors
;; Version: 0.1.0
;; Package-Requires: ((emacs "28.1"))

;;; Commentary:
;; Backend-agnostic composer and interaction coordinator shared across `emash':
;; - Editable `❯ ' input region with boundary protection and auto-jump
;; - Buffer-local prompt history (`M-p' / `M-n')
;; - Standard CAPF completion for `@` workspace files and `/` commands/skills
;; - Client-side auto-approve rules & non-intrusive pending interaction queue

;;; Code:

(require 'cl-lib)
(require 'project)
(require 'subr-x)
(require 'emash-ui)

;;; Customization

(defcustom emash-composer-files-cache-ttl 5.0
  "Seconds to cache workspace file candidates for `@' completion (nil disables)."
  :type '(choice (number :tag "TTL in seconds")
                 (const :tag "Disable cache" nil))
  :group 'emash)

(defcustom emash-composer-max-files 4000
  "Maximum number of workspace files indexed for `@' completion (nil = all)."
  :type '(choice (integer :tag "Max files")
                 (const :tag "Unlimited" nil))
  :group 'emash)

(defcustom emash-auto-approve-policy nil
  "Client-side auto-approval policy for tool/command permission requests.
- nil        : Always ask the user (respecting backend permission mode).
- `rules'    : Auto-approve safe tools/kinds and safe command prefixes.
- `all-safe' : Auto-approve everything except commands matching deny regexps.
- `all'      : Auto-approve all permission requests without asking.
Can be set buffer-locally per chat via `C-c C-t'."
  :type '(choice (const :tag "Always ask" nil)
                 (const :tag "Allowlist + denylist rules" rules)
                 (const :tag "Auto-approve except dangerous commands" all-safe)
                 (const :tag "Auto-approve all (unsafe)" all))
  :group 'emash)

(defcustom emash-auto-approve-safe-tools
  '("read" "grep" "glob" "search")
  "Tool names or ACP `kind' values auto-approved under `rules' policy."
  :type '(repeat string)
  :group 'emash)

(defcustom emash-auto-approve-safe-command-prefixes
  '("git status" "ls" "pwd" "grep" "cat" "head" "tail" "wc")
  "Command prefixes allowed under `rules' at a whole-word boundary.
Only simple literal arguments are accepted.  Include only commands whose
arguments you trust, since this does not validate tool-specific options."
  :type '(repeat string)
  :group 'emash)

(defcustom emash-auto-approve-deny-regexps
  '("\\brm\\s-+.*-[[:alnum:]]*[rf]"
    "\\brm\\s-+--force\\b"
    "\\brm\\s-+--recursive\\b"
    "\\bgit\\s-+push\\b.*\\(--force\\|-f\\b\\)"
    "\\bgit\\s-+reset\\s-+--hard\\b"
    "\\bgit\\s-+clean\\b.*-[[:alnum:]]*f"
    "\\bsudo\\b"
    "\\b\\(mkfs\\|dd\\|shutdown\\|reboot\\)\\b"
    "\\(curl\\|wget\\)[^|]*|\\s-*\\(ba\\)?sh\\b"
    "\\bchmod\\s-+.*-R\\s-+777\\b")
  "Regexps for dangerous shell commands that ALWAYS require manual approval
under `rules' and `all-safe' policies."
  :type '(repeat regexp)
  :group 'emash)

(defcustom emash-permission-prompt-policy 'active-chat-only
  "When to automatically open the minibuffer for an approval/question request.
- `active-chat-only' (recommended): Only prompt immediately when no minibuffer
  is active AND the current buffer is the owning chat buffer; otherwise queue
  and alert in mode-line / echo area.
- `always-queue': Never pop up unexpectedly; always queue for `C-c C-a'.
- `always-prompt': Prompt immediately whenever no minibuffer is active."
  :type '(choice (const :tag "Only when in the chat buffer" active-chat-only)
                 (const :tag "Always queue (manual C-c C-a)" always-queue)
                 (const :tag "Always prompt when minibuffer is idle" always-prompt))
  :group 'emash)

;;; Internal state

(defvar-local emash-composer--files-cache nil
  "Cached workspace file list as (TIMESTAMP ROOT . FILES).")

(defvar-local emash-composer--start nil
  "Marker (insertion-type nil) right after the read-only `❯ ' prompt.")

(defvar-local emash-composer--history nil
  "Newest-first list of submitted user prompts in this buffer.")

(defvar-local emash-composer--history-index nil
  "Current index into `emash-composer--history', or nil when editing draft.")

(defvar-local emash-composer--history-draft ""
  "Saved unsent draft before navigating prompt history.")

(defvar-local emash-composer-command-alist-fn nil
  "Buffer-local function () returning ((\"/cmd\" . \"desc\") ...) alist.")

(defvar emash-composer-permission-reader nil
  "Optional test override (PROMPT CHOICES) for permission selection.")

(defvar emash-composer-question-reader nil
  "Optional test override (PROMPT CHOICES MULTI-P) for question selection.")

(defvar emash-composer--pending-interactions nil
  "FIFO queue of deferred interaction plists waiting for `C-c C-a'.
Required keys: `:id', `:buffer', `:title', `:prompt-fn'.
Optional keys: `:cancel-fn', `:auto-approve-fn', `:tag'.")

(defvar emash-composer--prompting nil
  "Non-nil while an interaction minibuffer prompt is open.")

;;; Composer setup & geometry

(defun emash-composer-setup ()
  "Initialize the read-only separator and editable `❯ ' prompt at `point-max'."
  (let ((inhibit-read-only t)
        (buffer-undo-list t))
    (goto-char (point-max))
    (let ((sep-start (point))
          (sep (propertize "────────────────────────────────────────\n"
                           'face 'emash-divider-face
                           'read-only t
                           'front-sticky '(read-only)
                           'rear-nonsticky '(read-only face font-lock-face)))
          (prompt (propertize "❯ "
                              'face 'emash-prompt-face
                              'read-only t
                              'front-sticky '(read-only)
                              'rear-nonsticky '(read-only face font-lock-face))))
      (insert sep prompt)
      (setq emash-ui--composer-start (copy-marker sep-start t)
            emash-composer--start (copy-marker (point) nil))))
  (setq emash-composer--files-cache nil
        buffer-undo-list nil)
  (set-buffer-modified-p nil)
  (add-hook 'pre-command-hook #'emash-composer--pre-command-jump nil t))

(defun emash-composer-start-pos ()
  "Return the start position of the editable input area."
  (if (and (markerp emash-composer--start)
           (marker-buffer emash-composer--start))
      (marker-position emash-composer--start)
    (point-max)))

(defun emash-composer-text ()
  "Return the current plain text in the editable input area."
  (buffer-substring-no-properties (emash-composer-start-pos) (point-max)))

(defun emash-composer-replace (text)
  "Replace the editable input area with TEXT and move point to the end."
  (let ((start (emash-composer-start-pos)))
    (delete-region start (point-max))
    (goto-char start)
    (when (stringp text)
      (insert text))))

(defun emash-composer-clear ()
  "Clear the editable input area and return the consumed text."
  (let ((text (emash-composer-text)))
    (emash-composer-replace "")
    (setq emash-composer--history-index nil
          emash-composer--history-draft "")
    text))

(defun emash-composer-goto-bottom ()
  "Move point to the end of the composer input and recenter."
  (interactive)
  (goto-char (point-max))
  (recenter -1))

(defun emash-composer-beginning-of-line ()
  "Move to beginning of line, stopping after `❯ ' on the first input line."
  (interactive)
  (let ((start (emash-composer-start-pos))
        (bol (line-beginning-position)))
    (if (and (>= (point) start) (< bol start))
        (goto-char start)
      (beginning-of-line))))

(defun emash-composer--pre-command-jump ()
  "When typing in the read-only transcript, jump to the end of the input."
  (when (and (< (point) (emash-composer-start-pos))
             (memq this-command '(self-insert-command
                                  quoted-insert
                                  yank
                                  yank-pop
                                  newline
                                  newline-and-indent)))
    (goto-char (point-max))))

;;; Prompt history (`M-p' / `M-n')

(defun emash-composer-record-history (text)
  "Record non-empty TEXT in buffer-local prompt history."
  (let ((trimmed (string-trim text)))
    (unless (or (string-empty-p trimmed)
                (equal trimmed (car emash-composer--history)))
      (push trimmed emash-composer--history))
    (setq emash-composer--history-index nil
          emash-composer--history-draft "")))

(defun emash-composer-history-prev ()
  "Recall the previous submitted prompt."
  (interactive)
  (unless emash-composer--history
    (user-error "No previous input"))
  (let* ((len (length emash-composer--history))
         (next-idx (if (null emash-composer--history-index)
                       (progn
                         (setq emash-composer--history-draft
                               (emash-composer-text))
                         0)
                     (min (1- len) (1+ emash-composer--history-index)))))
    (setq emash-composer--history-index next-idx)
    (emash-composer-replace (nth next-idx emash-composer--history))))

(defun emash-composer-history-next ()
  "Move forward in prompt history, returning to the saved draft."
  (interactive)
  (cond
   ((null emash-composer--history-index)
    (user-error "End of input history"))
   ((= emash-composer--history-index 0)
    (setq emash-composer--history-index nil)
    (emash-composer-replace emash-composer--history-draft))
   (t
    (setq emash-composer--history-index (1- emash-composer--history-index))
    (emash-composer-replace
     (nth emash-composer--history-index emash-composer--history)))))

;;; CAPF completion (`/` backend commands & `@` workspace files)

(defun emash-composer--directory-files (root limit)
  "Collect at most LIMIT files under ROOT without following directory links."
  (let ((dirs (list root)) files (count 0))
    (catch 'done
      (while dirs
        (dolist (path (condition-case nil
                          (directory-files (pop dirs) t directory-files-no-dot-files-regexp)
                        (file-error nil)))
          (if (file-directory-p path)
              (unless (or (file-symlink-p path)
                          (member (file-name-nondirectory path) '(".git" ".hg" ".svn")))
                (push path dirs))
            (push path files)
            (when (and limit (>= (cl-incf count) limit))
              (throw 'done nil))))))
    (nreverse files)))

(defun emash-composer--workspace-files ()
  "Return cached workspace paths.  Abandon a slow scan on new input."
  (let* ((root (file-name-as-directory (expand-file-name default-directory)))
         (ttl emash-composer-files-cache-ttl)
         (cached emash-composer--files-cache)
         (limit emash-composer-max-files))
    (cond
     ((and limit (<= limit 0)) nil)
     ((and (numberp ttl) (> ttl 0) cached (equal (cadr cached) root)
           (< (- (float-time) (car cached)) ttl))
      (cddr cached))
     (t
      (let ((files
             (while-no-input
               (let ((proj (ignore-errors (project-current nil root))))
                 (if proj
                     (condition-case nil
                         (project-files proj)
                       (error (emash-composer--directory-files root limit)))
                   (emash-composer--directory-files root limit))))))
        (when (listp files)
          (let ((res (cl-loop for path in files
                              for n from 0
                              while (or (null limit) (< n limit))
                              collect (if (string-prefix-p root path)
                                          (substring path (length root))
                                        (file-relative-name path root)))))
            (when (and (numberp ttl) (> ttl 0))
              (setq emash-composer--files-cache (cl-list* (float-time) root res)))
            res)))))))

(defun emash-composer--capf-exit (_cand status)
  "Insert a trailing space after completing a `/` command or `@' file."
  (when (memq status '(finished sole))
    (unless (memq (char-after) '(?\s ?\t))
      (insert " "))))

(defun emash-composer--token-bounds (regexp)
  "Match REGEXP group 1 before point inside editable input; return (BEG . PT)."
  (when (>= (point) (emash-composer-start-pos))
    (let ((input-start (emash-composer-start-pos))
          (pt (point)))
      (save-excursion
        (save-restriction
          (narrow-to-region input-start pt)
          (when (re-search-backward regexp nil t)
            (cons (match-beginning 1) pt)))))))

(defun emash-composer-command-capf ()
  "Completion-at-point function for `/` commands returned by backend."
  (when-let* ((bounds (emash-composer--token-bounds
                       "\\(?:^\\|[ \t\n]\\)\\(/[[:alnum:]_:.-]*\\)\\="))
              ((functionp emash-composer-command-alist-fn))
              (table (funcall emash-composer-command-alist-fn)))
    (list (car bounds) (cdr bounds) (mapcar #'car table)
          :exclusive 'no
          :company-prefix-length t
          :company-kind (lambda (_) 'function)
          :exit-function #'emash-composer--capf-exit
          :annotation-function
          (lambda (cand)
            (when-let* ((desc (cdr (assoc cand table))))
              (unless (string-empty-p desc)
                (concat "  " (truncate-string-to-width desc 56 nil nil "…"))))))))

(defun emash-composer-file-capf ()
  "Completion-at-point function for `@' workspace files."
  (when-let* ((bounds (emash-composer--token-bounds
                       "\\(?:^\\|[ \t\n]\\)\\(@[^ \t\n]*\\)\\="))
              (files (emash-composer--workspace-files)))
    (list (1+ (car bounds)) (cdr bounds) files
          :exclusive 'no
          :category 'emash-file
          :company-prefix-length t
          :company-kind (lambda (_) 'file)
          :exit-function #'emash-composer--capf-exit)))

(defun emash-composer-capf ()
  "Combined CAPF for `/` commands and `@` workspace files."
  (or (emash-composer-command-capf)
      (emash-composer-file-capf)))

;;; Safety rules & non-intrusive interaction queue

(defun emash-composer-dangerous-command-p (cmd)
  "Return non-nil if shell command CMD matches any deny regexp."
  (and (stringp cmd)
       (cl-some (lambda (re) (string-match-p re cmd))
                emash-auto-approve-deny-regexps)))

(defun emash-composer-simple-safe-command-p (cmd)
  "Return non-nil if CMD is a single command matching a safe prefix."
  (and (stringp cmd)
       (string-match-p "\\`[[:alnum:]_./:@,=+% \t-]+\\'" cmd)
       (let ((trimmed (string-trim cmd)))
         (cl-some (lambda (prefix)
                    (let ((name (string-trim-right prefix)))
                      (and (not (string-empty-p name))
                           (string-prefix-p name trimmed)
                           (or (= (length name) (length trimmed))
                               (memq (aref trimmed (length name)) '(?\s ?\t))))))
                  emash-auto-approve-safe-command-prefixes))))

(defun emash-composer-should-auto-approve-p (tool-or-kind cmd policy)
  "Return non-nil if TOOL-OR-KIND with CMD auto-approves under POLICY."
  (pcase policy
    ('all t)
    ('all-safe
     (not (emash-composer-dangerous-command-p cmd)))
    ('rules
     (and (not (emash-composer-dangerous-command-p cmd))
          (if cmd
              (and (member tool-or-kind '("execute" "bash" "shell"))
                   (emash-composer-simple-safe-command-p cmd))
            (member tool-or-kind emash-auto-approve-safe-tools))))
    (_ nil)))

(defun emash-composer-pending-count (&optional buffer)
  "Return number of queued interactions (for BUFFER, or globally)."
  (if buffer
      (cl-count-if (lambda (item) (eq (plist-get item :buffer) buffer))
                   emash-composer--pending-interactions)
    (length emash-composer--pending-interactions)))

(defun emash-composer--can-prompt-now-p (chat-buf)
  "Return non-nil when it is safe to open an interaction prompt for CHAT-BUF."
  (and (not emash-composer--prompting)
       (zerop (minibuffer-depth))
       (pcase emash-permission-prompt-policy
         ('always-queue nil)
         ('always-prompt t)
         (_ (or (null chat-buf)
                (eq (current-buffer) chat-buf))))))

(defun emash-composer--prompt-item (item)
  "Run `:prompt-fn' for queued interaction ITEM while updating mode-line."
  (let ((chat-buf (plist-get item :buffer))
        (prompt-fn (plist-get item :prompt-fn)))
    (setq emash-composer--pending-interactions
          (delq item emash-composer--pending-interactions))
    (if (and chat-buf (not (buffer-live-p chat-buf)))
        (when-let* ((cancel (plist-get item :cancel-fn)))
          (funcall cancel item))
      (when chat-buf
        (with-current-buffer chat-buf (force-mode-line-update)))
      (when (functionp prompt-fn)
        (let ((emash-composer--prompting t))
          (funcall prompt-fn item))))))

(defun emash-composer--dispatch-pending (item)
  "Prompt for ITEM only if still pending and its chat is active."
  (when (memq item emash-composer--pending-interactions)
    (let ((buf (plist-get item :buffer)))
      (if (or (and buf (not (buffer-live-p buf)))
              (emash-composer--can-prompt-now-p buf))
          (emash-composer--prompt-item item)
        (when buf
          (with-current-buffer buf (force-mode-line-update)))
        (when (zerop (minibuffer-depth))
          (message "emash: interaction pending in %s [%s] — press C-c C-a"
                   (if buf (buffer-name buf) "emash") (plist-get item :title)))))))

(defun emash-composer-enqueue-or-prompt (item &optional sync-p)
  "Queue ITEM before scheduling a prompt so cancellation can always find it.
When SYNC-P is non-nil, dispatch synchronously."
  (setq emash-composer--pending-interactions
        (append emash-composer--pending-interactions (list item)))
  (if (or sync-p (not (emash-composer--can-prompt-now-p (plist-get item :buffer))))
      (emash-composer--dispatch-pending item)
    (run-at-time 0 nil #'emash-composer--dispatch-pending item)))

(defun emash-composer--origin (item)
  (let ((buf (plist-get item :buffer)))
    (format "%s · %s · %s"
            (if (buffer-live-p buf) (buffer-name buf) "Emash")
            (if (buffer-live-p buf) (buffer-local-value 'default-directory buf) "")
            (plist-get item :title))))

(defun emash-composer-answer-pending (&optional buffer)
  "Prefer BUFFER, otherwise select a pending interaction by origin."
  (interactive)
  (let* ((pending emash-composer--pending-interactions)
         (local (and buffer (cl-find buffer pending :key (lambda (it) (plist-get it :buffer)))))
         (item (cond (local local)
                     ((not (cdr pending)) (car pending))
                     (t
                      (let ((choices
                             (cl-loop for it in pending for i from 1
                                      collect (cons (format "%d · %s" i (emash-composer--origin it)) it))))
                        (cdr (assoc (completing-read "Emash: " choices nil t) choices)))))))
    (unless (and item (memq item emash-composer--pending-interactions))
      (user-error "No matching pending approval or question"))
    (emash-composer--prompt-item item)))

(defun emash-composer-cancel-pending-for-buffer (buffer)
  "Cancel and drop any pending interactions owned by BUFFER."
  (let ((kept nil))
    (dolist (item emash-composer--pending-interactions)
      (if (eq (plist-get item :buffer) buffer)
          (when-let* ((cancel-fn (plist-get item :cancel-fn)))
            (funcall cancel-fn item))
        (push item kept)))
    (setq emash-composer--pending-interactions (nreverse kept))))

(defun emash-composer-cancel-by-id (id &optional tag client)
  "Drop ID scoped to TAG and CLIENT and refresh mode-lines."
  (setq emash-composer--pending-interactions
        (cl-remove-if (lambda (it)
                         (and (equal (plist-get it :id) id)
                              (or (not tag) (eq tag (plist-get it :tag)))
                              (or (not client) (equal client (plist-get it :client-id)))))
                      emash-composer--pending-interactions))
  (dolist (buf (buffer-list))
    (when (buffer-live-p buf)
      (with-current-buffer buf
        (when (derived-mode-p 'emash-mode)
          (force-mode-line-update))))))

(defun emash-composer-drop-by-tag (tag)
  "Drop all queued interactions whose `:tag' matches TAG."
  (setq emash-composer--pending-interactions
        (cl-remove-if (lambda (it) (eq (plist-get it :tag) tag))
                      emash-composer--pending-interactions)))

(defun emash-composer-drain-auto-approve (buffer policy)
  "Auto-approve eligible queued interactions in BUFFER under POLICY."
  (when policy
    (let ((remaining nil))
      (dolist (item emash-composer--pending-interactions)
        (let ((auto-fn (plist-get item :auto-approve-fn)))
          (unless (and (eq (plist-get item :buffer) buffer)
                       (functionp auto-fn)
                       (funcall auto-fn item policy))
            (push item remaining))))
      (setq emash-composer--pending-interactions (nreverse remaining)))))

(defun emash-composer-toggle-auto-approve (&optional choose)
  "Toggle buffer-local client auto-approval between off and `all-safe'.
With prefix argument CHOOSE (`C-u C-c C-t'), pick a specific policy."
  (interactive "P")
  (when (bound-and-true-p emash-agent-current) (user-error "Delegated chat requires approval"))
  (let* ((choices '(("off (always ask)" . nil)
                    ("rules (safe tools/commands + denylist)" . rules)
                    ("all-safe (auto-approve except dangerous commands)" . all-safe)
                    ("all (auto-approve everything, unsafe)" . all)))
         (next (if choose
                   (cdr (assoc (completing-read "Auto-approve policy: "
                                                (mapcar #'car choices) nil t)
                               choices))
                 (if emash-auto-approve-policy nil 'all-safe))))
    (setq-local emash-auto-approve-policy next)
    (emash-composer-drain-auto-approve (current-buffer) next)
    (force-mode-line-update)
    (message "emash auto-approve (this chat): %s" (or next "off"))))

(provide 'emash-composer)
;;; emash-composer.el ends here
