;;; emash-ui.el --- Shared TUI-first faces, fragments, and navigation -*- lexical-binding: t; -*-

;; Author: emash contributors
;; Version: 0.1.0
;; Package-Requires: ((emacs "28.1"))

;;; Commentary:
;; Pure-text, terminal-safe UI primitives shared across `emash' backends:
;; - Faces tuned for both graphical and `emacs -nw' frames without SVG/PUA icons
;; - Atomic fragment upsert preserving user fold state and window scroll anchor
;; - Collapsible headers (`RET' / `TAB'), programmatic `emash-ui-set-fold'
;;   for auto-focus, and `M-,' xref return navigation
;; - Width-following rendering: headers retruncate and body lines rewrap after
;;   a window resize (`emash-ui-refresh-fragments')
;; - Optional zero-dependency Hyperbole integration

;;; Code:

(require 'cl-lib)
(require 'project)
(require 'subr-x)
(require 'xref)
(require 'diff-mode)

(defgroup emash nil
  "Unified TUI-friendly Emacs client framework for AI harnesses."
  :group 'tools
  :prefix "emash-")

;;; Theme-aware faces

(defface emash-prompt-face
  '((t :inherit minibuffer-prompt :weight bold))
  "Face for the editable `❯ ' composer prompt."
  :group 'emash)

(defface emash-user-body-face
  '((t :inherit org-block :extend t))
  "Subtle full-width background for user messages."
  :group 'emash)

(defface emash-user-rail-face
  '((t :inherit (font-lock-builtin-face emash-user-body-face) :weight bold :extend nil))
  "Accent for the rail on historical user messages."
  :group 'emash)

(defface emash-meta-face
  '((t :inherit shadow))
  "Face for timestamps, footers, and muted metadata."
  :group 'emash)

(defface emash-thinking-face
  '((t :inherit font-lock-builtin-face))
  "Face for thinking disclosure indicator."
  :group 'emash)

(defface emash-tool-running-face
  '((t :inherit font-lock-constant-face :weight bold))
  "Face for running tool indicator."
  :group 'emash)

(defface emash-tool-pending-face
  '((t :inherit warning))
  "Face for permission/question-pending indicator."
  :group 'emash)

(defface emash-tool-success-face
  '((t :inherit success))
  "Face for completed tool indicator."
  :group 'emash)

(defface emash-tool-error-face
  '((t :inherit error))
  "Face for failed/cancelled tool indicator."
  :group 'emash)

(defface emash-tool-title-face
  '((t :inherit shadow))
  "Muted face for tool and thinking headers so process rows recede behind prose."
  :group 'emash)

(defface emash-process-rail-face
  '((t :inherit shadow))
  "Face for the faint left rail (`┆ ') marking thinking and tool process rows."
  :group 'emash)

(defface emash-tool-prompt-face
  '((t :inherit minibuffer-prompt))
  "Face for the `$ ' command prompt inside shell/execute tool cards."
  :group 'emash)

(defface emash-divider-face
  '((t :inherit shadow))
  "Face for subtle horizontal dividers."
  :group 'emash)

(defface emash-link-face
  '((t :inherit link))
  "Face for clickable file and web links."
  :group 'emash)

(defface emash-button-face
  '((t :inherit shadow :underline t))
  "Face for subtle text buttons (e.g. Copy)."
  :group 'emash)

(defface emash-diff-path-face
  '((t :weight bold))
  "Face for file path headers inside diff tool cards."
  :group 'emash)

(defface emash-diff-add-face
  '((t :inherit diff-added))
  "Face for added (`+ ') lines inside diff tool cards."
  :group 'emash)

(defface emash-diff-del-face
  '((t :inherit diff-removed))
  "Face for removed (`- ') lines inside diff tool cards."
  :group 'emash)

(defface emash-diff-context-face
  '((t :inherit shadow))
  "Face for unchanged context lines inside diff tool cards."
  :group 'emash)

;;; Buffer-local transcript boundary

(defvar-local emash-ui--composer-start nil
  "Marker (insertion-type t) at the boundary between transcript and composer.")

(defvar-local emash-ui--fragment-index nil
  "Hash-table mapping fragment block-id to its start marker for O(1) lookup.")

(defun emash-ui-reset-index ()
  "Clear and release all cached fragment start markers in this buffer."
  (when (hash-table-p emash-ui--fragment-index)
    (maphash (lambda (_k m)
               (when (markerp m) (set-marker m nil)))
             emash-ui--fragment-index)
    (clrhash emash-ui--fragment-index))
  (setq emash-ui--fragment-index (make-hash-table :test 'equal)))

(defun emash-ui--index-put (block-id pos)
  "Record POS as the start position of BLOCK-ID in the fragment index."
  (unless (hash-table-p emash-ui--fragment-index)
    (setq emash-ui--fragment-index (make-hash-table :test 'equal)))
  (let ((m (gethash block-id emash-ui--fragment-index)))
    (if (markerp m)
        (set-marker m pos (current-buffer))
      (puthash block-id (copy-marker pos t) emash-ui--fragment-index))))

(defun emash-ui-insert-point ()
  "Return the buffer position where new transcript content should be inserted."
  (if (and (markerp emash-ui--composer-start)
           (marker-buffer emash-ui--composer-start))
      (marker-position emash-ui--composer-start)
    (point-max)))

;;; Viewport following (never yank a user reading older history)

(defun emash-ui--following-windows ()
  "Return live windows showing the current buffer that are following bottom.
A window only follows when its point is at or after the transcript insert point;
merely having the buffer end on screen (e.g. reading or searching higher up in a
short transcript) must not scroll the view.  Ongoing searches are never touched."
  (let ((wins nil)
        (limit (emash-ui-insert-point)))
    (unless (bound-and-true-p isearch-mode)
      (dolist (win (get-buffer-window-list (current-buffer) nil t))
        (when (>= (window-point win) limit)
          (push win wins))))
    wins))

(defun emash-ui--recenter-following (windows)
  "Keep each window in WINDOWS scrolled so the bottom stays visible."
  (dolist (win windows)
    (when (window-live-p win)
      (with-selected-window win
        (when (not (pos-visible-in-window-p (point-max) win))
          (save-excursion
            (goto-char (point-max))
            (recenter -1)))))))

(defun emash-ui--adjust-draft-undo (old-end)
  "Shift absolute draft undo positions after transcript changes at OLD-END."
  (let ((shift (- old-end (emash-ui-insert-point))))
    (when (and (/= shift 0) (consp buffer-undo-list))
      (if (fboundp 'undo-adjust-elt)
          (let ((deltas (list (cons (point-min) shift))))
            ;; Preserve list identity for pending undo and redo chains.
            (cl-loop for tail on buffer-undo-list
                     do (setcar tail (undo-adjust-elt (car tail) deltas))))
        (setq buffer-undo-list nil)))))

(defmacro emash-ui-with-transcript-write (&rest body)
  "Execute BODY writing to the read-only transcript without polluting undo.
Preserves viewport position for windows scrolled up reading history and keeps
the chat buffer unmodified."
  (declare (indent 0) (debug t))
  `(let ((emash-ui--old-end (emash-ui-insert-point))
         (emash-ui--follow (emash-ui--following-windows)))
     (unwind-protect
         (let ((inhibit-read-only t)
               (buffer-undo-list t))
           ,@body)
       (emash-ui--adjust-draft-undo emash-ui--old-end)
       (set-buffer-modified-p nil)
       (emash-ui--recenter-following emash-ui--follow))))

;;; Xref navigation (`M-,' returns to transcript)

(defun emash-ui-open-file (path &optional line other-window)
  "Open PATH (optionally jumping to LINE) and push return marker for `M-,'.
When OTHER-WINDOW is non-nil, open in another window."
  (when (and (stringp path) (not (string-empty-p path)))
    (let ((expanded (expand-file-name path)))
      (if (not (file-exists-p expanded))
          (message "File not found: %s" expanded)
        (xref-push-marker-stack (point-marker))
        (if other-window
            (find-file-other-window expanded)
          (find-file expanded))
        (when (and (integerp line) (> line 0))
          (goto-char (point-min))
          (forward-line (1- line)))))))

(defun emash-ui-open-link (url &optional other-window)
  "Open local URL in Emacs with `M-,' return, or browse a remote URL."
  (cond
   ((or (string-prefix-p "file://" url)
        (not (string-match-p "\\`[[:alpha:]][[:alnum:]+.-]*://" url)))
    (let* ((raw (if (string-prefix-p "file://" url)
                    (url-unhex-string (substring url (length "file://")))
                  url))
           (path raw)
           (line nil))
      (when (string-match "\\`\\(.+?\\)\\(?:#L\\|:\\)\\([0-9]+\\)\\(?::[0-9]+\\|-[0-9L]+\\)?\\'" raw)
        (setq path (match-string 1 raw)
              line (string-to-number (match-string 2 raw))))
      (emash-ui-open-file path line other-window)))
   (t
    (browse-url url))))

;;; Optional Hyperbole integration (zero hard dependency)

(defun emash-ui--resolve-existing-file (raw)
  "Resolve RAW path string to an existing file or directory, or nil."
  (when (and (stringp raw) (not (string-empty-p raw)))
    (let ((direct (expand-file-name raw default-directory)))
      (cond
       ((file-exists-p direct) direct)
       ((and (not (file-name-absolute-p raw))
             (string-match-p "\\.[[:alnum:]]+\\'" raw))
        (when-let* ((proj (ignore-errors (project-current nil default-directory)))
                    (files (ignore-errors (project-files proj)))
                    (suffix (concat "/" raw)))
          (cl-find-if (lambda (f)
                        (or (equal (file-name-nondirectory f) raw)
                            (string-suffix-p suffix f)))
                      files)))
       (t nil)))))

(defun emash-ui--file-token-at-point ()
  "Extract an existing file path and optional line near point, or nil.
Handles CJK text adjacency, surrounding punctuation, `:LINE', `:LINE:COL',
and `#L<line>' suffixes."
  (save-excursion
    (let* ((bol (line-beginning-position))
           (eol (line-end-position))
           (path-chars "a-zA-Z0-9_./:~#+@%=-")
           (beg (progn (skip-chars-backward path-chars bol) (point)))
           (end (progn (skip-chars-forward path-chars eol) (point)))
           (raw (buffer-substring-no-properties beg end)))
      (setq raw (replace-regexp-in-string "[.:]+\\'" "" raw))
      (when (and (not (string-empty-p raw))
                 (or (string-match-p "[/.~]" raw)
                     (string-match-p ":\\(?:[0-9]+\\)" raw)))
        (let ((path raw)
              (line nil))
          (cond
           ((string-match "\\`\\(.+?\\)#L\\([0-9]+\\)\\(?:-[0-9L]+\\)?\\'" raw)
            (setq path (match-string 1 raw)
                  line (string-to-number (match-string 2 raw))))
           ((string-match "\\`\\(.+?\\):\\([0-9]+\\)\\(?::[0-9]+\\)?\\'" raw)
            (setq path (match-string 1 raw)
                  line (string-to-number (match-string 2 raw)))))
          (when-let* ((resolved (emash-ui--resolve-existing-file path)))
            (list :kind 'file :path resolved :line line)))))))

(defun emash-ui--hyperbole-at-point ()
  "Return Hyperbole action target at point in an `emash-mode' buffer, or nil."
  (or
   (when-let* ((url (get-text-property (point) 'emash-link-url)))
     (list :kind 'link :url url))
   (emash-ui--file-token-at-point)
   (when (get-text-property (point) 'emash-fragment-header)
     (when-let* ((state (get-text-property (point) 'emash-fragment-state))
                 (loc (plist-get state :location))
                 (resolved (or (emash-ui--resolve-existing-file loc) loc)))
       (list :kind 'file :path resolved :line nil)))))

(defun emash-ui--hyperbole-act (target &optional other-window)
  "Open Hyperbole TARGET (file or link) resolved in `emash-mode'."
  (pcase (plist-get target :kind)
    ('link (emash-ui-open-link (plist-get target :url) other-window))
    ('file (emash-ui-open-file
            (plist-get target :path) (plist-get target :line) other-window))))

(defun emash-ui--hyperbole-assist (target)
  "Open Hyperbole TARGET in another window (Assist Key)."
  (emash-ui--hyperbole-act target t))

(with-eval-after-load 'hyperbole
  (let ((entry '((and (derived-mode-p 'emash-mode)
                      (setq hkey-value (emash-ui--hyperbole-at-point)))
                 . ((emash-ui--hyperbole-act hkey-value)
                    . (emash-ui--hyperbole-assist hkey-value)))))
    (when (boundp 'hkey-alist)
      (unless (member entry hkey-alist)
        (push entry hkey-alist)))
    (when (boundp 'hmouse-alist)
      (unless (member entry hmouse-alist)
        (push entry hmouse-alist)))))

;;; Collapsible fragments

(defvar emash-ui-header-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'emash-ui-toggle-fold-at-point)
    (define-key map (kbd "TAB") #'emash-ui-toggle-fold-at-point)
    (define-key map (kbd "<mouse-1>") #'emash-ui-toggle-fold-at-point)
    (define-key map (kbd "o") #'emash-ui-open-location-at-point)
    map)
  "Keymap active on collapsible fragment header lines.")

(defun emash-ui-find-fragment (block-id)
  "Return (START . END) of fragment BLOCK-ID in the current buffer, or nil."
  (when-let* ((index emash-ui--fragment-index)
              (marker (gethash block-id index)))
    (let ((pos (and (eq (marker-buffer marker) (current-buffer))
                    (marker-position marker))))
      ;; Only a stale marker needs a scan.  New IDs have no marker at all.
      (unless (and pos (<= (point-min) pos) (< pos (point-max))
                   (equal (get-text-property pos 'emash-block-id) block-id))
        (setq pos (point-min))
        (while (and pos (< pos (point-max))
                    (not (equal (get-text-property pos 'emash-block-id) block-id)))
          (setq pos (next-single-property-change pos 'emash-block-id)))
        (when (and pos (< pos (point-max)))
          (emash-ui--index-put block-id pos)))
      (when (and pos (< pos (point-max)))
        (cons pos (or (next-single-property-change pos 'emash-block-id)
                      (point-max)))))))

(defun emash-ui--mirror-font-lock-face (str)
  "Mirror `face' properties onto `font-lock-face' across STR."
  (let ((pos 0)
        (len (length str)))
    (while (< pos len)
      (let ((next (or (next-single-property-change pos 'face str) len))
            (val (get-text-property pos 'face str)))
        (when val
          (put-text-property pos next 'font-lock-face val str))
        (setq pos next))))
  str)

(defconst emash-ui-fragment-body-indent 2
  "Extra columns added before every fragment body line.
Together with the `  ' base indent used by tool/thinking bodies this lands
the body right after the `▸ ● ' header prefix.")

(defconst emash-ui--body-wrap-cols
  (+ 2 emash-ui-fragment-body-indent)
  "Columns in front of a wrapped body line, measured after the rail.")

(defcustom emash-ui-fragment-header-max-width nil
  "Maximum display width of a fragment header.
When nil, follow the width of the window showing the chat buffer, so a
resize reshapes headers instead of leaving them at a stale width."
  :type '(choice (const :tag "Follow window width" nil)
                 (integer :tag "Fixed columns"))
  :group 'emash)

(defun emash-ui--window-width (&optional window)
  "Return the body width of WINDOW, defaulting to 100 columns when detached."
  (let ((wins (if (window-live-p window)
                  (list window)
                (get-buffer-window-list (current-buffer) nil t))))
    (if wins (apply #'min (mapcar #'window-body-width wins)) 100)))

(defun emash-ui-available-width (reserved &optional window)
  "Return the width left in WINDOW after RESERVED columns (at least 40)."
  (max 40 (- (emash-ui--window-width window) reserved)))

(defun emash-ui--header-budget (suffix)
  "Return the columns available for a header given its SUFFIX.
Leaves room for the fold chevron, the status icon and a small margin."
  (or emash-ui-fragment-header-max-width
      (emash-ui-available-width
       (+ 6 (string-width (substring-no-properties suffix))))))

(defun emash-ui--fit-header (header suffix)
  "Return HEADER truncated to the current header budget, followed by SUFFIX."
  (let ((budget (emash-ui--header-budget suffix)))
    (concat (if (> (string-width header) budget)
                (truncate-string-to-width header budget nil nil "…")
              header)
            suffix)))

(defun emash-ui--indent-body (text)
  "Indent every non-blank line of TEXT to the fragment body column."
  (let ((pad (make-string emash-ui-fragment-body-indent ?\s)))
    (mapconcat (lambda (line)
                 (if (string-empty-p (string-trim line)) "" (concat pad line)))
               (split-string text "\n")
               "\n")))

(defun emash-ui--render-fragment-text (state)
  "Build propertized fragment string from snapshot plist STATE."
  (let* ((block-id (plist-get state :id))
         (suffix (or (plist-get state :suffix) ""))
         (header (emash-ui--fit-header (or (plist-get state :header) "") suffix))
         (body (plist-get state :body))
         (folded (plist-get state :folded))
         (location (plist-get state :location))
         (has-body (and (stringp body) (not (string-empty-p body))))
         (rail (propertize "┆ "
                           'face 'emash-process-rail-face
                           'font-lock-face 'emash-process-rail-face))
         (chevron (cond
                   ((not has-body) "  ")
                   (folded "▸ ")
                   (t "▾ ")))
         (header-line
          (concat
           (propertize (concat (propertize chevron 'face 'emash-meta-face)
                               header)
                       'keymap emash-ui-header-map
                       'mouse-face 'highlight
                       'help-echo (if location
                                      (format "RET/TAB: toggle | o: open %s" location)
                                    "RET/TAB: toggle details")
                       'emash-fragment-header t)
           ;; Keep trailing newline outside `mouse-face' so adjacent folded
           ;; headers do not merge into one contiguous hover-highlight block.
           (propertize "\n"
                       'keymap emash-ui-header-map
                       'emash-fragment-header t)))
         (body-text
          (if (and has-body (not folded))
              (concat (emash-ui--indent-body body)
                      (if (string-suffix-p "\n" body) "" "\n"))
            ""))
         (full (emash-ui--mirror-font-lock-face
                (concat header-line body-text))))
    (add-text-properties
     0 (length full)
     (list 'emash-block-id block-id
           'emash-fragment-state state
           'line-prefix rail
           'wrap-prefix rail
           'read-only t
           'front-sticky '(read-only)
           'rear-nonsticky '(read-only keymap mouse-face line-prefix wrap-prefix
                             font-lock-face emash-fragment-header emash-hang
                             emash-block-id emash-fragment-state))
     full)
    ;; Align wrapped body lines under the body text, not under the header icon.
    (when (> (length body-text) 0)
      (add-text-properties
       (length header-line) (length full)
       (list 'wrap-prefix (concat rail (make-string emash-ui--body-wrap-cols ?\s)))
       full)
      ;; Lines tagged with `emash-hang' hang further right after wrapping.
      (let ((pos (length header-line))
            (end (length full)))
        (while (< pos end)
          (let* ((next (or (next-single-property-change pos 'emash-hang full) end))
                 (extra (get-text-property pos 'emash-hang full)))
            (when (and (integerp extra) (> extra 0))
              (add-text-properties
               pos next
               (list 'wrap-prefix
                     (concat rail
                             (make-string (+ emash-ui--body-wrap-cols extra) ?\s)))
               full))
            (setq pos next)))))
    full))

(cl-defun emash-ui-upsert-fragment
    (block-id &key header suffix body (folded t) auto-fold location)
  "Insert or atomically update collapsible fragment BLOCK-ID.
HEADER is stored untruncated so a window resize can reshape it; SUFFIX
(subtitle, status note) always survives truncation.  Preserves the user's
manual fold toggle when updating an existing block.  The first non-nil
AUTO-FOLD request folds the block once, even during streaming."
  (let* ((bounds (emash-ui-find-fragment block-id))
         (existing (and bounds
                        (get-text-property (car bounds)
                                           'emash-fragment-state)))
         (auto-folded (plist-get existing :auto-folded))
         (effective-folded (cond ((and auto-fold (not auto-folded)) t)
                                 (existing (plist-get existing :folded))
                                 (t folded)))
         (state (list :id block-id
                      :header header
                      :suffix suffix
                      :body body
                      :folded effective-folded
                      :auto-folded (or auto-folded auto-fold)
                      :location location))
         (rendered (emash-ui--render-fragment-text state)))
    (emash-ui-with-transcript-write
      (atomic-change-group
        (if bounds
            (let ((start (car bounds)))
              (emash-ui--replace-region start (cdr bounds) rendered)
              (emash-ui--index-put block-id start)
              (cons start (+ start (length rendered))))
          (save-excursion
            (goto-char (emash-ui-insert-point))
            (let ((start (point)))
              (insert rendered)
              (emash-ui--index-put block-id start)
              (cons start (point)))))))))

(defun emash-ui--replace-region (start end text)
  "Replace the text between START and END with TEXT, keeping point on its text.
Point at END (the boundary shared with the next block) stays at the boundary
even when TEXT has a different length, so a fragment that keeps re-rendering
while streaming cannot yank the cursor to the block start (or the block above)."
  (let* ((pt (point))
         ;; The mark must survive too: without this the anchor collapses onto
         ;; START, so an active meow selection silently grows back to the block
         ;; start on every re-render.
         ;; `mark' signals when unset, so go through the marker; an inactive
         ;; stale mark does not need preserving.
         (mark-pos (and mark-active (marker-position (mark-marker))))
         (active mark-active)
         (old-len (- end start))
         (new-len (length text))
         (moved (lambda (pos)
                  (cond
                   ((< pos start) pos)
                   ((< pos end) (+ start (min (- pos start) new-len)))
                   (t (+ pos (- new-len old-len))))))
         (new-pt (funcall moved pt)))
    (goto-char start)
    (delete-region start end)
    (insert text)
    ;; Lower bound is `point-min', not START: a point *before* the fragment
    ;; must stay where the user put it.
    (goto-char (min (max new-pt (point-min)) (point-max)))
    (when mark-pos
      (set-marker (mark-marker) (min (max (funcall moved mark-pos) (point-min))
                                     (point-max))))
    (setq mark-active active)))

(defun emash-ui--replace-fragment (block-id state)
  "Re-render fragment BLOCK-ID in place from STATE."
  (let ((bounds (emash-ui-find-fragment block-id)))
    (when bounds
      (let ((rendered (emash-ui--render-fragment-text state)))
        (unless (equal-including-properties
                 rendered (buffer-substring (car bounds) (cdr bounds)))
          (emash-ui-with-transcript-write
            (atomic-change-group
              (let ((start (car bounds)))
                (emash-ui--replace-region start (cdr bounds) rendered)
                (emash-ui--index-put block-id start)))))
        t))))

(defvar-local emash-ui--last-render-width nil
  "Last window body width used to lay out fragments in this buffer.")

(defun emash-ui-refresh-fragments ()
  "Re-render every fragment in the current buffer for the current width.
Called after the window width changes so header truncation and soft wrapping
follow the frame instead of the width that was current when the block landed."
  (interactive)
  (setq emash-ui--last-render-width (emash-ui--window-width))
  (let ((ids nil)
        (seen (make-hash-table :test 'equal))
        (inhibit-redisplay t))
    (save-excursion
      (goto-char (point-min))
      (while (< (point) (point-max))
        (let* ((id (get-text-property (point) 'emash-block-id))
               (next (or (next-single-property-change (point) 'emash-block-id)
                         (point-max))))
          (when (and id (not (gethash id seen)))
            (puthash id t seen)
            (push id ids))
          (goto-char next))))
    (dolist (id (nreverse ids))
      (let ((bounds (emash-ui-find-fragment id)))
        (when bounds
          (let ((state (get-text-property (car bounds) 'emash-fragment-state)))
            (when state
              (emash-ui--replace-fragment id state))))))))

(defvar-local emash-ui--refresh-timer nil
  "Pending debounce timer that re-renders fragments after a resize.")

(defun emash-ui--refresh-timer-fn (buffer)
  "Re-render BUFFER's fragments once a width resize has settled."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq emash-ui--refresh-timer nil)
      (unless (eql (emash-ui--window-width) emash-ui--last-render-width)
        (emash-ui-refresh-fragments)))))

(defun emash-ui-schedule-refresh (buffer)
  "Schedule a debounced fragment re-render for BUFFER."
  (with-current-buffer buffer
    (unless (timerp emash-ui--refresh-timer)
      (setq emash-ui--refresh-timer
            (run-at-time 0.15 nil #'emash-ui--refresh-timer-fn buffer)))))

(defun emash-ui--on-frame-size-change (frame)
  "Re-render fragments in `emash-mode' buffers shown in FRAME on width change."
  (dolist (win (window-list frame 'nomini))
    (let ((buf (window-buffer win)))
      (when (and (buffer-live-p buf)
                 (with-current-buffer buf (derived-mode-p 'emash-mode)))
        (with-current-buffer buf
          (let ((width (emash-ui--window-width)))
            (cond
             ((null emash-ui--last-render-width)
              (setq emash-ui--last-render-width width))
             ((not (eql width emash-ui--last-render-width))
              (emash-ui-schedule-refresh buf)))))))))

(add-hook 'window-size-change-functions #'emash-ui--on-frame-size-change)

(defun emash-ui-toggle-fold-at-point (&optional event)
  "Toggle fold state of the fragment at point (or mouse EVENT)."
  (interactive (list last-input-event))
  (when (and event (listp event) (posnp (event-end event)))
    (goto-char (posn-point (event-end event))))
  (let* ((state (get-text-property (point) 'emash-fragment-state))
         (block-id (and state (plist-get state :id))))
    (when block-id
      (let ((new-state (copy-sequence state)))
        (plist-put new-state :folded (not (plist-get state :folded)))
        (emash-ui--replace-fragment block-id new-state)))))

(defun emash-ui-set-fold (block-id folded)
  "Set the fold state of fragment BLOCK-ID to FOLDED and re-render it.
Returns non-nil when the fragment exists and its state actually changed.
Used by transcript auto-focus, which keeps only the newest block expanded."
  (let* ((bounds (emash-ui-find-fragment block-id))
         (state (and bounds (get-text-property (car bounds) 'emash-fragment-state))))
    (when (and state
               (not (eq (and (plist-get state :folded) t) (and folded t))))
      (let ((new-state (copy-sequence state)))
        (plist-put new-state :folded folded)
        (emash-ui--replace-fragment block-id new-state)))))

(defun emash-ui-open-location-at-point ()
  "Open the file location attached to the fragment at point, if any."
  (interactive)
  (let* ((state (get-text-property (point) 'emash-fragment-state))
         (loc (and state (plist-get state :location))))
    (if loc
        (emash-ui-open-file loc)
      (message "No file location on this card"))))

(provide 'emash-ui)
;;; emash-ui.el ends here
