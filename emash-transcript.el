;;; emash-transcript.el --- Shared transcript, diff, and streaming primitives -*- lexical-binding: t; -*-

;; Author: emash contributors
;; Version: 0.1.0
;; Package-Requires: ((emacs "28.1"))

;;; Commentary:
;; Backend-agnostic transcript rendering engine shared across `emash' backends:
;; - JSON/hash-table helpers (`emash-hash-get', `emash-ht')
;; - User messages (`┃ ' left rail), thinking blocks, 50ms coalesced
;;   assistant streaming, Markdown settlement, and `Copy' + token footer
;; - Auto-focus of the newest thinking/tool fragment (older ones fold away)
;; - Timer-coalesced thinking deltas, so long reasoning streams stay responsive
;; - Shared LCS unified diff builder, JSON argument formatting, and tool cards
;;   (headers, commands and JSON values are laid out so a window resize
;;   rewraps/retruncates them instead of freezing the width at render time)
;; - Replay turn slicer and mode-line formatter

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'emash-ui)
(require 'emash-markdown)

(declare-function emash-composer-pending-count "emash-composer" (&optional buffer))
(defvar emash-auto-approve-policy)

;;; Customization

(defcustom emash-process-auto-fold-lines 20
  "Fold a thinking or tool body once it exceeds this many logical lines.
Ignore the header and visual wrapping.  Set to nil to disable this limit."
  :type '(choice natnum (const :tag "Unlimited" nil))
  :group 'emash)

(defcustom emash-max-tool-output-chars 16000
  "Maximum characters kept in a single tool/thinking card body (nil disables).
When exceeded, head and tail are preserved with a truncation marker."
  :type '(choice (integer :tag "Max characters")
                 (const :tag "Unlimited" nil))
  :group 'emash)

(defcustom emash-transcript-thought-refresh-interval 0.12
  "Seconds between thinking re-renders while reasoning streams in.
Reasoning arrives token by token; re-rendering the fragment for every delta
freezes the buffer on long thinking, so deltas are coalesced on a timer."
  :type 'number
  :group 'emash)

(defcustom emash-max-replay-turns 20
  "Maximum recent user turns rendered when loading a session (nil loads all).
Press `C-u C-c C-r' in a chat buffer to temporarily load the full history."
  :type '(choice (integer :tag "Recent turns")
                 (const :tag "Load all turns" nil))
  :group 'emash)

;;; Hash-table / alist helpers

(defun emash-hash-get (obj key &optional default)
  "Fetch string or symbol KEY from hash-table or alist OBJ, or return DEFAULT."
  (cond
   ((hash-table-p obj)
    (gethash key obj default))
   ((consp obj)
    (let* ((sym (if (symbolp key) key (intern key)))
           (str (if (stringp key) key (symbol-name key)))
           (cell (or (assq sym obj) (assoc str obj))))
      (if cell (cdr cell) default)))
   (t default)))

(defun emash-ht (&rest kvs)
  "Build a string-keyed hash-table from alternating KEY VAL pairs in KVS."
  (let ((ht (make-hash-table :test 'equal)))
    (while kvs
      (puthash (pop kvs) (pop kvs) ht))
    ht))

;;; Buffer-local transcript state

(defconst emash-transcript--reply-prefix "  "
  "Display prefix for assistant replies and their footer.")

(defvar-local emash-transcript--busy nil
  "Non-nil while a prompt turn is running.")

(defvar-local emash-transcript--replaying nil
  "Non-nil while batch-replaying session history.")

(defvar-local emash-transcript--stream-start nil
  "Marker at the beginning of the current streaming assistant reply.")

(defvar-local emash-transcript--stream-raw ""
  "Raw Markdown accumulated for the current assistant reply (used for Copy).")

(defvar-local emash-transcript--stream-pending ""
  "Unflushed assistant text chunks waiting for the 50ms coalesce timer.")

(defvar-local emash-transcript--stream-timer nil
  "Active coalesce timer for assistant text chunks.")

(defvar-local emash-transcript--preview-timer nil
  "One-shot Markdown preview after a pause in assistant output.")

(defvar-local emash-transcript--block-offset 0
  "Start of the open prose block in the turn's raw Markdown.")

(defvar-local emash-transcript--previewed nil
  "Non-nil if the open block is already rendered through the latest flush.")

(defvar-local emash-transcript--thought-id nil
  "Block ID of the active thinking fragment in the current turn.")

(defvar-local emash-transcript--thought-text ""
  "Accumulated reasoning text for the active thinking fragment.")

(defvar-local emash-transcript--thought-counter 0
  "Monotonic counter for thinking block IDs in this buffer.")

(defvar-local emash-transcript--thought-pending nil
  "Reversed list of thinking deltas not yet rendered into the fragment.")

(defvar-local emash-transcript--thought-timer nil
  "Pending coalesce timer for thinking re-renders.")

(defvar-local emash-transcript--active-fragment nil
  "Block ID of the newest thinking/tool fragment auto-expanded by the transcript.
Older fragments are collapsed automatically once a newer one starts.")

(defvar-local emash-transcript--tools nil
  "Hash-table mapping tool/call ID to stored tool state or snapshot.")

(defvar-local emash-transcript--ctx-used nil
  "Latest reported context tokens used.")

(defvar-local emash-transcript--ctx-size nil
  "Latest reported context window size.")

(defvar-local emash-transcript--title nil
  "Current session title.")

(defvar-local emash-transcript--last-user-text nil
  "Last optimistically rendered user message text (for dedup on echo).")

(defvar-local emash-transcript--last-block-kind nil
  "Kind of the last rendered transcript block: `user', `process', or `assistant'.")

(defvar-local emash-transcript-title-fn nil
  "Buffer-local or global callback (TITLE) invoked when title updates.")

(defvar-local emash-transcript-mode-line-fn nil
  "Buffer-local function returning backend mode-line tokens list.")

(defvar-local emash-transcript-reset-hook nil
  "Buffer-local hook run when `emash-transcript-reset-state' clears state.")

(defun emash-transcript-ensure-blank-line ()
  "Ensure a single blank line separates the previous block from the next one."
  (emash-ui-with-transcript-write
    (save-excursion
      (goto-char (emash-ui-insert-point))
      (unless (bobp)
        (cond
         ((not (eq (char-before) ?\n))
          (insert (propertize "\n\n" 'read-only t 'rear-nonsticky '(read-only))))
         ((not (and (> (point) (1+ (point-min)))
                    (eq (char-before (1- (point))) ?\n)))
          (insert (propertize "\n" 'read-only t 'rear-nonsticky '(read-only)))))))))

(defun emash-transcript-reset-state ()
  "Reset all buffer-local transcript state for a fresh or reloaded buffer."
  (when (timerp emash-transcript--stream-timer)
    (cancel-timer emash-transcript--stream-timer))
  (emash-transcript--cancel-preview)
  (when (timerp emash-transcript--thought-timer)
    (cancel-timer emash-transcript--thought-timer))
  (emash-ui-reset-index)
  (setq emash-transcript--busy nil
        emash-transcript--replaying nil
        emash-transcript--stream-start nil
        emash-transcript--previewed nil
        emash-transcript--stream-raw ""
        emash-transcript--stream-pending ""
        emash-transcript--stream-timer nil
        emash-transcript--thought-id nil
        emash-transcript--thought-text ""
        emash-transcript--thought-pending nil
        emash-transcript--thought-timer nil
        emash-transcript--thought-counter 0
        emash-transcript--active-fragment nil
        emash-transcript--tools (make-hash-table :test 'equal)
        emash-transcript--last-user-text nil
        emash-transcript--last-block-kind nil)
  (run-hooks 'emash-transcript-reset-hook))

(defun emash-transcript-truncate-output (text)
  "Truncate TEXT to `emash-max-tool-output-chars' keeping head and tail."
  (if (and (stringp text)
           (integerp emash-max-tool-output-chars)
           (> emash-max-tool-output-chars 200)
           (> (length text) emash-max-tool-output-chars))
      (let* ((limit emash-max-tool-output-chars)
             (head-len (floor (* limit 0.6)))
             (tail-len (- limit head-len))
             (omitted (- (length text) head-len tail-len)))
        (concat (substring text 0 head-len)
                (format "\n… [truncated %d chars; customize `emash-max-tool-output-chars'] …\n"
                        omitted)
                (substring text (- (length text) tail-len))))
    text))

(defun emash-transcript-set-title (title)
  "Store TITLE in current buffer and invoke `emash-transcript-title-fn'."
  (when (and (stringp title) (not (string-empty-p (string-trim title))))
    (setq emash-transcript--title title)
    (when (functionp emash-transcript-title-fn)
      (funcall emash-transcript-title-fn title))
    (force-mode-line-update)))

;;; Mode-line formatting (pure text, TUI-friendly)

(defun emash-transcript-format-mode-line (&optional backend-items)
  "Format terminal-safe mode-line segment combining shared & BACKEND-ITEMS."
  (let* ((auto-badge (pcase (and (boundp 'emash-auto-approve-policy)
                                  emash-auto-approve-policy)
                       ('rules (propertize "AUTO:rules" 'face 'emash-tool-pending-face))
                       ('all-safe (propertize "AUTO:safe" 'face 'emash-tool-pending-face))
                       ('all (propertize "AUTO:ALL!" 'face 'emash-tool-error-face))
                       (_ nil)))
         (pending-n (if (fboundp 'emash-composer-pending-count)
                        (emash-composer-pending-count (current-buffer))
                      0))
         (pending-badge (when (> pending-n 0)
                          (propertize (format "APPROVAL(%d) C-c C-a" pending-n)
                                      'face 'emash-tool-pending-face)))
         (ctx (when (and (numberp emash-transcript--ctx-used)
                         (numberp emash-transcript--ctx-size)
                         (> emash-transcript--ctx-size 0))
                ;; Escape `%' as `%%' for Emacs `mode-line-format'.
                (format "%d%%%%"
                        (round (* 100.0 (/ (float emash-transcript--ctx-used)
                                           emash-transcript--ctx-size))))))
         (parts (delq nil
                      (append
                       (list (when emash-transcript--busy
                               (propertize "●" 'face 'emash-tool-pending-face))
                             pending-badge
                             auto-badge)
                       backend-items
                       (list ctx)))))
    (concat "<" (string-join parts " · ") ">")))

(defun emash-transcript-mode-line ()
  "Return the mode-line status segment for the current `emash' buffer."
  (let ((backend-items (when (functionp emash-transcript-mode-line-fn)
                         (funcall emash-transcript-mode-line-fn))))
    (emash-transcript-format-mode-line backend-items)))

;;; User messages (`┃ ' left rail, never copied with text)

(defun emash-transcript-user-message (text)
  "Show TEXT with a uniform rail on all lines."
  (emash-transcript-flush-thought)
  (emash-transcript-flush-stream t)
  (setq emash-transcript--thought-id nil
        emash-transcript--thought-text "")
  (let* ((trimmed (string-trim text))
         (rail (propertize "┃ " 'face 'emash-user-rail-face))
         (body (propertize (concat trimmed "\n")
                           'face 'emash-user-body-face
                           'font-lock-face 'emash-user-body-face
                           'line-prefix rail
                           'wrap-prefix rail
                           'read-only t
                           'front-sticky '(read-only)
                           'rear-nonsticky '(read-only face font-lock-face
                                             line-prefix wrap-prefix))))
    (emash-ui-with-transcript-write
      (save-excursion
        (goto-char (emash-ui-insert-point))
        (unless (or (bobp) (eq (char-before) ?\n))
          (insert (propertize "\n" 'read-only t 'rear-nonsticky '(read-only))))
        (unless (bobp)
          (insert (propertize "\n" 'read-only t 'rear-nonsticky '(read-only))))
        (insert body)
        (insert (propertize "\n" 'read-only t 'rear-nonsticky '(read-only)))))
    (setq emash-transcript--last-block-kind 'user)))

;;; Active fragment auto-focus

(defun emash-transcript--long-process-p (body)
  "Return non-nil if BODY exceeds the process line limit."
  (when (and emash-process-auto-fold-lines (stringp body))
    (let ((start 0) (remaining emash-process-auto-fold-lines))
      (while (and (> remaining 0) (< start (length body)))
        (setq start (if-let* ((end (string-search "\n" body start)))
                        (1+ end)
                      (length body))
              remaining (1- remaining)))
      (< start (length body)))))

(defun emash-transcript--focus-fragment (block-id)
  "Mark fragment BLOCK-ID as the newest active block and collapse the previous one.
The active block is rendered expanded by its caller; a manual `TAB'/`RET'
toggle on it is preserved until the next block starts streaming."
  (unless (equal block-id emash-transcript--active-fragment)
    (let ((prev emash-transcript--active-fragment))
      (setq emash-transcript--active-fragment block-id)
      (when prev
        (emash-ui-set-fold prev t)))))

(defun emash-transcript--close-active-fragment ()
  "Fold the auto-expanded fragment once real reply prose starts streaming."
  (when emash-transcript--active-fragment
    (emash-ui-set-fold emash-transcript--active-fragment t)
    (setq emash-transcript--active-fragment nil)))

;;; Thinking blocks

(defun emash-transcript--thought-header ()
  "Return the static thinking fragment header."
  (concat (propertize "✶" 'face 'emash-thinking-face)
          " "
          (propertize "Think" 'face 'emash-tool-title-face)))

(defun emash-transcript--render-thought ()
  "Render accumulated thinking deltas into the active fragment, once."
  (when (timerp emash-transcript--thought-timer)
    (cancel-timer emash-transcript--thought-timer)
    (setq emash-transcript--thought-timer nil))
  (when (and emash-transcript--thought-id emash-transcript--thought-pending)
    (setq emash-transcript--thought-text
          (concat emash-transcript--thought-text
                  (string-join (nreverse emash-transcript--thought-pending) ""))
          emash-transcript--thought-pending nil)
    (let* ((id emash-transcript--thought-id)
           ;; A fresh fragment always takes focus (and folds the previous
           ;; block); a late tick for an older fragment must not steal it.
           (current (or (null (emash-ui-find-fragment id))
                        (null emash-transcript--active-fragment)
                        (equal emash-transcript--active-fragment id)))
           (body (propertize (concat "  "
                                     (replace-regexp-in-string
                                      "\n" "\n  "
                                      (emash-transcript-truncate-output
                                       (string-trim emash-transcript--thought-text))))
                             'face 'emash-meta-face)))
      (when current
        (emash-transcript--focus-fragment id))
      (emash-ui-upsert-fragment
       id :header (emash-transcript--thought-header) :body body :folded nil
       :auto-fold (emash-transcript--long-process-p body))
      (when current
        (setq emash-transcript--last-block-kind 'process)))))

(defun emash-transcript--thought-timer-fn (buffer)
  "Render pending thinking in BUFFER once the coalesce interval elapsed."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq emash-transcript--thought-timer nil)
      (emash-transcript--render-thought))))

(defun emash-transcript-flush-thought ()
  "Render any queued thinking deltas immediately.
Called before the transcript switches to a tool card, the reply, or a new
user turn, so no reasoning text is lost when the fragment is finalized."
  (emash-transcript--render-thought))

(defun emash-transcript-thought-chunk (text)
  "Queue thinking delta TEXT for the active thinking fragment.
Deltas are coalesced onto `emash-transcript-thought-refresh-interval' before
the fragment is re-rendered, which keeps long reasoning streams responsive."
  (when (and (stringp text) (not (string-empty-p text)))
    (when (eq emash-transcript--last-block-kind 'assistant)
      (emash-transcript-flush-stream t)
      (emash-transcript-ensure-blank-line))
    (let ((fresh (null emash-transcript--thought-id)))
      (when fresh
        (setq emash-transcript--thought-counter
              (1+ emash-transcript--thought-counter)
              emash-transcript--thought-id
              (format "thought-%d" emash-transcript--thought-counter)
              emash-transcript--thought-text ""))
      (push text emash-transcript--thought-pending)
      ;; Show the header right away, then coalesce the stream.
      (if fresh
          (emash-transcript--render-thought)
        (unless (timerp emash-transcript--thought-timer)
          (setq emash-transcript--thought-timer
                (run-at-time emash-transcript-thought-refresh-interval nil
                             #'emash-transcript--thought-timer-fn
                             (current-buffer))))))))

;;; Tool dots, LCS diffs, and shared tool cards

(defun emash-transcript-tool-dot (status)
  "Return a status-colored leading dot for tool STATUS."
  (pcase status
    ("completed" (propertize "●" 'face 'emash-tool-success-face))
    ("pending"   (propertize "●" 'face 'emash-tool-pending-face))
    ("stopped"   (propertize "●" 'face 'emash-meta-face))
    ((or "failed" "error" "cancelled")
     (propertize "●" 'face 'emash-tool-error-face))
    (_ (propertize "●" 'face 'emash-tool-running-face))))

(defun emash-transcript--diff-lcs-ops (old-vec new-vec)
  "Return list of (OP . LINE) for vectors OLD-VEC and NEW-VEC."
  (let* ((m (length old-vec))
         (n (length new-vec)))
    (if (> (* m n) 65536)
        (let ((ops nil))
          (dotimes (i m) (push (cons 'del (aref old-vec i)) ops))
          (dotimes (j n) (push (cons 'add (aref new-vec j)) ops))
          (nreverse ops))
      (let* ((cols (1+ n))
             (dp (make-vector (* (1+ m) cols) 0)))
        (cl-loop for i from (1- m) downto 0 do
                 (cl-loop for j from (1- n) downto 0 do
                          (let ((idx (+ (* i cols) j)))
                            (aset dp idx
                                  (if (equal (aref old-vec i) (aref new-vec j))
                                      (1+ (aref dp (+ (* (1+ i) cols) (1+ j))))
                                    (max (aref dp (+ (* (1+ i) cols) j))
                                         (aref dp (+ (* i cols) (1+ j)))))))))
        (let ((i 0) (j 0) (ops nil))
          (while (or (< i m) (< j n))
            (cond
             ((and (< i m) (< j n)
                   (equal (aref old-vec i) (aref new-vec j)))
              (push (cons 'ctx (aref old-vec i)) ops)
              (setq i (1+ i) j (1+ j)))
             ((and (< i m)
                   (or (= j n)
                       (>= (aref dp (+ (* (1+ i) cols) j))
                           (aref dp (+ (* i cols) (1+ j))))))
              (push (cons 'del (aref old-vec i)) ops)
              (setq i (1+ i)))
             (t
              (push (cons 'add (aref new-vec j)) ops)
              (setq j (1+ j)))))
          (nreverse ops))))))

(defun emash-transcript-diff-hunk-lines (old-text new-text)
  "Compute formatted diff lines and (ADDS DELS) between OLD-TEXT and NEW-TEXT."
  (let* ((split-clean (lambda (s)
                        (when (stringp s)
                          (let ((ls (split-string s "\n")))
                            (when (and (> (length ls) 1)
                                       (string-empty-p (car (last ls))))
                              (setq ls (butlast ls)))
                            ls))))
         (old-lines (funcall split-clean old-text))
         (new-lines (funcall split-clean new-text))
         (adds 0)
         (dels 0)
         (out nil))
    (if (null old-lines)
        (dolist (ln new-lines)
          (setq adds (1+ adds))
          (push (propertize (concat "  + " ln) 'face 'emash-diff-add-face)
                out))
      (let* ((ctx 3)
             (prefix 0)
             (old-len (length old-lines))
             (new-len (length new-lines)))
        (while (and (< prefix old-len) (< prefix new-len)
                    (equal (nth prefix old-lines) (nth prefix new-lines)))
          (setq prefix (1+ prefix)))
        (let ((suffix 0))
          (while (and (< (+ prefix suffix) old-len)
                      (< (+ prefix suffix) new-len)
                      (equal (nth (- old-len 1 suffix) old-lines)
                             (nth (- new-len 1 suffix) new-lines)))
            (setq suffix (1+ suffix)))
          (let* ((ctx-pre (min ctx prefix))
                 (ctx-suf (min ctx suffix))
                 (old-mid (vconcat (cl-subseq old-lines prefix (- old-len suffix))))
                 (new-mid (vconcat (cl-subseq new-lines prefix (- new-len suffix))))
                 (ops (emash-transcript--diff-lcs-ops old-mid new-mid))
                 (head-ctx (cl-loop for k from 0 below ctx-pre
                                    collect (cons 'ctx (nth (+ (- prefix ctx-pre) k)
                                                            old-lines))))
                 (tail-ctx (cl-loop for k from 0 below ctx-suf
                                    collect (cons 'ctx (nth (+ (- old-len suffix) k)
                                                            old-lines))))
                 (full-ops (nconc head-ctx ops tail-ctx)))
            (let* ((len (length full-ops))
                   (keep (make-vector len nil))
                   (prev-kept nil))
              (dotimes (idx len)
                (unless (eq (car (nth idx full-ops)) 'ctx)
                  (cl-loop for k from (max 0 (- idx ctx)) to (min (1- len) (+ idx ctx))
                           do (aset keep k t))))
              (dotimes (idx len)
                (when (aref keep idx)
                  (when (and prev-kept (> (- idx prev-kept) 1))
                    (push (propertize "  ⋯" 'face 'emash-diff-context-face) out))
                  (setq prev-kept idx)
                  (pcase (car (nth idx full-ops))
                    ('del
                     (setq dels (1+ dels))
                     (push (propertize (concat "  - " (cdr (nth idx full-ops)))
                                       'face 'emash-diff-del-face)
                           out))
                    ('add
                     (setq adds (1+ adds))
                     (push (propertize (concat "  + " (cdr (nth idx full-ops)))
                                       'face 'emash-diff-add-face)
                           out))
                    (_
                     (push (propertize (concat "    " (cdr (nth idx full-ops)))
                                       'face 'emash-diff-context-face)
                           out))))))))))
    (list (nreverse out) adds dels)))

(defun emash-transcript-format-diff-hunks (hunks &optional sep-between-p)
  "Render list of (PATH OLD-TEXT NEW-TEXT) HUNKS into aligned +/- lines.
When SEP-BETWEEN-P is non-nil, inserts `⋯' between distinct hunks without paths."
  (let ((lines nil)
        (total-adds 0)
        (total-dels 0)
        (first t))
    (dolist (h hunks)
      (pcase-let* ((`(,path ,old-text ,new-text) h)
                   (res (emash-transcript-diff-hunk-lines old-text new-text))
                   (dlines (nth 0 res))
                   (adds (nth 1 res))
                   (dels (nth 2 res)))
        (setq total-adds (+ total-adds adds)
              total-dels (+ total-dels dels))
        (when (and sep-between-p (not first) (null path))
          (push (propertize "  ⋯" 'face 'emash-diff-context-face) lines))
        (setq first nil)
        (when path
          (push (propertize (concat "  " (abbreviate-file-name path))
                            'face 'emash-diff-path-face)
                lines))
        (if dlines
            (setq lines (nconc (nreverse dlines) lines))
          (push (propertize "  (no text changes)"
                            'face 'emash-diff-context-face)
                lines))))
    (when lines
      (push (propertize (format "  └ +%d -%d" total-adds total-dels)
                        'face 'emash-meta-face)
            lines)
      (emash-transcript-truncate-output
       (string-join (nreverse lines) "\n")))))

;;; Tool argument (JSON) display

(defun emash-transcript--json-scalar (value)
  "Return a display string for scalar JSON-ish VALUE."
  (cond
   ((stringp value) value)
   ((eq value t) "true")
   ((eq value :false) "false")
   ((or (null value) (eq value :null)) "null")
   ((numberp value) (number-to-string value))
   ((keywordp value) (substring (symbol-name value) 1))
   ((symbolp value) (symbol-name value))
   (t (format "%s" value))))

(defun emash-transcript--json-key-order (obj)
  "Return hash table OBJ's keys sorted by display name for stable cards."
  (sort (hash-table-keys obj)
        (lambda (a b)
          (string< (emash-transcript--json-scalar a)
                   (emash-transcript--json-scalar b)))))

(defun emash-transcript--json-block-p (value)
  "Return non-nil when VALUE should be rendered as an indented block."
  (or (and (hash-table-p value) (> (hash-table-count value) 0))
      (and (vectorp value) (> (length value) 0)
           (cl-some #'emash-transcript--json-block-p (append value nil)))))

(defun emash-transcript--json-inline (value)
  "Return a single-line display string for JSON-ish VALUE."
  (cond
   ((hash-table-p value)
    (concat "{"
            (string-join
             (cl-loop for key in (emash-transcript--json-key-order value)
                      collect (format "%s: %s"
                                      (emash-transcript--json-scalar key)
                                      (emash-transcript--json-inline
                                       (gethash key value))))
             ", ")
            "}"))
   ((and (vectorp value) (not (stringp value)))
    (concat "[" (string-join (mapcar #'emash-transcript--json-inline
                                     (append value nil))
                             ", ") "]"))
   ((stringp value)
    (replace-regexp-in-string "[ \t\n\r]+" " " (string-trim value)))
   (t (emash-transcript--json-scalar value))))

(defun emash-transcript--json-arg-lines (value indent)
  "Return display lines for JSON-ish VALUE, prefixed by INDENT spaces.
One key per line; multi-line strings and nested objects get nested blocks."
  (let ((pad (make-string indent ?\s))
        (child (+ indent 2)))
    (cond
     ((and (hash-table-p value) (> (hash-table-count value) 0))
      (cl-loop for key in (emash-transcript--json-key-order value)
               append (let ((name (emash-transcript--json-scalar key))
                            (val (gethash key value)))
                        (cond
                         ((emash-transcript--json-block-p val)
                          (cons (format "%s%s:" pad name)
                                (emash-transcript--json-arg-lines val child)))
                         ((and (stringp val) (string-match-p "\n" (string-trim val)))
                          (cons (format "%s%s:" pad name)
                                (mapcar (lambda (line)
                                          (concat (make-string child ?\s)
                                                  (string-trim-right line "\r")))
                                        (split-string (string-trim val) "\n"))))
                         (t (list (format "%s%s: %s" pad name
                                          (emash-transcript--json-inline val))))))))
     ((and (vectorp value) (not (stringp value)))
      (cl-loop for item across value
               append (if (emash-transcript--json-block-p item)
                          (let ((sub (emash-transcript--json-arg-lines item child)))
                            (cons (concat pad "- "
                                          (string-remove-prefix
                                           (make-string child ?\s) (car sub)))
                                  (cdr sub)))
                        (list (format "%s- %s" pad
                                      (emash-transcript--json-inline item))))))
     (t (list (concat pad (emash-transcript--json-inline value)))))))

(defun emash-transcript-format-json-args (args)
  "Format tool ARGS hash table as indented multi-line text for a card body.
Keys are sorted so a card does not reshuffle while a tool is running."
  (when (and (hash-table-p args) (> (hash-table-count args) 0))
    (emash-transcript-truncate-output
     (string-join (emash-transcript--json-arg-lines args 0) "\n"))))

(defun emash-transcript--leading-indent (line)
  "Return the number of leading space columns in LINE."
  (let ((idx 0))
    (while (and (< idx (length line)) (eq (aref line idx) ?\s))
      (setq idx (1+ idx)))
    idx))

(defun emash-transcript-format-command-lines (cmd)
  "Return `$ '-flagged display lines for shell command CMD.
Only the first line carries the prompt, later lines line up under the command
text.  Each line is tagged with `emash-hang' so soft wrapping in a narrow
window keeps the continuation under the command text instead of under `$ '."
  (let ((logical (split-string (string-trim-right cmd) "\n")))
    (cl-loop for line in logical
             for idx from 0
             for body = (if (zerop idx)
                            (concat "  "
                                    (propertize "$ " 'face 'emash-tool-prompt-face)
                                    line)
                          (concat "    " line))
             collect (propertize
                      body 'emash-hang
                      (if (zerop idx)
                          2
                        (max 0 (- (emash-transcript--leading-indent body) 2)))))))

(defun emash-transcript--read-file-tool-p (kind raw-in)
  "Return non-nil when KIND and RAW-IN describe a file read, not a web fetch."
  (and (equal kind "read")
       (not (and (hash-table-p raw-in)
                 (or (emash-hash-get raw-in "url")
                     (emash-hash-get raw-in "URL"))))))

(defun emash-transcript--skill-tool-p (kind raw-in)
  "Return non-nil when KIND or RAW-IN identifies a skill invocation."
  (or (equal kind "skill")
      (and (hash-table-p raw-in)
           (emash-hash-get raw-in "skill"))))

(cl-defun emash-transcript-format-tool-body
    (&key kind cmd raw-in out-text diff-body exit-code signal pending-note
          footer-error)
  "Build indented body string for a tool card using normalized attributes."
  (let* ((lines nil)
         (hide-output-p (or (emash-transcript--read-file-tool-p kind raw-in)
                            (emash-transcript--skill-tool-p kind raw-in)))
         (trimmed-out (and (not hide-output-p)
                          (stringp out-text)
                          (not (string-empty-p (string-trim out-text)))
                          (emash-transcript-truncate-output out-text))))
    (cond
     ((equal kind "execute")
      (when (and (stringp cmd) (not (string-empty-p (string-trim cmd))))
        (dolist (l (emash-transcript-format-command-lines cmd))
          (push l lines)))
      (when trimmed-out
        (push (propertize "  ────────────────────────────"
                          'face 'emash-divider-face)
              lines)
        (dolist (l (split-string (string-trim-right trimmed-out) "\n"))
          (push (concat "  " (string-trim-right l "\r")) lines)))
      (cond
       ((and (integerp exit-code) (/= exit-code 0))
        (push (propertize (format "  ✗ exit %d" exit-code)
                          'face 'emash-tool-error-face)
              lines))
       ((stringp signal)
        (push (propertize (format "  ✗ killed by signal %s" signal)
                          'face 'emash-tool-error-face)
              lines))))
     ((and (equal kind "edit") diff-body)
      (push diff-body lines)
      (when trimmed-out
        (push (propertize "  ────────────────────────────"
                          'face 'emash-divider-face)
              lines)
        (dolist (l (split-string (string-trim-right trimmed-out) "\n"))
          (push (concat "  " (string-trim-right l "\r")) lines))))
     (t
      (when-let* ((args-text (emash-transcript-format-json-args raw-in)))
        (push (propertize "  IN" 'face 'emash-meta-face) lines)
        (dolist (l (split-string args-text "\n"))
          (push (concat "    " l) lines)))
      (when trimmed-out
        (push (propertize "  OUT" 'face 'emash-meta-face) lines)
        (dolist (l (split-string (string-trim-right trimmed-out) "\n"))
          (push (concat "    " (string-trim-right l "\r")) lines)))))
    (when pending-note
      (push (propertize pending-note 'face 'emash-tool-pending-face) lines))
    (when (and (stringp footer-error) (not (string-empty-p footer-error)))
      (push (propertize footer-error 'face 'emash-tool-error-face) lines))
    (when lines
      (string-join (nreverse lines) "\n"))))

(defun emash-transcript-single-line-title (title)
  "Return TITLE collapsed to a single line, or nil when TITLE is not a string.
Backends such as `agy-emash' pass the whole command line as the card title;
the header truncates it while rendering so the width follows the window."
  (when (stringp title)
    (replace-regexp-in-string "[ \t\n\r]+" " " (string-trim title))))

(cl-defun emash-transcript-upsert-tool-card
    (call-id &key title subtitle status body location status-note)
  "Flush stream if needed, then upsert collapsible tool fragment for CALL-ID."
  (emash-transcript-flush-thought)
  (let ((was-assistant (eq emash-transcript--last-block-kind 'assistant)))
    (emash-transcript-flush-stream t)
    (when was-assistant
      (emash-transcript-ensure-blank-line)))
  (setq emash-transcript--thought-id nil
        emash-transcript--thought-text "")
  (let* ((id (format "tool-%s" call-id))
         (header (concat (emash-transcript-tool-dot status)
                         " "
                         (propertize (or (emash-transcript-single-line-title title) "")
                                     'face 'emash-tool-title-face)))
         ;; The suffix stays outside the truncatable header on purpose.
         (suffix (concat (or subtitle "") (or status-note ""))))
    (emash-transcript--focus-fragment id)
    (emash-ui-upsert-fragment
     id
     :header header
     :suffix suffix
     :body body
     :folded nil
     :auto-fold (emash-transcript--long-process-p body)
     :location location)
    (setq emash-transcript--last-block-kind 'process)))

;;; Assistant streaming text (50ms coalesced)

(defun emash-transcript--cancel-preview ()
  "Cancel any pending Markdown preview in this chat."
  (when (timerp emash-transcript--preview-timer)
    (cancel-timer emash-transcript--preview-timer)
    (setq emash-transcript--preview-timer nil)))

(defun emash-transcript--preview-stream (buf)
  "Render BUF's open block without ending the stream or adding a footer."
  (when (buffer-live-p buf)
    (with-current-buffer buf
      (setq emash-transcript--preview-timer nil)
      (when (and emash-transcript--stream-start
                 (string-empty-p emash-transcript--stream-pending))
        (emash-transcript--render-stream)))))

(defun emash-transcript--flush-pending-buffer (buf)
  "Flush pending assistant chunks into live buffer BUF."
  (when (buffer-live-p buf)
    (with-current-buffer buf
      (setq emash-transcript--stream-timer nil)
      (unless (string-empty-p emash-transcript--stream-pending)
        (let ((chunk emash-transcript--stream-pending)
              (raw emash-transcript--stream-raw))
          (setq emash-transcript--stream-pending ""
                emash-transcript--stream-raw
                (concat raw chunk))
          (when (and (null emash-transcript--stream-start)
                     (eq emash-transcript--last-block-kind 'process))
            (emash-transcript-ensure-blank-line))
          (emash-ui-with-transcript-write
            (save-excursion
              (goto-char (emash-ui-insert-point))
              (when (and emash-transcript--previewed (not (string-suffix-p "\n" raw)))
                ;; The renderer supplied a newline before the composer.
                (delete-char -1))
              (setq emash-transcript--previewed nil)
              (unless emash-transcript--stream-start
                (setq emash-transcript--block-offset (length raw))
                (unless (or (bobp) (eq (char-before) ?\n))
                  (insert (propertize "\n" 'read-only t
                                      'rear-nonsticky '(read-only))))
                (setq emash-transcript--stream-start (copy-marker (point))))
              (insert (propertize chunk
                                  'read-only t
                                  'line-prefix emash-transcript--reply-prefix
                                  'wrap-prefix emash-transcript--reply-prefix
                                  'front-sticky '(read-only)
                                  'rear-nonsticky '(read-only line-prefix wrap-prefix)))))
          (setq emash-transcript--last-block-kind 'assistant)
          (unless emash-transcript--replaying
            (emash-transcript--cancel-preview)
            (setq emash-transcript--preview-timer
                  (run-at-time 0.5 nil #'emash-transcript--preview-stream buf))))))))

(defun emash-transcript-assistant-chunk (text)
  "Queue assistant text delta TEXT for coalesced insertion."
  (when (and (stringp text) (not (string-empty-p text)))
    (emash-transcript-flush-thought)
    (emash-transcript--close-active-fragment)
    (setq emash-transcript--thought-id nil
          emash-transcript--thought-text "")
    (setq emash-transcript--stream-pending
          (concat emash-transcript--stream-pending text))
    (if (or emash-transcript--replaying
            (null emash-transcript--stream-start))
        (emash-transcript--flush-pending-buffer (current-buffer))
      (unless (timerp emash-transcript--stream-timer)
        (setq emash-transcript--stream-timer
              (run-at-time 0.05 nil
                           #'emash-transcript--flush-pending-buffer
                           (current-buffer)))))))

(defun emash-transcript--render-stream ()
  "Render the open block from source so partial Markdown can be completed."
  (unless emash-transcript--previewed
    (let* ((raw (substring emash-transcript--stream-raw emash-transcript--block-offset))
           (window (get-buffer-window (current-buffer) t))
           (text
            (with-temp-buffer
              (insert raw)
              (unless (eq (char-before) ?\n) (insert "\n"))
              (emash-markdown-render-region (point-min) (point-max) window)
              (let ((inhibit-read-only t))
                (put-text-property (point-min) (point-max) 'line-prefix
                                   emash-transcript--reply-prefix)
                (goto-char (point-min))
                (while (not (eobp))
                  (let ((start (point))
                        (prefix (get-text-property (point) 'wrap-prefix)))
                    (forward-line 1)
                    (put-text-property start (point) 'wrap-prefix
                                       (concat emash-transcript--reply-prefix prefix)))))
              (buffer-string))))
      (emash-ui-with-transcript-write
        (emash-ui--replace-region (marker-position emash-transcript--stream-start)
                                  (emash-ui-insert-point) text))
      (setq emash-transcript--previewed t))))

(defun emash-transcript-flush-stream (&optional format-markdown)
  "Flush pending assistant text; optionally render Markdown and close block."
  (when (timerp emash-transcript--stream-timer)
    (cancel-timer emash-transcript--stream-timer)
    (setq emash-transcript--stream-timer nil))
  (emash-transcript--flush-pending-buffer (current-buffer))
  (when format-markdown
    (emash-transcript--cancel-preview)
    (when emash-transcript--stream-start
      (emash-transcript--render-stream)
      (set-marker emash-transcript--stream-start nil)
      (setq emash-transcript--stream-start nil
            emash-transcript--previewed nil))))

;;; Reply footer & errors

(defun emash-transcript--end-turn ()
  "Settle pending output, clear turn state and return the raw reply."
  (emash-transcript-flush-thought)
  (emash-transcript-flush-stream t)
  (emash-transcript--close-active-fragment)
  (prog1 emash-transcript--stream-raw
    (setq emash-transcript--busy nil
          emash-transcript--stream-raw ""
          emash-transcript--thought-id nil
          emash-transcript--thought-text "")))

(defun emash-transcript-finish-turn (&optional total-tokens out-tokens stop-reason normal-stops)
  "Finalize the active turn, render Markdown, and paint reply footer.
NORMAL-STOPS is a list of stop reason strings that should not paint a badge."
  (let ((raw-copy (emash-transcript--end-turn)))
    (let ((items nil)
          (ok-stops (or normal-stops '("end_turn" "completed"))))
      (when (and (stringp raw-copy) (not (string-empty-p (string-trim raw-copy))))
        (let ((map (make-sparse-keymap))
              (copy-fn (lambda ()
                         (interactive)
                         (kill-new raw-copy)
                         (message "Copied reply to kill ring"))))
          (define-key map (kbd "RET") copy-fn)
          (define-key map (kbd "<mouse-1>") copy-fn)
          (push (propertize "Copy"
                            'face 'emash-button-face
                            'mouse-face 'highlight
                            'keymap map
                            'help-echo "Copy raw Markdown reply")
                items)))
      (when (and (integerp total-tokens) (> total-tokens 0))
        (push (propertize (if (and (integerp out-tokens) (> out-tokens 0))
                              (format "%d tok (%d out)" total-tokens out-tokens)
                            (format "%d tok" total-tokens))
                          'face 'emash-meta-face)
              items))
      (when (and (stringp stop-reason)
                 (not (member stop-reason ok-stops)))
        (push (propertize (format "[%s]" stop-reason)
                          'face 'emash-meta-face)
              items))
      (when items
        (emash-ui-with-transcript-write
          (save-excursion
            (goto-char (emash-ui-insert-point))
            (insert (propertize
                     (concat (string-join (nreverse items)
                                          (propertize " · " 'face 'emash-meta-face))
                             "\n\n")
                     'read-only t
                     'line-prefix emash-transcript--reply-prefix
                     'wrap-prefix emash-transcript--reply-prefix
                     'front-sticky '(read-only)
                     'rear-nonsticky '(read-only keymap mouse-face line-prefix wrap-prefix)))))))
    (force-mode-line-update)))

(defun emash-transcript-error (text)
  "Render a standalone error notice TEXT in the transcript."
  (emash-transcript--end-turn)
  (emash-ui-with-transcript-write
    (save-excursion
      (goto-char (emash-ui-insert-point))
      (insert (propertize (format "● Error: %s\n\n" text)
                          'face 'emash-tool-error-face
                          'read-only t
                          'front-sticky '(read-only)
                          'rear-nonsticky '(read-only)))))
  (force-mode-line-update))

;;; Replay turn trimming helpers

(defun emash-transcript-slice-recent-turns (events max-turns user-event-pred)
  "Keep only events belonging to the latest MAX-TURNS user turns in EVENTS.
USER-EVENT-PRED is called on each event and returns non-nil for a user turn.
Returns (HIDDEN-TURNS . KEPT-EVENTS)."
  (if (not (and (integerp max-turns) (> max-turns 0)))
      (cons 0 events)
    (let ((turn-starts nil)
          (idx 0))
      (dolist (ev events)
        (when (funcall user-event-pred ev)
          (push idx turn-starts))
        (setq idx (1+ idx)))
      (setq turn-starts (nreverse turn-starts))
      (let ((total (length turn-starts)))
        (if (<= total max-turns)
            (cons 0 events)
          (let* ((hidden (- total max-turns))
                 (cut-idx (nth hidden turn-starts)))
            (cons hidden (nthcdr cut-idx events))))))))

(defun emash-transcript-insert-hidden-notice (message)
  "Insert a muted replay truncation notice MESSAGE at the insert point."
  (emash-ui-with-transcript-write
    (save-excursion
      (goto-char (emash-ui-insert-point))
      (insert (propertize message
                          'face 'emash-meta-face
                          'font-lock-face 'emash-meta-face
                          'read-only t
                          'front-sticky '(read-only)
                          'rear-nonsticky '(read-only))))))

(provide 'emash-transcript)
;;; emash-transcript.el ends here
