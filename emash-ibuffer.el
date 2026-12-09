;;; emash-ibuffer.el --- Unified ibuffer-like manager for emash sessions -*- lexical-binding: t; -*-

;; Author: emash contributors
;; Version: 0.1.0
;; Package-Requires: ((emacs "28.1"))

;;; Commentary:
;; Unified, TUI-first `tabulated-list-mode' buffer (`*Emash-Ibuffer*') listing:
;; - All live `emash-mode' chat buffers (`agy-emash-mode', `dsh-emash-mode', …)
;; - Persisted / remote sessions fetched asynchronously from every registered
;;   backend (`emash-ibuffer-register-backend')
;;
;; Live chat buffers and remote sessions sharing (BACKEND . SESSION-ID) are
;; merged into a single row showing live busy/pending status, model/buffer info,
;; directory, and last-updated timestamp.
;;
;; Standard ibuffer keys apply: `RET'/`f' visit, `o' other-window, `v' view,
;; `m'/`u'/`DEL'/`U'/`t' mark, `k' mark-kill buffer, `d' mark-delete/archive,
;; `x' execute marks, `/ b|/ d|/ n|/ o|/ /' filter, `r' rename, `c' new,
;; `A' answer pending, `C' cancel turn, `g' refresh, `q' quit.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'tabulated-list)
(require 'emash-ui)
(require 'emash-transcript)
(require 'emash-composer)
(require 'emash-session)
(require 'emash-chat)

(defcustom emash-ibuffer-buffer-name "*Emash-Ibuffer*"
  "Name of the unified `emash' session ibuffer."
  :type 'string
  :group 'emash)

(defvar emash-ibuffer-backends nil
  "Alist mapping backend ID strings to descriptor plists.
Registered via `emash-ibuffer-register-backend'.")

(defvar emash-ibuffer-before-refresh-hook nil
  "Hook run before `emash-ibuffer' queries registered backends.
Can be used in user config to `require' desired agent packages lazily.")

(defvar emash-ibuffer--confirm-fn nil
  "Optional test override (PROMPT) replacing `yes-or-no-p' on `x' execute.")

;;; Backend registration & normalization

;;;###autoload
(defun emash-ibuffer-register-backend (id &rest props)
  "Register or update `emash-ibuffer' backend ID with keyword PROPS.
Supported PROPS:
  :label      Display label string (defaults to ID)
  :mode       Major mode symbol deriving from `emash-mode'
  :list-fn    Function (CWD CALLBACK) calling (CALLBACK OK ITEMS-OR-ERR)
  :open-fn    Function (SESSION-ID CWD TITLE) opening/replaying a session
  :new-fn     Function (CWD) creating a new session
  :rename-fn  Optional function (SESSION-ID TITLE CALLBACK)
  :archive-fn Optional function (SESSION-ID CALLBACK)
  :model-fn   Optional function (BUFFER) returning short model string"
  (let* ((cell (assoc id emash-ibuffer-backends))
         (plist (plist-put (copy-sequence props) :id id)))
    (unless (plist-get plist :label)
      (setq plist (plist-put plist :label id)))
    (if cell
        (setcdr cell plist)
      (setq emash-ibuffer-backends
            (append emash-ibuffer-backends (list (cons id plist)))))
    plist))

(defun emash-ibuffer--backend-spec (id)
  "Return descriptor plist for backend ID, or nil."
  (cdr (assoc id emash-ibuffer-backends)))

(defun emash-ibuffer--backend-for-buffer (buf)
  "Determine backend ID string for live chat buffer BUF."
  (with-current-buffer buf
    (or emash-chat--backend
        (cl-loop for (id . spec) in emash-ibuffer-backends
                 for mode = (plist-get spec :mode)
                 when (and mode (derived-mode-p mode))
                 return id)
        (let ((mn (if (stringp mode-name) (downcase mode-name) "emash")))
          (string-remove-suffix "-mode" mn)))))

(defun emash-ibuffer--parse-epoch (val)
  "Convert epoch ms number or ISO-8601 string VAL to float seconds, or nil."
  (cond
   ((numberp val)
    (if (> val 100000000000) (/ (float val) 1000.0) (float val)))
   ((and (stringp val) (not (string-empty-p val)))
    (let ((parsed (ignore-errors (date-to-time val))))
      (when parsed (float-time parsed))))
   (t nil)))

;;; Buffer-local ibuffer state

(defvar-local emash-ibuffer--cwd nil
  "Hint directory for creating new sessions from this ibuffer.")

(defvar-local emash-ibuffer--rows nil
  "Hash-table mapping row ID string to merged session plist.")

(defvar-local emash-ibuffer--remote-items nil
  "Hash-table mapping backend ID string to cached normalized item lists.")

(defvar-local emash-ibuffer--backend-status nil
  "Hash-table mapping backend ID string to `loading', `ok', or error string.")

(defvar-local emash-ibuffer--marks nil
  "Hash-table mapping row ID string to mark char (`?*', `?K', `?D').")

(defvar-local emash-ibuffer--filters nil
  "Active filter plist (:backend STR :dir REGEXP :name REGEXP :live-only BOOL).")

(defvar-local emash-ibuffer--refresh-seq 0
  "Monotonic generation counter ignoring stale async backend callbacks.")

;;; Keymap & mode

(defvar emash-ibuffer-filter-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "b") #'emash-ibuffer-filter-by-backend)
    (define-key map (kbd "d") #'emash-ibuffer-filter-by-directory)
    (define-key map (kbd "n") #'emash-ibuffer-filter-by-name)
    (define-key map (kbd "o") #'emash-ibuffer-toggle-live-only)
    (define-key map (kbd "/") #'emash-ibuffer-filter-disable)
    map)
  "Prefix keymap bound at `/' in `emash-ibuffer-mode'.")

(defvar emash-ibuffer-mark-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "b") #'emash-ibuffer-mark-by-backend)
    (define-key map (kbd "l") #'emash-ibuffer-mark-live-buffers)
    map)
  "Prefix keymap bound at `*' in `emash-ibuffer-mode'.")

(defvar emash-ibuffer-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map tabulated-list-mode-map)
    (define-key map (kbd "RET") #'emash-ibuffer-visit)
    (define-key map (kbd "f") #'emash-ibuffer-visit)
    (define-key map (kbd "SPC") #'emash-ibuffer-visit)
    (define-key map (kbd "o") #'emash-ibuffer-visit-other-window)
    (define-key map (kbd "v") #'emash-ibuffer-view)
    (define-key map (kbd "m") #'emash-ibuffer-mark-forward)
    (define-key map (kbd "u") #'emash-ibuffer-unmark-forward)
    (define-key map (kbd "DEL") #'emash-ibuffer-unmark-backward)
    (define-key map (kbd "U") #'emash-ibuffer-unmark-all)
    (define-key map (kbd "t") #'emash-ibuffer-toggle-marks)
    (define-key map (kbd "k") #'emash-ibuffer-mark-kill)
    (define-key map (kbd "d") #'emash-ibuffer-mark-delete)
    (define-key map (kbd "x") #'emash-ibuffer-do-execute)
    (define-key map (kbd "c") #'emash-ibuffer-create-session)
    (define-key map (kbd "r") #'emash-ibuffer-rename)
    (define-key map (kbd "A") #'emash-ibuffer-answer-permission)
    (define-key map (kbd "C") #'emash-ibuffer-cancel-turn)
    (define-key map (kbd "g") #'emash-ibuffer-refresh)
    (define-key map (kbd "s") #'tabulated-list-sort)
    (define-key map (kbd "/") emash-ibuffer-filter-map)
    (define-key map (kbd "*") emash-ibuffer-mark-map)
    (define-key map (kbd "n") #'next-line)
    (define-key map (kbd "p") #'previous-line)
    map)
  "Keymap for `emash-ibuffer-mode'.")

(defun emash-ibuffer--row-epoch (row)
  "Return numeric sort key (seconds since epoch) for ROW."
  (or (plist-get row :updated-epoch)
      (when (buffer-live-p (plist-get row :buffer)) 1e12)
      0.0))

(defun emash-ibuffer--sort-by-updated (a b)
  "Sort predicate ordering `tabulated-list-entries' A and B by newest first."
  (let* ((ra (and (hash-table-p emash-ibuffer--rows)
                  (gethash (car a) emash-ibuffer--rows)))
         (rb (and (hash-table-p emash-ibuffer--rows)
                  (gethash (car b) emash-ibuffer--rows))))
    (< (emash-ibuffer--row-epoch ra) (emash-ibuffer--row-epoch rb))))

(defun emash-ibuffer--sort-by-state (a b)
  "Sort predicate ordering rows by live/pending/busy state weight."
  (let* ((weight (lambda (entry)
                   (let ((r (and (hash-table-p emash-ibuffer--rows)
                                 (gethash (car entry) emash-ibuffer--rows))))
                     (cond
                      ((> (or (plist-get r :pending) 0) 0) 4)
                      ((plist-get r :busy) 3)
                      ((buffer-live-p (plist-get r :buffer)) 2)
                      ((plist-get r :running) 1)
                      (t 0))))))
    (< (funcall weight a) (funcall weight b))))

(defun emash-ibuffer--mode-line-status ()
  "Format backend loading/filter summary for `emash-ibuffer-mode' mode-line."
  (let ((loading nil)
        (errs nil)
        (filters nil))
    (when (hash-table-p emash-ibuffer--backend-status)
      (maphash (lambda (id st)
                 (cond
                  ((eq st 'loading) (push id loading))
                  ((stringp st) (push (format "%s:err" id) errs))))
               emash-ibuffer--backend-status))
    (when-let* ((b (plist-get emash-ibuffer--filters :backend)))
      (push (format "backend=%s" b) filters))
    (when-let* ((d (plist-get emash-ibuffer--filters :dir)))
      (push (format "dir~%s" d) filters))
    (when-let* ((n (plist-get emash-ibuffer--filters :name)))
      (push (format "name~%s" n) filters))
    (when (plist-get emash-ibuffer--filters :live-only)
      (push "live" filters))
    (let ((parts nil))
      (when loading
        (push (propertize (format "loading:%s" (string-join (nreverse loading) ","))
                          'face 'emash-tool-pending-face)
              parts))
      (when errs
        (push (propertize (string-join (nreverse errs) " ")
                          'face 'emash-tool-error-face)
              parts))
      (when filters
        (push (propertize (format "[%s]" (string-join (nreverse filters) " "))
                          'face 'emash-thinking-face)
              parts))
      (when parts
        (concat " " (string-join (nreverse parts) " "))))))

(define-derived-mode emash-ibuffer-mode tabulated-list-mode "Emash-Ibuffer"
  "Major mode for managing all live and persisted `emash' sessions."
  (setq tabulated-list-format
        `[("Backend" 7 t)
          ("S" 5 ,#'emash-ibuffer--sort-by-state)
          ("Title" 30 t)
          ("Directory" 24 t)
          ("Info" 20 t)
          ("Updated" 12 ,#'emash-ibuffer--sort-by-updated)])
  (setq tabulated-list-padding 2)
  (setq tabulated-list-sort-key (cons "Updated" t))
  (setq-local truncate-lines t)
  (setq-local mode-line-misc-info
              (append (copy-sequence (default-value 'mode-line-misc-info))
                      '((:eval (emash-ibuffer--mode-line-status)))))
  (setq emash-ibuffer--rows (make-hash-table :test 'equal)
        emash-ibuffer--remote-items (make-hash-table :test 'equal)
        emash-ibuffer--backend-status (make-hash-table :test 'equal)
        emash-ibuffer--marks (make-hash-table :test 'equal))
  (tabulated-list-init-header))

;;; Row collection, merging & rendering

(defun emash-ibuffer--row-id (backend sid buf)
  "Compute stable `equal'-comparable row key for BACKEND, SID, and BUF."
  (if (and (stringp sid) (not (string-empty-p sid)))
      (format "%s:%s" backend sid)
    (format "buf:%s:%s" backend (buffer-name buf))))

(defun emash-ibuffer--collect-live-buffers ()
  "Return normalized row plists for all live `emash-mode' chat buffers."
  (let ((rows nil))
    (dolist (buf (buffer-list))
      (when (buffer-live-p buf)
        (with-current-buffer buf
          (when (derived-mode-p 'emash-mode)
            (let* ((backend (emash-ibuffer--backend-for-buffer buf))
                   (spec (emash-ibuffer--backend-spec backend))
                   (model-fn (plist-get spec :model-fn))
                   (sid emash-chat--session-id)
                   (title (or (and (stringp emash-transcript--title)
                                   (not (string-empty-p (string-trim emash-transcript--title)))
                                   emash-transcript--title)
                              (and sid (emash-chat-short-title sid nil))
                              (buffer-name buf)))
                   (cwd (directory-file-name
                         (expand-file-name (or default-directory "~"))))
                   (pending (emash-composer-pending-count buf))
                   (model (when (functionp model-fn)
                            (ignore-errors (funcall model-fn buf)))))
              (push (list :key (emash-ibuffer--row-id backend sid buf)
                          :backend backend
                          :id sid
                          :buffer buf
                          :title title
                          :cwd cwd
                          :busy (and emash-transcript--busy t)
                          :pending pending
                          :running (and emash-transcript--busy t)
                          :model model)
                    rows))))))
    (nreverse rows)))

(defun emash-ibuffer--merge-rows ()
  "Merge live chat buffers and cached backend items into row plist list."
  (let ((by-key (make-hash-table :test 'equal))
        (order nil))
    ;; 1) Live Emacs chat buffers first
    (dolist (r (emash-ibuffer--collect-live-buffers))
      (let ((k (plist-get r :key)))
        (puthash k r by-key)
        (push k order)))
    ;; 2) Remote/persisted backend sessions
    (when (hash-table-p emash-ibuffer--remote-items)
      (dolist (entry emash-ibuffer-backends)
        (let* ((backend (car entry))
               (items (gethash backend emash-ibuffer--remote-items)))
          (dolist (item items)
            (let* ((sid (or (plist-get item :id) ""))
                   (k (emash-ibuffer--row-id backend sid nil))
                   (existing (gethash k by-key))
                   (updated (plist-get item :updated))
                   (epoch (emash-ibuffer--parse-epoch updated))
                   (cwd (let ((raw (or (plist-get item :cwd) "")))
                          (if (string-empty-p raw) ""
                            (directory-file-name (expand-file-name raw))))))
              (if existing
                  (let ((merged (copy-sequence existing)))
                    (when (and (stringp (plist-get item :title))
                               (not (string-empty-p (plist-get item :title)))
                               (or (null (plist-get existing :title))
                                   (equal (plist-get existing :title) sid)))
                      (setq merged (plist-put merged :title (plist-get item :title))))
                    (when (and cwd (not (string-empty-p cwd)))
                      (setq merged (plist-put merged :cwd cwd)))
                    (when updated
                      (setq merged (plist-put merged :updated updated)
                            merged (plist-put merged :updated-epoch epoch)))
                    (when (plist-get item :running)
                      (setq merged (plist-put merged :running t)))
                    (puthash k merged by-key))
                (puthash k (list :key k
                                 :backend backend
                                 :id sid
                                 :buffer nil
                                 :title (or (plist-get item :title) "Untitled")
                                 :cwd cwd
                                 :busy nil
                                 :pending 0
                                 :running (plist-get item :running)
                                 :updated updated
                                 :updated-epoch epoch
                                 :model nil)
                         by-key)
                (push k order)))))))
    (cl-loop for k in (nreverse order)
             collect (gethash k by-key))))

(defun emash-ibuffer--row-matches-filters-p (row)
  "Return non-nil if ROW satisfies `emash-ibuffer--filters'."
  (let ((f-backend (plist-get emash-ibuffer--filters :backend))
        (f-dir (plist-get emash-ibuffer--filters :dir))
        (f-name (plist-get emash-ibuffer--filters :name))
        (f-live (plist-get emash-ibuffer--filters :live-only))
        (buf (plist-get row :buffer))
        (title (or (plist-get row :title) ""))
        (cwd (or (plist-get row :cwd) ""))
        (bname (or (and (buffer-live-p (plist-get row :buffer))
                        (buffer-name (plist-get row :buffer)))
                   "")))
    (and (or (null f-backend) (equal (plist-get row :backend) f-backend))
         (or (null f-dir) (string-match-p f-dir cwd))
         (or (null f-name)
             (string-match-p f-name title)
             (string-match-p f-name bname))
         (or (null f-live) (buffer-live-p buf)))))

(defun emash-ibuffer--shorten-left (str max-width)
  "Truncate STR from the left with `…' if wider than MAX-WIDTH."
  (if (<= (string-width str) max-width)
      str
    (concat "…"
            (reverse (truncate-string-to-width
                      (reverse str) (max 1 (1- max-width)))))))

(defun emash-ibuffer--row-to-entry (row)
  "Convert merged session plist ROW into a `tabulated-list-entries' item."
  (let* ((k (plist-get row :key))
         (backend (plist-get row :backend))
         (spec (emash-ibuffer--backend-spec backend))
         (label (or (plist-get spec :label) backend))
         (buf (plist-get row :buffer))
         (live-p (buffer-live-p buf))
         (busy (plist-get row :busy))
         (running (plist-get row :running))
         (pending (or (plist-get row :pending) 0))
         (title (or (plist-get row :title) "Untitled"))
         (cwd (or (plist-get row :cwd) ""))
         (dir-disp (if (string-empty-p cwd) "-"
                     (emash-ibuffer--shorten-left (abbreviate-file-name cwd) 24)))
         (model (plist-get row :model))
         (info (cond
                (live-p (buffer-name buf))
                ((and (stringp model) (not (string-empty-p model)))
                 (format "[remote: %s]" model))
                (t "[remote]")))
         (updated (emash-session-format-time (plist-get row :updated)))
         (state-col
          (cond
           ((> pending 0)
            (propertize (format "!%d" pending) 'face 'emash-tool-error-face))
           (busy
            (propertize "●" 'face 'emash-tool-pending-face))
           ((and live-p running)
            (propertize "*●" 'face 'emash-tool-pending-face))
           (live-p
            (propertize "*" 'face 'emash-tool-success-face))
           (running
            (propertize "●" 'face 'emash-tool-pending-face))
           (t
            (propertize "-" 'face 'emash-meta-face))))
         (backend-col
          (propertize label 'face (if (equal backend "dsh")
                                    'emash-prompt-face
                                  'emash-thinking-face)))
         (title-col (propertize (truncate-string-to-width title 30 nil nil "…")
                                'face (if live-p 'bold 'default)))
         (info-col (propertize (truncate-string-to-width info 20 nil nil "…")
                               'face (if live-p 'emash-tool-title-face 'emash-meta-face)))
         (upd-col (propertize (if (string-empty-p updated) (if live-p "live" "-") updated)
                              'face 'emash-meta-face)))
    (list k (vector backend-col state-col title-col dir-disp info-col upd-col))))

(defun emash-ibuffer--apply-marks ()
  "Paint active marks from `emash-ibuffer--marks' onto current buffer."
  (when (hash-table-p emash-ibuffer--marks)
    (save-excursion
      (goto-char (point-min))
      (while (not (eobp))
        (let* ((id (tabulated-list-get-id))
               (mark (and id (gethash id emash-ibuffer--marks))))
          (when mark
            (tabulated-list-put-tag (char-to-string mark) nil)))
        (forward-line 1)))))

(defun emash-ibuffer--repaint ()
  "Rebuild `tabulated-list-entries' from live buffers & cache and redisplay."
  (when (derived-mode-p 'emash-ibuffer-mode)
    (let ((rows (emash-ibuffer--merge-rows))
          (entries nil))
      (clrhash emash-ibuffer--rows)
      (dolist (r rows)
        (puthash (plist-get r :key) r emash-ibuffer--rows)
        (when (emash-ibuffer--row-matches-filters-p r)
          (push (emash-ibuffer--row-to-entry r) entries)))
      (setq tabulated-list-entries (nreverse entries))
      (tabulated-list-print t)
      (emash-ibuffer--apply-marks)
      (force-mode-line-update))))

;;; Interactive commands: refresh & backend polling

(defun emash-ibuffer-refresh (&optional buffers-only)
  "Refresh `*Emash-Ibuffer*' with live buffers and all registered backends.
With prefix argument BUFFERS-ONLY (`C-u g'), skip remote backend queries."
  (interactive "P")
  (unless (derived-mode-p 'emash-ibuffer-mode)
    (user-error "Not in an `emash-ibuffer-mode' buffer"))
  (run-hooks 'emash-ibuffer-before-refresh-hook)
  (let ((buf (current-buffer))
        (seq (setq emash-ibuffer--refresh-seq (1+ emash-ibuffer--refresh-seq)))
        (cwd (or emash-ibuffer--cwd (emash-chat-default-cwd))))
    (unless buffers-only
      (clrhash emash-ibuffer--backend-status)
      (dolist (entry emash-ibuffer-backends)
        (let* ((id (car entry))
               (spec (cdr entry))
               (list-fn (plist-get spec :list-fn)))
          (when (functionp list-fn)
            (puthash id 'loading emash-ibuffer--backend-status)
            (condition-case err
                (funcall list-fn cwd
                         (lambda (ok items-or-err)
                           (when (and (buffer-live-p buf)
                                      (= (buffer-local-value
                                          'emash-ibuffer--refresh-seq buf)
                                         seq))
                             (with-current-buffer buf
                               (if ok
                                   (progn
                                     (puthash id (if (listp items-or-err)
                                                     items-or-err
                                                   (append items-or-err nil))
                                              emash-ibuffer--remote-items)
                                     (puthash id 'ok emash-ibuffer--backend-status))
                                 (puthash id (if (stringp items-or-err)
                                                 items-or-err
                                               (format "%S" items-or-err))
                                          emash-ibuffer--backend-status))
                               (emash-ibuffer--repaint)))))
              (error
               (puthash id (error-message-string err)
                        emash-ibuffer--backend-status)))))))
    (emash-ibuffer--repaint)))

;;; Interactive commands: navigation & session actions

(defun emash-ibuffer--row-at-point ()
  "Return merged session plist at point, or signal user error."
  (let* ((id (tabulated-list-get-id))
         (row (and id (hash-table-p emash-ibuffer--rows)
                   (gethash id emash-ibuffer--rows))))
    (or row (user-error "No session on this line"))))

(defun emash-ibuffer--visit-row (row &optional how)
  "Open or switch to session ROW according to HOW (`switch', `other', `view')."
  (let* ((buf (plist-get row :buffer))
         (backend (plist-get row :backend))
         (sid (plist-get row :id))
         (cwd (or (plist-get row :cwd) emash-ibuffer--cwd default-directory))
         (title (plist-get row :title))
         (spec (emash-ibuffer--backend-spec backend))
         (open-fn (plist-get spec :open-fn)))
    (cond
     ((buffer-live-p buf)
      (pcase how
        ('view (display-buffer buf t))
        ('other (switch-to-buffer-other-window buf))
        (_ (switch-to-buffer buf))))
     ((and (stringp sid) (functionp open-fn))
      (funcall open-fn sid cwd title))
     (t
      (user-error "Cannot open session (no live buffer or opener for %s)" backend)))))

(defun emash-ibuffer-visit ()
  "Switch to or open the session on the current line."
  (interactive)
  (emash-ibuffer--visit-row (emash-ibuffer--row-at-point) 'switch))

(defun emash-ibuffer-visit-other-window ()
  "Switch to or open the session on the current line in another window."
  (interactive)
  (emash-ibuffer--visit-row (emash-ibuffer--row-at-point) 'other))

(defun emash-ibuffer-view ()
  "Display the session buffer at point in another window without selecting it."
  (interactive)
  (emash-ibuffer--visit-row (emash-ibuffer--row-at-point) 'view))

(defun emash-ibuffer-create-session ()
  "Create a new session in the directory at point or current default dir."
  (interactive)
  (unless emash-ibuffer-backends
    (user-error "No emash backends registered"))
  (let* ((row (let ((id (tabulated-list-get-id)))
                (and id (hash-table-p emash-ibuffer--rows)
                     (gethash id emash-ibuffer--rows))))
         (cwd (or (plist-get row :cwd)
                  emash-ibuffer--cwd
                  (emash-chat-default-cwd)))
         (ids (mapcar #'car emash-ibuffer-backends))
         (default-id (or (plist-get row :backend) (car ids)))
         (picked (if (= (length ids) 1)
                     (car ids)
                   (completing-read
                    (format "New session in %s using backend: "
                            (abbreviate-file-name cwd))
                    ids nil t nil nil default-id)))
         (spec (emash-ibuffer--backend-spec picked))
         (new-fn (plist-get spec :new-fn)))
    (if (functionp new-fn)
        (funcall new-fn cwd)
      (user-error "Backend `%s' does not support session creation" picked))))

(defun emash-ibuffer-rename ()
  "Rename the session on the current line (backend RPC or live buffer)."
  (interactive)
  (let* ((row (emash-ibuffer--row-at-point))
         (ibuf (current-buffer))
         (backend (plist-get row :backend))
         (sid (plist-get row :id))
         (buf (plist-get row :buffer))
         (cur (or (plist-get row :title) ""))
         (spec (emash-ibuffer--backend-spec backend))
         (rename-fn (plist-get spec :rename-fn))
         (new-title (string-trim (read-string "Rename session: " cur))))
    (when (string-empty-p new-title)
      (user-error "Title cannot be empty"))
    (cond
     ((and (stringp sid) (functionp rename-fn))
      (funcall rename-fn sid new-title
               (lambda (ok err-str)
                 (if (not ok)
                     (message "Rename failed: %s" (or err-str "error"))
                   (when (buffer-live-p buf)
                     (with-current-buffer buf
                       (emash-transcript-set-title new-title)))
                   (when (buffer-live-p ibuf)
                     (with-current-buffer ibuf
                       ;; Update cached remote title optimistically then refresh
                       (let ((items (gethash backend emash-ibuffer--remote-items)))
                         (dolist (it items)
                           (when (equal (plist-get it :id) sid)
                             (plist-put it :title new-title))))
                       (emash-ibuffer--repaint)))
                   (message "Renamed session to %s" new-title)))))
     ((buffer-live-p buf)
      (with-current-buffer buf
        (emash-transcript-set-title new-title))
      (emash-ibuffer--repaint)
      (message "Renamed local buffer title to %s" new-title))
     (t
      (user-error "Backend `%s' does not support remote session renaming" backend)))))

(defun emash-ibuffer-answer-permission ()
  "Answer queued permission/question for the session at point."
  (interactive)
  (let* ((row (emash-ibuffer--row-at-point))
         (buf (plist-get row :buffer)))
    (if (buffer-live-p buf)
        (with-current-buffer buf
          (emash-answer-permission))
      (emash-composer-answer-pending))
    (emash-ibuffer--repaint)))

(defun emash-ibuffer-cancel-turn ()
  "Cancel running turn for the live chat buffer at point."
  (interactive)
  (let* ((row (emash-ibuffer--row-at-point))
         (buf (plist-get row :buffer)))
    (unless (buffer-live-p buf)
      (user-error "Session at point has no live chat buffer"))
    (with-current-buffer buf
      (emash-cancel))
    (emash-ibuffer--repaint)))

;;; Marks & batch execution

(defun emash-ibuffer--set-mark (tag &optional advance)
  "Set mark character TAG on row at point; move forward when ADVANCE is non-nil."
  (let ((id (tabulated-list-get-id)))
    (unless id (user-error "No session on this line"))
    (if tag
        (puthash id tag emash-ibuffer--marks)
      (remhash id emash-ibuffer--marks))
    (tabulated-list-put-tag (if tag (char-to-string tag) " ") advance)))

(defun emash-ibuffer-mark-forward ()
  "Mark session at point with `*' and move to the next line."
  (interactive)
  (emash-ibuffer--set-mark ?* t))

(defun emash-ibuffer-mark-kill ()
  "Mark live buffer at point with `K' (kill buffer on `x') and move down."
  (interactive)
  (let ((row (emash-ibuffer--row-at-point)))
    (unless (buffer-live-p (plist-get row :buffer))
      (user-error "Session at point has no live Emacs buffer to kill"))
    (emash-ibuffer--set-mark ?K t)))

(defun emash-ibuffer-mark-delete ()
  "Mark session at point with `D' (archive remote/kill buffer on `x')."
  (interactive)
  (let* ((row (emash-ibuffer--row-at-point))
         (backend (plist-get row :backend))
         (spec (emash-ibuffer--backend-spec backend)))
    (unless (or (functionp (plist-get spec :archive-fn))
                (buffer-live-p (plist-get row :buffer)))
      (user-error "Backend `%s' does not support remote archive/delete" backend))
    (emash-ibuffer--set-mark ?D t)))

(defun emash-ibuffer-unmark-forward ()
  "Unmark session at point and move to the next line."
  (interactive)
  (emash-ibuffer--set-mark nil t))

(defun emash-ibuffer-unmark-backward ()
  "Move to previous line and remove its mark."
  (interactive)
  (forward-line -1)
  (when (tabulated-list-get-id)
    (emash-ibuffer--set-mark nil nil)))

(defun emash-ibuffer-unmark-all ()
  "Remove all marks in the ibuffer."
  (interactive)
  (clrhash emash-ibuffer--marks)
  (emash-ibuffer--repaint))

(defun emash-ibuffer-toggle-marks ()
  "Toggle `*' mark across all currently visible rows."
  (interactive)
  (dolist (entry tabulated-list-entries)
    (let ((id (car entry)))
      (if (gethash id emash-ibuffer--marks)
          (remhash id emash-ibuffer--marks)
        (puthash id ?* emash-ibuffer--marks))))
  (emash-ibuffer--repaint))

(defun emash-ibuffer-mark-by-backend (backend)
  "Mark all visible rows belonging to BACKEND."
  (interactive
   (list (completing-read "Mark backend: "
                          (mapcar #'car emash-ibuffer-backends) nil t)))
  (dolist (entry tabulated-list-entries)
    (let* ((id (car entry))
           (row (gethash id emash-ibuffer--rows)))
      (when (equal (plist-get row :backend) backend)
        (puthash id ?* emash-ibuffer--marks))))
  (emash-ibuffer--repaint))

(defun emash-ibuffer-mark-live-buffers ()
  "Mark all visible rows that currently have an open Emacs chat buffer."
  (interactive)
  (dolist (entry tabulated-list-entries)
    (let* ((id (car entry))
           (row (gethash id emash-ibuffer--rows)))
      (when (buffer-live-p (plist-get row :buffer))
        (puthash id ?* emash-ibuffer--marks))))
  (emash-ibuffer--repaint))

(defun emash-ibuffer-do-execute ()
  "Execute queued `K' (kill buffer) and `D' (archive/delete session) marks."
  (interactive)
  (let ((kills nil)
        (deletes nil)
        (ibuf (current-buffer)))
    (maphash (lambda (id mark)
               (when-let* ((row (gethash id emash-ibuffer--rows)))
                 (pcase mark
                   (?K (push row kills))
                   (?D (push row deletes)))))
             emash-ibuffer--marks)
    (when (and (null kills) (null deletes))
      (user-error "No `K' or `D' marks to execute"))
    (let* ((parts (delq nil
                        (list (when kills
                                (format "kill %d buffer%s"
                                        (length kills)
                                        (if (= (length kills) 1) "" "s")))
                              (when deletes
                                (format "archive/delete %d session%s"
                                        (length deletes)
                                        (if (= (length deletes) 1) "" "s"))))))
           (prompt (format "Execute %s? " (string-join parts " and ")))
           (confirmed (if (functionp emash-ibuffer--confirm-fn)
                          (funcall emash-ibuffer--confirm-fn prompt)
                        (yes-or-no-p prompt))))
      (when confirmed
        (dolist (row kills)
          (remhash (plist-get row :key) emash-ibuffer--marks)
          (when-let* ((b (plist-get row :buffer)))
            (when (buffer-live-p b)
              (kill-buffer b))))
        (dolist (row deletes)
          (let* ((k (plist-get row :key))
                 (backend (plist-get row :backend))
                 (sid (plist-get row :id))
                 (buf (plist-get row :buffer))
                 (spec (emash-ibuffer--backend-spec backend))
                 (archive-fn (plist-get spec :archive-fn)))
            (remhash k emash-ibuffer--marks)
            (when (buffer-live-p buf)
              (kill-buffer buf))
            (when (and (stringp sid) (functionp archive-fn))
              (funcall archive-fn sid
                       (lambda (ok err-str)
                         (if (not ok)
                             (message "Archive %s failed: %s"
                                      sid (or err-str "error"))
                           (when (buffer-live-p ibuf)
                             (with-current-buffer ibuf
                               (puthash backend
                                        (cl-remove-if
                                         (lambda (it)
                                           (equal (plist-get it :id) sid))
                                         (gethash backend emash-ibuffer--remote-items))
                                        emash-ibuffer--remote-items)
                               (emash-ibuffer--repaint)))))))))
        (emash-ibuffer--repaint)))))

;;; Filtering / narrowing

(defun emash-ibuffer-filter-by-backend (backend)
  "Restrict ibuffer display to BACKEND (or clear with empty input)."
  (interactive
   (list (completing-read "Filter backend (empty for all): "
                          (mapcar #'car emash-ibuffer-backends) nil nil)))
  (let ((val (and (stringp backend) (not (string-empty-p (string-trim backend)))
                  (string-trim backend))))
    (setq emash-ibuffer--filters (plist-put emash-ibuffer--filters :backend val))
    (emash-ibuffer--repaint)))

(defun emash-ibuffer-filter-by-directory (regexp)
  "Restrict ibuffer display to sessions whose directory matches REGEXP."
  (interactive "sFilter directory regexp (empty to clear): ")
  (let ((val (and (stringp regexp) (not (string-empty-p regexp)) regexp)))
    (setq emash-ibuffer--filters (plist-put emash-ibuffer--filters :dir val))
    (emash-ibuffer--repaint)))

(defun emash-ibuffer-filter-by-name (regexp)
  "Restrict ibuffer display to sessions whose title/buffer matches REGEXP."
  (interactive "sFilter title/buffer regexp (empty to clear): ")
  (let ((val (and (stringp regexp) (not (string-empty-p regexp)) regexp)))
    (setq emash-ibuffer--filters (plist-put emash-ibuffer--filters :name val))
    (emash-ibuffer--repaint)))

(defun emash-ibuffer-toggle-live-only ()
  "Toggle between showing only live chat buffers and all sessions."
  (interactive)
  (let ((next (not (plist-get emash-ibuffer--filters :live-only))))
    (setq emash-ibuffer--filters (plist-put emash-ibuffer--filters :live-only next))
    (emash-ibuffer--repaint)
    (message "emash-ibuffer: %s"
             (if next "showing live buffers only" "showing all sessions"))))

(defun emash-ibuffer-filter-disable ()
  "Clear all active filters in `*Emash-Ibuffer*'."
  (interactive)
  (setq emash-ibuffer--filters nil)
  (emash-ibuffer--repaint))

;;; Entry point

;;;###autoload
(defun emash-ibuffer (&optional other-window)
  "Display the unified `emash' session ibuffer (`*Emash-Ibuffer*').
Lists all live chat buffers alongside persisted sessions from every
registered backend (`agy-emash', `dsh-emash', etc.).  With prefix arg
OTHER-WINDOW, display in another window."
  (interactive "P")
  (let ((cwd (emash-chat-default-cwd))
        (buf (get-buffer-create emash-ibuffer-buffer-name)))
    (with-current-buffer buf
      (unless (derived-mode-p 'emash-ibuffer-mode)
        (emash-ibuffer-mode))
      (setq emash-ibuffer--cwd cwd)
      (emash-ibuffer-refresh))
    (if other-window
        (switch-to-buffer-other-window buf)
      (switch-to-buffer buf))))

(provide 'emash-ibuffer)
;;; emash-ibuffer.el ends here
