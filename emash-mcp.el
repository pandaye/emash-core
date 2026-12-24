;;; emash-mcp.el --- Local MCP transport for Emash -*- lexical-binding: t; -*-

(require 'json)
(require 'emash-agent)
(require 'cl-lib)
(require 'subr-x)

(defvar emash-mcp--server nil)
(defvar emash-mcp--clients nil)
(defconst emash-mcp--max-frame (* 1024 1024))

(defun emash-mcp--reply (client id value &optional code)
  (when (process-live-p client)
    (process-send-string
     client (encode-coding-string
             (concat (json-serialize
                      (list :jsonrpc "2.0" :id id
                            (if code :error :result)
                            (if code (list :code code :message value) value)))
                     "\n") 'utf-8-unix))))

(defconst emash-mcp--definitions
  '(("list_agents" "Discover Codex, DSH (DeepSeek) and other configured Emash agents. No task is started." [])
    ("delegate" "Delegate to an Emash agent from list_agents for review or coding in an absolute local cwd. Return task_id and round."
     ["agent" "cwd" "task"] "title")
    ("send" "Queue a follow-up on the same task. Wait for the returned round."
     ["task_id" "message"])
    ("wait" "Read one round. Timeout 0-30 seconds, default 30. On waiting-user with interactions, answer questions or ask the user; permissions require the user."
     ["task_id"] "round" "timeout_seconds")
    ("answer" "Answer or reject a pending question interaction returned by wait. Cannot approve permissions."
     ["task_id" "interaction_id"] "answers" "reject")
    ("cancel" "Interrupt the active round and discard queued messages. Does not undo edits."
     ["task_id"])))

(defun emash-mcp--fields (definition)
  (append (nth 2 definition) (nthcdr 3 definition)))

(defun emash-mcp--tools ()
  (vconcat
   (cl-loop for def in emash-mcp--definitions
            for props = (make-hash-table :test 'equal)
            do (dolist (key (emash-mcp--fields def))
                 (puthash key (pcase key
                                ("round" '(:type "integer" :minimum 1))
                                ("timeout_seconds" '(:type "integer" :minimum 0 :maximum 30))
                                ("reject" '(:type "boolean"))
                                ("answers"
                                 (let ((item-props (make-hash-table :test 'equal)))
                                   (puthash "id" '(:type "string" :minLength 1) item-props)
                                   (puthash "selected" '(:type "array" :items (:type "string")) item-props)
                                   (puthash "custom" '(:type "string") item-props)
                                   (list :type "array"
                                         :items (list :type "object"
                                                      :properties item-props
                                                      :required ["id"]
                                                      :additionalProperties :false))))
                                (_ '(:type "string" :minLength 1))) props))
            collect (list :name (car def) :description (cadr def)
                          :inputSchema (list :type "object" :properties props
                                             :required (nth 2 def) :additionalProperties :false)))))

(defun emash-mcp--valid-answers-p (value)
  "Return non-nil when VALUE is a valid MCP `answers' array."
  (and (vectorp value)
       (seq-every-p
        (lambda (item)
          (and (hash-table-p item)
               (emash-agent--text-p (gethash "id" item))
               (let ((ok t))
                 (maphash (lambda (k v)
                            (unless (pcase k
                                      ("id" (emash-agent--text-p v))
                                      ("selected" (and (vectorp v) (seq-every-p #'stringp v)))
                                      ("custom" (stringp v))
                                      (_ nil))
                              (setq ok nil)))
                          item)
                 ok)))
        value)))

(defun emash-mcp--validate (def args)
  (unless (and def (hash-table-p args)
               (seq-every-p (lambda (key) (gethash key args)) (nth 2 def)))
    (emash-agent--fail "invalid_arguments"))
  (maphash (lambda (key value)
             (unless (and (member key (emash-mcp--fields def))
                          (pcase key
                            ("round" (and (integerp value) (> value 0)))
                            ("timeout_seconds" (and (integerp value) (<= 0 value 30)))
                            ("reject" (memq value '(t :false)))
                            ("answers" (emash-mcp--valid-answers-p value))
                            (_ (emash-agent--text-p value))))
               (emash-agent--fail "invalid_arguments")))
           args)
  (when (equal (car def) "answer")
    (let ((has-answers (not (eq (gethash "answers" args 'missing) 'missing)))
          (reject (eq (gethash "reject" args) t)))
      (unless (or (and reject (not has-answers))
                  (and (not reject) has-answers))
        (emash-agent--fail "invalid_arguments")))))

(defun emash-mcp--result (client id value &optional failed)
  ;; Some Emacs versions serialize to UTF-8 bytes.  Nested JSON needs text.
  (let* ((json (json-serialize value))
         (text (if (multibyte-string-p json) json (decode-coding-string json 'utf-8-unix))))
    (emash-mcp--reply client id
                      (list :content (vector (list :type "text" :text text))
                            :isError (if failed t :false)))))

(defun emash-mcp--wait (client id task args)
  (let* (done
         (remove-wait (lambda ()
                        (setq done t)
                        (process-put client 'waits
                                     (assoc-delete-all id (process-get client 'waits)))))
         (detach (emash-agent-wait
                  task (gethash "timeout_seconds" args 30)
                  (lambda (v)
                    (funcall remove-wait)
                    (emash-mcp--result client id v))
                  (gethash "round" args))))
    (unless done
      (process-put client 'waits
                   (cons (cons id (lambda () (funcall detach) (funcall remove-wait)))
                         (process-get client 'waits))))))

(defun emash-mcp--call (client id params)
  (let ((name (gethash "name" params))
        (args (gethash "arguments" params (make-hash-table :test 'equal))))
    (condition-case err
        (progn
          (emash-mcp--validate (assoc name emash-mcp--definitions) args)
          (let ((task (gethash "task_id" args)))
            (if (equal name "wait")
                (emash-mcp--wait client id task args)
              (emash-mcp--result
               client id
               (pcase name
                 ("list_agents" (emash-agent-list))
                 ("delegate" (emash-agent-delegate
                              (gethash "agent" args) (gethash "cwd" args)
                              (gethash "task" args) (gethash "title" args)))
                 ("send" (emash-agent-send task (gethash "message" args)))
                 ("answer" (emash-agent-answer
                            task (gethash "interaction_id" args)
                            (gethash "answers" args)
                            (eq (gethash "reject" args) t)))
                 ("cancel" (emash-agent-cancel task)))))))
      (emash-agent-error (emash-mcp--result client id (list :error (cadr err)) t))
      (error (emash-mcp--result client id '(:error "internal_error") t)))))

(defun emash-mcp--request (client req)
  (let* ((id (and (hash-table-p req) (gethash "id" req)))
         (method (and (hash-table-p req) (gethash "method" req)))
         (params (and method (gethash "params" req))))
    (cond
     ((not (and (stringp method) (equal (gethash "jsonrpc" req) "2.0")
                (or (null id) (integerp id) (stringp id))))
      (emash-mcp--reply client :null "Invalid request" -32600))
     ((null id)
      (when (and (equal method "notifications/cancelled") (hash-table-p params))
        (when-let* ((cancel (cdr (assoc (gethash "requestId" params)
                                        (process-get client 'waits)))))
          (funcall cancel))))
     ((assoc id (process-get client 'waits))
      (emash-mcp--reply client id "Duplicate request ID" -32600))
     (t
      (pcase method
        ("initialize"
         (emash-mcp--reply
          client id (list :protocolVersion "2025-06-18" :capabilities '(:tools nil)
                          :serverInfo '(:name "emash" :version "1.0")
                          :instructions
                          (concat "For Codex reviews or DSH (DeepSeek) coding via Emash, "
                                  "call list_agents (mcp__emash__list_agents in DSH) first. "
                                  "This discovery call starts no task. Use the returned role "
                                  "with delegate only on explicit user request. "
                                  "When wait returns waiting-user with question interactions, "
                                  "decide whether you can answer directly via answer or must ask the user; "
                                  "permission prompts always require the user in Emacs. "
                                  "No local CLI or shell lookup is needed."))))
        ("ping" (emash-mcp--reply client id nil))
        ("tools/list" (emash-mcp--reply client id (list :tools (emash-mcp--tools))))
        ("tools/call" (if (hash-table-p params) (emash-mcp--call client id params)
                        (emash-mcp--reply client id "Invalid parameters" -32602)))
        (_ (emash-mcp--reply client id "Method not found" -32601)))))))

(defun emash-mcp--filter (client bytes)
  (let ((data (concat (process-get client 'partial) bytes)) (pos 0) end)
    (while (and (process-live-p client) (setq end (string-search "\n" data pos)))
      (if (> (- end pos) emash-mcp--max-frame)
          (delete-process client)
        (condition-case nil
            (emash-mcp--request client (json-parse-string
                                        (decode-coding-string (substring data pos end) 'utf-8-unix)))
          (json-parse-error (emash-mcp--reply client :null "Parse error" -32700))
          (error (emash-mcp--reply client :null "Internal error" -32603))))
      (setq pos (1+ end)))
    (if (> (- (length data) pos) emash-mcp--max-frame)
        (delete-process client)
      (process-put client 'partial (substring data pos)))))

(defun emash-mcp--closed (client _event)
  (unless (process-live-p client)
    (setq emash-mcp--clients (delq client emash-mcp--clients))
    (dolist (entry (process-get client 'waits)) (funcall (cdr entry)))))

(defun emash-mcp--accept (_server client _message)
  (push client emash-mcp--clients)
  (set-process-sentinel client #'emash-mcp--closed))

;;;###autoload
(defun emash-mcp-start (socket-path)
  "Listen on a new SOCKET-PATH inside a private local directory."
  (interactive "FSocket path: ")
  (when (or (file-remote-p socket-path) (not (file-name-absolute-p socket-path))
            (file-exists-p socket-path) (file-symlink-p socket-path)
            (process-live-p emash-mcp--server))
    (user-error "Choose an unused absolute local socket path and stop existing listener"))
  (let* ((dir (file-name-directory socket-path))
         (attrs (file-attributes dir)))
    (unless (and (eq t (file-attribute-type attrs))
                 (equal (file-attribute-user-id attrs) (user-uid))
                 (= #o700 (logand (file-modes dir) #o777)))
      (user-error "Socket directory must be owned by you with mode 0700")))
  (dolist (backend (delete-dups (mapcar (lambda (p) (plist-get (cdr p) :backend))
                                        emash-agent-profiles)))
    (when-let* ((feature (alist-get backend '((codex . codex-emash) (dsh . dsh-emash)))))
      (condition-case err (require feature nil t)
        (error (message "Emash: %s" (error-message-string err))))))
  (setq emash-mcp--server
        (make-network-process :name "emash-mcp" :server t :family 'local
                              :service socket-path :noquery t :coding 'binary
                              :filter #'emash-mcp--filter :log #'emash-mcp--accept))
  (process-put emash-mcp--server 'socket
               (cons socket-path (file-attribute-inode-number (file-attributes socket-path))))
  (add-hook 'kill-emacs-hook #'emash-mcp-stop)
  (message "Emash MCP listening on %s" socket-path))

(defun emash-mcp-stop ()
  "Stop the listener and release RPC waits.  Keep running tasks."
  (interactive)
  (remove-hook 'kill-emacs-hook #'emash-mcp-stop)
  (when emash-mcp--server
    (let* ((socket (process-get emash-mcp--server 'socket))
           (path (car socket)))
      (delete-process emash-mcp--server)
      (setq emash-mcp--server nil)
      (when (equal (cdr socket) (file-attribute-inode-number (file-attributes path)))
        (delete-file path)))
    (dolist (client (copy-sequence emash-mcp--clients)) (delete-process client))
    (setq emash-mcp--clients nil)))

(provide 'emash-mcp)
;;; emash-mcp.el ends here
