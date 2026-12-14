;;; emash-mcp.el --- Local MCP transport for Emash -*- lexical-binding: t; -*-

(require 'json)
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

(defun emash-mcp--tools ()
  [(:name "list_agents" :description "List Emash roles"
     :inputSchema (:type "object" :properties nil :additionalProperties :false))])

(defun emash-mcp--call (client id params)
  (if (equal (gethash "name" params) "list_agents")
      (emash-mcp--reply client id '(:content [(:type "text" :text "{\"agents\":[]}")]))
    (emash-mcp--reply client id "Unknown tool" -32602)))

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
          client id '(:protocolVersion "2025-06-18" :capabilities (:tools nil)
                      :serverInfo (:name "emash" :version "1.0"))))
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
  (setq emash-mcp--server
        (make-network-process :name "emash-mcp" :server t :family 'local
                              :service socket-path :noquery t :coding 'binary
                              :filter #'emash-mcp--filter :log #'emash-mcp--accept))
  (process-put emash-mcp--server 'socket
               (cons socket-path (file-attribute-inode-number (file-attributes socket-path))))
  (message "Emash MCP listening on %s" socket-path))

(defun emash-mcp-stop ()
  "Stop the listener and release RPC waits.  Keep running tasks."
  (interactive)
  (when emash-mcp--server
    (let* ((socket (process-get emash-mcp--server 'socket))
           (path (car socket)))
      (delete-process emash-mcp--server)
      (setq emash-mcp--server nil)
      (when (equal (cdr socket) (file-attribute-inode-number (file-attributes path)))
        (delete-file path)))
    (dolist (client emash-mcp--clients) (delete-process client))
    (setq emash-mcp--clients nil)))

(provide 'emash-mcp)
;;; emash-mcp.el ends here
