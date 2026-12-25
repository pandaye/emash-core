;;; emash-agent.el --- Background Emash sessions and rounds -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'subr-x)
(require 'emash-chat)

(defcustom emash-agent-allowed-roots nil
  "Directory trees allowed for delegation.
Use t for all existing local directories.  An empty list denies all."
  :type '(choice (const :tag "All local directories" t)
                 (repeat directory))
  :group 'emash)

(defcustom emash-agent-profiles nil
  "Role names mapped to :backend, :model, :effort and :access plists.
Optional keys are :description and :provider."
  :type '(alist :key-type string :value-type plist) :group 'emash)

(defcustom emash-agent-confirm t
  "Ask locally before creating a delegated session.
Keep enabled with shared clients that cannot identify the caller."
  :type 'boolean :group 'emash)

(defcustom emash-agent-max-finished-buffers 8
  "Maximum number of finished delegated chat buffers to keep alive.
Older non-visible finished buffers are killed automatically while keeping
their completed round results queryable via `wait'.  Set to nil to disable."
  :type '(choice (integer :tag "Max finished buffers")
                 (const :tag "Keep all" nil))
  :group 'emash)

(define-error 'emash-agent-error "Emash delegation failed")
(defvar emash-agent--backends nil)
(defvar emash-agent--tasks (make-hash-table :test 'equal))
(defvar-local emash-agent-current nil)
(cl-defstruct emash-agent-task id name profile cwd title buffer session
              (round 0) (last 0) status result closed queue waiters
              finished-at
              (history (make-hash-table)))

(cl-defun emash-agent-register-backend (name &key start send cancel (access 'read-only) available)
  "Register NAME with START, SEND and CANCEL callbacks."
  (setf (alist-get name emash-agent--backends)
        (list :start start :send send :cancel cancel :access access :available available)))

(defun emash-agent--fail (reason)
  (signal 'emash-agent-error (list reason)))

(defun emash-agent--text-p (s)
  (and (stringp s) (not (string-blank-p s))))

(defun emash-agent--profile-p (p)
  (let* ((backend (alist-get (plist-get p :backend) emash-agent--backends))
         (available (plist-get backend :available)))
    (and backend
         (eq (plist-get p :access) (plist-get backend :access))
         (emash-agent--text-p (plist-get p :model))
         (emash-agent--text-p (plist-get p :effort))
         (or (null (plist-get p :provider)) (emash-agent--text-p (plist-get p :provider)))
         (or (null (plist-get p :description)) (stringp (plist-get p :description)))
         (or (null available) (funcall available)))))

(defun emash-agent-list ()
  "Return public metadata for available roles."
  (list :agents
        (vconcat
         (cl-loop for (name . p) in emash-agent-profiles
                  when (emash-agent--profile-p p)
                  collect (list :name name :description (or (plist-get p :description) "")
                                :access (symbol-name (plist-get p :access)))))))

(defun emash-agent--cwd (dir)
  (unless (and (stringp dir) (string-prefix-p "/" dir) (not (file-remote-p dir))
               (file-directory-p dir))
    (emash-agent--fail "invalid_cwd"))
  (let ((path (file-name-as-directory (file-truename dir))))
    (unless (or (eq emash-agent-allowed-roots t)
                (cl-some (lambda (root)
                           (and (file-name-absolute-p root) (not (file-remote-p root))
                                (file-directory-p root)
                                (or (file-equal-p path root) (file-in-directory-p path root))))
                         emash-agent-allowed-roots))
      (emash-agent--fail "invalid_cwd"))
    path))

(defun emash-agent--id ()
  (with-temp-buffer
    (let ((default-directory temporary-file-directory))
      (unless (and (eq 0 (call-process "openssl" nil t nil "rand" "-hex" "16"))
                   (string-match-p "\\`[0-9a-f]\\{32\\}\\'" (string-trim (buffer-string))))
        (emash-agent--fail "random_source_failed")))
    (string-trim (buffer-string))))

(defun emash-agent--get (id)
  (or (gethash id emash-agent--tasks) (emash-agent--fail "unknown_task")))

(defun emash-agent-active-p (job n)
  "Whether a callback may still advance JOB round N."
  (and (= n (emash-agent-task-round job))
       (memq (emash-agent-task-status job) '(starting running waiting-user))))

(defun emash-agent--pending-questions (job)
  "Return a vector of answerable pending question plists for JOB, or nil."
  (let ((buf (emash-agent-task-buffer job))
        (round (emash-agent-task-round job))
        (items nil))
    (when (buffer-live-p buf)
      (dolist (it emash-composer--pending-interactions)
        (when (and (eq (plist-get it :buffer) buf)
                   (eq (plist-get it :kind) 'question)
                   (stringp (plist-get it :id))
                   (functionp (plist-get it :answer-fn))
                   (or (null (plist-get it :round))
                       (equal (plist-get it :round) round)))
          (push (list :interaction_id (plist-get it :id)
                      :kind "question"
                      :questions (or (plist-get it :questions) []))
                items))))
    (when items
      (vconcat (nreverse items)))))

(defun emash-agent--snapshot (job n)
  (let ((v (gethash n (emash-agent-task-history job))))
    (unless v (emash-agent--fail "unknown_round"))
    (let ((questions (and (eq (emash-agent-task-status job) 'waiting-user)
                          (emash-agent--pending-questions job))))
      (cond
       ((and (equal (plist-get v :status) "queued")
             (eq (emash-agent-task-status job) 'waiting-user))
        (append v (list :blocked_by
                        (append (list :round (emash-agent-task-round job)
                                      :status "waiting-user")
                                (when questions (list :interactions questions))))))
       ((and (= n (emash-agent-task-round job))
             (equal (plist-get v :status) "waiting-user")
             questions)
        (append v (list :interactions questions)))
       (t v)))))

(defun emash-agent--save (job n status &optional extra)
  (puthash n (append (list :task_id (emash-agent-task-id job) :round n
                           :status (symbol-name status)) extra)
           (emash-agent-task-history job)))

(defun emash-agent--wake (job)
  (dolist (fn (emash-agent-task-waiters job)) (funcall fn)))

(defun emash-agent-wait (id seconds callback &optional round)
  "Deliver a snapshot of ID at ROUND to CALLBACK, waiting at most SECONDS.
Return a function to detach this wait without stopping the task."
  (unless (and (integerp seconds) (<= 0 seconds 30))
    (emash-agent--fail "invalid_timeout"))
  (let* ((job (emash-agent--get id))
         (n (or round (emash-agent-task-last job)))
         timer check done
         (detach (lambda ()
                   (setq done t)
                   (when timer (cancel-timer timer))
                   (setf (emash-agent-task-waiters job)
                         (delq check (emash-agent-task-waiters job))))))
    (setq check
          (lambda (&optional timeout)
            (let ((v (emash-agent--snapshot job n)))
              (when (and (not done)
                         (or timeout (plist-get v :blocked_by)
                             (member (plist-get v :status)
                                     '("completed" "waiting-user" "failed" "cancelled"))))
                (funcall detach)
                (funcall callback v)))))
    (funcall check (zerop seconds))
    (unless done
      (push check (emash-agent-task-waiters job))
      (setq timer (run-at-time seconds nil check t)))
    detach))

(defun emash-agent--discard (job)
  (dolist (entry (emash-agent-task-queue job))
    (emash-agent--save job (car entry) 'cancelled '(:reason "session_closed")))
  (setf (emash-agent-task-queue job) nil
        (emash-agent-task-closed job) t)
  (setq emash-composer--pending-interactions
        (cl-delete job emash-composer--pending-interactions
                   :key (lambda (item) (plist-get item :job))))
  (when-let* ((buf (emash-agent-task-buffer job)) ((buffer-live-p buf)))
    (emash-composer-cancel-pending-for-buffer buf)))

(defun emash-agent-update (job n event &optional payload)
  "Apply a live backend EVENT for JOB round N.  PAYLOAD must be public."
  (when (and (= n (emash-agent-task-round job))
             (or (emash-agent-active-p job n)
                 (and (eq (emash-agent-task-status job) 'cancelling)
                      (memq event '(completed cancelled error)))))
    (let ((status (pcase event
                    ('progress 'running)
                    ((or 'permission 'input-needed) 'waiting-user)
                    ('error 'failed)
                    ((or 'completed 'cancelled)
                     (if (eq (emash-agent-task-status job) 'cancelling) 'cancelled event))
                    (_ (error "Unknown delegation event")))))
      (setf (emash-agent-task-status job) status)
      (when (memq status '(completed failed cancelled))
        (setf (emash-agent-task-finished-at job) (float-time)))
      (when (memq status '(failed cancelled)) (emash-agent--discard job))
      (emash-agent--save
       job n status
       (pcase status
         ('completed (setf (emash-agent-task-result job) payload) (list :result payload))
         ('waiting-user (list :reason (symbol-name event)))
         ('failed (list :error (or payload "backend_failed")))
         ('cancelled '(:reason "cancelled"))))
      (emash-agent--wake job)
      (when (eq status 'completed)
        (emash-agent--dispatch-next job))
      (when (and (integerp emash-agent-max-finished-buffers)
                 (memq (emash-agent-task-status job) '(completed failed cancelled))
                 (null (emash-agent-task-queue job)))
        (run-at-time 0 nil #'emash-agent--prune-finished-buffers)))))

(defun emash-agent--finished-jobs ()
  "Return finished delegated jobs with live buffers, oldest first."
  (let (jobs)
    (maphash (lambda (_id job)
               (let ((buf (emash-agent-task-buffer job)))
                 (when (and (buffer-live-p buf)
                            (memq (emash-agent-task-status job)
                                  '(completed failed cancelled))
                            (null (emash-agent-task-queue job)))
                   (push job jobs))))
             emash-agent--tasks)
    (sort jobs (lambda (a b)
                 (< (or (emash-agent-task-finished-at a) 0)
                    (or (emash-agent-task-finished-at b) 0))))))

(defun emash-agent--prune-finished-buffers ()
  "Kill oldest non-visible finished delegated buffers beyond limit."
  (when (and (integerp emash-agent-max-finished-buffers)
             (>= emash-agent-max-finished-buffers 0))
    (let* ((jobs (emash-agent--finished-jobs))
           (excess (- (length jobs) emash-agent-max-finished-buffers)))
      (dolist (job jobs)
        (when (> excess 0)
          (let ((buf (emash-agent-task-buffer job)))
            (when (and (buffer-live-p buf)
                       (not (eq buf (current-buffer)))
                       (not (get-buffer-window buf t)))
              (kill-buffer buf)
              (setq excess (1- excess)))))))))

;;;###autoload
(defun emash-agent-cleanup (&optional include-visible)
  "Kill finished delegated chat buffers to reclaim memory and GC overhead.
By default, skips buffers visible in a window; with prefix arg
INCLUDE-VISIBLE, kills those too."
  (interactive "P")
  (let ((killed 0))
    (dolist (job (emash-agent--finished-jobs))
      (let ((buf (emash-agent-task-buffer job)))
        (when (and (buffer-live-p buf)
                   (or include-visible
                       (and (not (eq buf (current-buffer)))
                            (not (get-buffer-window buf t)))))
          (kill-buffer buf)
          (setq killed (1+ killed)))))
    (when (called-interactively-p 'interactive)
      (message "Emash: cleaned %d finished delegated buffer%s"
               killed (if (= killed 1) "" "s")))
    killed))

(defun emash-agent-close ()
  "Retire the current delegated session without losing completed rounds."
  (when-let* ((job emash-agent-current))
    (emash-agent-update job (emash-agent-task-round job) 'error "session_closed")
    (unless (emash-agent-task-closed job) (emash-agent--discard job))
    (emash-agent--wake job)))

(defun emash-agent-bind (job)
  "Associate JOB with the current chat buffer."
  (setq-local emash-agent-current job
              emash-chat--send-fn (lambda (&optional _)
                                    (user-error "Continue this delegated session with send"))
              emash-chat--cancel-fn (lambda () (emash-agent-cancel (emash-agent-task-id job)))
              emash-chat--select-model-fn nil emash-chat--select-effort-fn nil
              emash-chat--select-mode-fn nil emash-chat--reload-fn nil)
  (setf (emash-agent-task-buffer job) (current-buffer))
  (add-hook 'kill-buffer-hook #'emash-agent-close nil t))

(defun emash-agent--backend (job key)
  (plist-get (alist-get (plist-get (emash-agent-task-profile job) :backend)
                        emash-agent--backends) key))

(defun emash-agent--launch (job n text)
  (when (emash-agent-active-p job n)
    (condition-case err
        (progn
          (unless (and (emash-agent--profile-p (emash-agent-task-profile job))
                       (equal (emash-agent-task-cwd job)
                              (emash-agent--cwd (emash-agent-task-cwd job)))
                       (equal (emash-agent-task-profile job)
                              (cdr (assoc (emash-agent-task-name job) emash-agent-profiles))))
            (emash-agent--fail "configuration_changed"))
          (run-at-time 90 nil
                       (lambda ()
                         (when (and (= n (emash-agent-task-round job))
                                    (eq (emash-agent-task-status job) 'starting))
                           (emash-agent-update job n 'error "startup_timeout"))))
          (funcall (emash-agent--backend job (if (= n 1) :start :send)) job n text))
      (error (message "Emash launch: %s" (error-message-string err))
             (emash-agent-update job n 'error "launch_failed")))))

(defun emash-agent--dispatch-next (job)
  (when (and (not (emash-agent-task-closed job))
             (memq (emash-agent-task-status job) '(nil completed))
             (emash-agent-task-queue job))
    (pcase-let ((`(,n . ,text) (pop (emash-agent-task-queue job))))
      (setf (emash-agent-task-round job) n
            (emash-agent-task-result job) nil
            (emash-agent-task-status job) 'starting)
      (emash-agent--save job n 'starting)
      (if (and (= n 1) emash-agent-confirm)
          (let ((title (format "%s · %s · %s" (emash-agent-task-name job)
                               (emash-agent-task-cwd job) (emash-agent-task-title job)))
                (emash-permission-prompt-policy 'always-queue))
            (emash-agent-update job n 'permission)
            (emash-composer-enqueue-or-prompt
             (list :title title :job job :kind 'delegate
                   :prompt-fn
                   (lambda (_)
                     (if (condition-case nil (yes-or-no-p (format "%s\n%s\nDelegate? " title text))
                           (quit nil))
                         (when (emash-agent-active-p job n)
                           (setf (emash-agent-task-status job) 'starting)
                           (emash-agent--save job n 'starting)
                           (run-at-time 0 nil #'emash-agent--launch job n text))
                       (emash-agent-update job n 'cancelled))))))
        (run-at-time 0 nil #'emash-agent--launch job n text)))))

(defun emash-agent-send (id message)
  "Queue MESSAGE on the existing session ID."
  (let ((job (emash-agent--get id)))
    (unless (emash-agent--text-p message) (emash-agent--fail "invalid_message"))
    (when (emash-agent-task-closed job) (emash-agent--fail "session_closed"))
    (let ((n (cl-incf (emash-agent-task-last job))))
      (setf (emash-agent-task-queue job)
            (nconc (emash-agent-task-queue job) (list (cons n message))))
      (emash-agent--save job n 'queued)
      (emash-agent--dispatch-next job)
      (emash-agent--snapshot job n))))

(defun emash-agent-delegate (agent cwd task &optional title)
  "Create a fresh session for AGENT in CWD with TASK and optional TITLE."
  (let ((profile (cdr (assoc agent emash-agent-profiles))))
    (unless profile (emash-agent--fail "unknown_agent"))
    (unless (emash-agent--profile-p profile) (emash-agent--fail "invalid_profile"))
    (unless (emash-agent--text-p task) (emash-agent--fail "invalid_task"))
    (let* ((dir (emash-agent--cwd cwd))
           (id (emash-agent--id))
           (job (make-emash-agent-task :id id :name agent :profile (copy-tree profile)
                                       :cwd dir :title (or title agent))))
      (when (cl-some (lambda (buf)
                       (with-current-buffer buf
                         (and buffer-file-name (buffer-modified-p)
                              (not (file-remote-p buffer-file-name))
                              (file-in-directory-p buffer-file-name dir))))
                     (buffer-list))
        (message "Emash: unsaved edits in %s, delegation uses disk files" dir))
      (puthash id job emash-agent--tasks)
      (emash-agent-send id task))))

(defun emash-agent--validate-answers (item answers)
  "Validate ANSWERS sequence against pending question ITEM."
  (unless (sequencep answers)
    (emash-agent--fail "invalid_arguments"))
  (let* ((qs (plist-get item :questions))
         (known (when (sequencep qs)
                  (cl-loop for q across qs
                           when (stringp (plist-get q :id))
                           collect (plist-get q :id)))))
    (seq-doseq (ans answers)
      (unless (hash-table-p ans)
        (emash-agent--fail "invalid_arguments"))
      (let ((qid (gethash "id" ans))
            (sel (gethash "selected" ans))
            (custom (gethash "custom" ans)))
        (unless (and (emash-agent--text-p qid)
                     (or (null known) (member qid known))
                     (or (null sel)
                         (and (sequencep sel)
                              (seq-every-p #'stringp sel)))
                     (or (null custom) (stringp custom)))
          (emash-agent--fail "invalid_arguments"))))))

(defun emash-agent-answer (id interaction-id &optional answers reject)
  "Answer or REJECT pending question INTERACTION-ID on delegated task ID."
  (let* ((job (emash-agent--get id))
         (n (emash-agent-task-round job))
         (buf (emash-agent-task-buffer job)))
    (when (emash-agent-task-closed job)
      (emash-agent--fail "session_closed"))
    (unless (emash-agent-active-p job n)
      (emash-agent--fail "not_waiting"))
    (unless (emash-agent--text-p interaction-id)
      (emash-agent--fail "invalid_arguments"))
    (let ((item (cl-find-if
                 (lambda (it)
                   (and (eq (plist-get it :buffer) buf)
                        (equal (plist-get it :id) interaction-id)
                        (or (null (plist-get it :round))
                            (equal (plist-get it :round) n))))
                 emash-composer--pending-interactions)))
      (unless item
        (emash-agent--fail "interaction_not_found"))
      (unless (and (eq (plist-get item :kind) 'question)
                   (functionp (plist-get item :answer-fn)))
        (emash-agent--fail "interaction_not_answerable"))
      (unless reject
        (emash-agent--validate-answers item answers))
      (setq emash-composer--pending-interactions
            (delq item emash-composer--pending-interactions))
      (when (buffer-live-p buf)
        (with-current-buffer buf (force-mode-line-update)))
      (funcall (plist-get item :answer-fn) item answers reject)
      (when (and (eq (emash-agent-task-status job) 'waiting-user)
                 (buffer-live-p buf)
                 (zerop (emash-composer-pending-count buf)))
        (emash-agent-update job n 'progress))
      (emash-agent--snapshot job n))))

(defun emash-agent-cancel (id)
  "Stop the active round and discard unsent messages for ID."
  (let* ((job (emash-agent--get id)) (n (emash-agent-task-round job)))
    (when (emash-agent-active-p job n)
      (setf (emash-agent-task-status job) 'cancelling)
      (emash-agent--save job n 'cancelling)
      (run-at-time 30 nil
                   (lambda ()
                     (when (eq (emash-agent-task-status job) 'cancelling)
                       (emash-agent-update job n 'error "cancel_unconfirmed"))))
      (emash-agent--discard job)
      (emash-agent--wake job)
      (condition-case nil
          (if (emash-agent-task-session job)
              (funcall (emash-agent--backend job :cancel) job n)
            (emash-agent-update job n 'cancelled))
        (error (emash-agent-update job n 'error "cancel_failed"))))
    (emash-agent--snapshot job n)))

(provide 'emash-agent)
;;; emash-agent.el ends here
