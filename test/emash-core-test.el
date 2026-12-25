;;; emash-core-test.el --- Offline ERT unit tests for emash-core -*- lexical-binding: t; -*-

;;; Commentary:
;; Offline tests for the backend-agnostic `emash-core' library.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'subr-x)

(let ((root (file-name-directory
             (directory-file-name
              (file-name-directory (or load-file-name buffer-file-name))))))
  (add-to-list 'load-path root))

(require 'emash-core)

(ert-deftest emash-core-test-paused-stream-resumes-markdown ()
  (with-temp-buffer
    (emash-mode)
    (emash-composer-replace "draft")
    (emash-transcript-assistant-chunk "Earlier.")
    (emash-transcript-flush-stream t)
    (emash-transcript-assistant-chunk "## **Progress**\n\nWaiting for **task")
    (sleep-for 0.65)
    (should (string-match-p "Earlier[.]\nProgress\n\nWaiting for \\*\\*task" (buffer-string)))
    (should emash-transcript--stream-start)
    (should-not (string-match-p "Copy" (buffer-string)))
    (emash-transcript-assistant-chunk "** and ")
    (emash-transcript-assistant-chunk "`results`.")
    (emash-transcript-finish-turn)
    (should (string-match-p "Progress\n\nWaiting for task and results[.]\nCopy" (buffer-string)))
    (should (equal (emash-composer-text) "draft"))
    (goto-char (point-min))
    (search-forward "Copy")
    (let ((kill-ring nil) (interprogram-cut-function nil))
      (funcall (lookup-key (get-text-property (1- (point)) 'keymap) (kbd "RET")))
      (should (equal (car kill-ring)
                     "Earlier.## **Progress**\n\nWaiting for **task** and `results`.")))))

(ert-deftest emash-core-test-preview-table-and-reset ()
  (with-temp-buffer
    (emash-mode)
    (dolist (chunk '("| A | B |\n| --- | --- |\n" "| one | two |"))
      (emash-transcript-assistant-chunk chunk)
      (emash-transcript-flush-stream)
      (emash-transcript--cancel-preview)
      (emash-transcript--preview-stream (current-buffer))
      (should (string-match-p "┼" (buffer-string))))
    (should (= 1 (how-many "┼" (point-min) (point-max))))
    (should (string-match-p "one.*two" (buffer-string)))
    (emash-transcript-assistant-chunk "\n| three | four |")
    (emash-transcript-flush-stream)
    (should (timerp emash-transcript--preview-timer))
    (emash-transcript--cancel-preview)
    (emash-transcript--preview-stream (current-buffer))
    (should (= 2 (how-many "┼" (point-min) (point-max))))
    (emash-transcript-assistant-chunk "\n")
    (emash-transcript-flush-stream)
    (should (timerp emash-transcript--preview-timer))
    (emash-transcript-reset-state)
    (should-not emash-transcript--preview-timer)
    (should-not emash-transcript--previewed)))

(ert-deftest emash-core-test-copy-settles-only-current-turn ()
  (with-temp-buffer
    (emash-mode)
    (emash-transcript-assistant-chunk "old")
    (emash-transcript-error "failed")
    (should (string-empty-p emash-transcript--stream-raw))
    (emash-transcript-user-message "retry")
    (emash-transcript-assistant-chunk "abc")
    (emash-transcript-assistant-chunk "**def**")
    (emash-transcript-finish-turn)
    (goto-char (point-min))
    (search-forward "Copy")
    (let ((kill-ring nil) (interprogram-cut-function nil))
      (funcall (lookup-key (get-text-property (1- (point)) 'keymap) (kbd "RET")))
      (should (equal (car kill-ring) "abc**def**")))))

(ert-deftest emash-core-test-undo-draft-across-stream ()
  (with-temp-buffer
    (emash-mode)
    (insert "draft")
    (undo-boundary)
    (emash-transcript-assistant-chunk (make-string 60 ?x))
    (let ((history (buffer-substring (point-min) (emash-composer-start-pos))))
      (undo-only 1)
      (should (equal (emash-composer-text) ""))
      (should (equal history (buffer-string)))
      (emash-transcript-finish-turn)
      (undo-redo 1)
      (should (equal (emash-composer-text) "draft")))))

(ert-deftest emash-core-test-cancel-before-prompt ()
  (let ((emash-composer--pending-interactions nil)
        (emash-permission-prompt-policy 'always-prompt)
        timers cancelled)
    (cl-letf (((symbol-function 'run-at-time)
               (lambda (_time _repeat fn &rest args)
                 (push (lambda () (apply fn args)) timers))))
      (with-temp-buffer
        (emash-mode)
        (dolist (id '(1 2))
          (emash-composer-enqueue-or-prompt
           (list :buffer (current-buffer) :id id
                 :prompt-fn (lambda (_) (ert-fail "Stale prompt"))
                 :cancel-fn (lambda (it) (push (plist-get it :id) cancelled)))))
        (emash-composer-cancel-by-id 1)
        (funcall (cadr timers))
        (should (= 1 (emash-composer-pending-count (current-buffer)))))
      (mapc #'funcall timers)
      (should (equal cancelled '(2)))
      (should-not emash-composer--pending-interactions))))

(ert-deftest emash-core-test-fragment-boundary-and-index ()
  (with-temp-buffer
    (emash-mode)
    (emash-ui-upsert-fragment "a" :header "a" :body "a" :folded nil)
    (let ((calls 0) (original (symbol-function 'next-single-property-change)))
      (cl-letf (((symbol-function 'next-single-property-change)
                 (lambda (&rest args) (cl-incf calls) (apply original args))))
        (should-not (emash-ui-find-fragment "missing"))
        (should (zerop calls))))
    (emash-ui-upsert-fragment "b" :header "b")
    (goto-char (car (emash-ui-find-fragment "b")))
    (push-mark (point) t t)
    (emash-ui-upsert-fragment "a" :header "a" :body "longer body")
    (should (equal (get-text-property (point) 'emash-block-id) "b"))
    (should (= (point) (mark)))))

(ert-deftest emash-core-test-workspace-fallback-stops-at-limit ()
  (with-temp-buffer
    (let ((emash-composer-max-files 1))
      (cl-letf (((symbol-function 'project-current) (lambda (&rest _) 'broken))
                ((symbol-function 'project-files) (lambda (&rest _) (error "VC failed")))
                ((symbol-function 'directory-files)
                 (lambda (&rest _) (list (expand-file-name "one.el")
                                         (expand-file-name "subdir"))))
                ((symbol-function 'file-directory-p)
                 (lambda (path) (should-not (string-suffix-p "subdir" path)) nil)))
        (should (equal (emash-composer--workspace-files) '("one.el")))))))

(ert-deftest emash-core-test-assistant-visual-indent ()
  (with-temp-buffer
    (emash-mode)
    (emash-transcript-assistant-chunk "Hello\n\n- item\n")
    (goto-char (point-min))
    (should (equal (get-text-property (point) 'line-prefix) "  "))
    (emash-transcript-finish-turn)
    (goto-char (point-min))
    (should (equal (get-text-property (point) 'line-prefix) "  "))
    (should (equal (get-text-property (point) 'wrap-prefix) "  "))
    (should (looking-at "Hello"))
    (forward-line 1)
    (should (equal (get-text-property (point) 'line-prefix) "  "))
    (forward-line 1)
    (should (equal (get-text-property (point) 'line-prefix) "  "))
    (should (equal (get-text-property (point) 'wrap-prefix) "    "))
    (search-forward "Copy")
    (should (equal (get-text-property (match-beginning 0) 'line-prefix) "  "))))

(defun emash-core-test--visual-width (str)
  "Return terminal visual width of STR treating box-drawing glyphs as 1 column."
  (let ((w 0))
    (dotimes (i (length str))
      (let ((ch (aref str i)))
        (setq w (+ w (if (memq ch '(?│ ?├ ?─ ?┼ ?┤))
                         1
                       (char-width ch))))))
    w))

(ert-deftest emash-core-test-theme-colors ()
  "All chat colors come from the active theme."
  (dolist (face (face-list))
    (when (string-prefix-p "emash-" (symbol-name face))
      (should (eq (face-attribute face :foreground) 'unspecified))
      (should (eq (face-attribute face :background) 'unspecified)))))

(ert-deftest emash-core-test-user-history-band ()
  (with-temp-buffer
    (emash-mode)
    (emash-transcript-user-message "first\nsecond")
    (emash-transcript-assistant-chunk "reply")
    (emash-transcript-finish-turn)
    (goto-char (point-min))
    (let ((body (get-text-property (point) 'face)))
      (should (eq body 'emash-user-body-face))
      (should (eq (face-attribute body :extend) t))
      (should (eq (face-attribute body :inherit) 'org-block))
      (should (equal (get-text-property (point) 'line-prefix) "┃ "))
      (should (equal (get-text-property (point) 'wrap-prefix) "┃ "))
      (forward-line 1)
      (should (equal (get-text-property (point) 'line-prefix) "┃ "))
      (should (looking-at "second"))
      (should (eq (get-text-property (point) 'face) body))
      (search-forward "reply")
      (should-not (eq (get-text-property (1- (point)) 'face) body)))))

(ert-deftest emash-core-test-markdown-rendering ()
  "Verify headings, fenced code blocks and links."
  (with-temp-buffer
    (insert "# Title\n## Sub\n\nSee [pkg](file:///tmp/demo.el) and `foo`.\n\n```elisp\n(message \"hi\")\n```\n")
    (emash-markdown-render-region (point-min) (point-max))
    (let ((txt (buffer-string)))
      (should (string-match-p "Title" txt))
      (should-not (string-match-p "^# " txt))
      (should (string-match-p "─── elisp ───" txt))
      (should (string-match-p "pkg" txt))
      (goto-char (point-min))
      (search-forward "Title")
      (let ((f1 (get-text-property (1- (point)) 'face)))
        (should (or (eq f1 'emash-markdown-heading-1-face)
                    (memq 'emash-markdown-heading-1-face f1))))
      (should (eq (face-attribute 'emash-markdown-heading-1-face :inherit)
                  'org-level-1))
      (should-not (eq (face-attribute 'emash-markdown-heading-1-face :underline) t))
      (search-forward "pkg")
      (should (equal (get-text-property (1- (point)) 'help-echo)
                     "file:///tmp/demo.el")))))

(ert-deftest emash-core-test-markdown-multilevel-lists ()
  "Verify multi-level lists and blockquotes get proper faces and wrap prefixes."
  (with-temp-buffer
    (insert (concat "1. First **bold**\n"
                    "   - Sub unordered `code`\n"
                    "     1. Third level ordered\n"
                    "       * Fourth level bullet\n"
                    "> Quote with **bold**\n"))
    (emash-markdown-render-region (point-min) (point-max))
    (goto-char (point-min))
    (should (eq (get-text-property (point) 'face) 'emash-markdown-list-1-face))
    (should (equal (get-text-property (point) 'wrap-prefix) "   "))
    (forward-line 1)
    (search-forward "-")
    (let ((pos (match-beginning 0)))
      (should (eq (get-text-property pos 'face) 'emash-markdown-list-2-face))
      (should (equal (get-text-property pos 'display) "◦"))
      (should (equal (get-text-property pos 'wrap-prefix) "     ")))
    (forward-line 1)
    (search-forward "1.")
    (let ((pos (match-beginning 0)))
      (should (eq (get-text-property pos 'face) 'emash-markdown-list-3-face))
      (should (equal (get-text-property pos 'wrap-prefix) "        ")))
    (forward-line 1)
    (search-forward "*")
    (let ((pos (match-beginning 0)))
      (should (eq (get-text-property pos 'face) 'emash-markdown-list-4-face))
      (should (equal (get-text-property pos 'display) "▫")))
    (forward-line 1)
    (should (eq (get-text-property (point) 'face) 'emash-markdown-quote-bar-face))
    (should (equal (substring-no-properties (get-text-property (point) 'wrap-prefix))
                   "│ "))))

(ert-deftest emash-core-test-markdown-tables ()
  "Verify GFM tables render Unicode borders, CJK alignment, and wrapping."
  (with-temp-buffer
    (insert (concat "| 模块 | 状态 | 数量 |\n"
                    "| :--- | :---: | ---: |\n"
                    "| `core` | **完成** | 12 |\n"
                    "| [链接](file:///tmp/a.el) | 行一<br>行二 | 3\\|4 |\n"))
    (emash-markdown-render-region (point-min) (point-max))
    (let* ((txt (string-trim-right (buffer-string) "\n"))
           (lines (split-string txt "\n"))
           (widths (mapcar #'emash-core-test--visual-width lines)))
      (should (= (length lines) 6))
      (should (equal (nth 1 lines) (nth 3 lines)))
      (should (string-match-p "行一" (nth 4 lines)))
      (should (string-match-p "行二" (nth 5 lines)))
      (should (cl-every (lambda (w) (= w (car widths))) widths))
      (should (string-prefix-p "│" (nth 0 lines)))
      (should (string-prefix-p "├" (nth 1 lines)))
      (should (string-match-p "3|4" txt))
      (should-not (string-match-p "<br>" txt))
      (should (string-match-p "│   12 │" (nth 2 lines)))))

  (cl-letf (((symbol-function 'emash-markdown--table-target-width)
             (lambda (&optional _w) 40)))
    (with-temp-buffer
      (insert (concat "| ColA | Description |\n"
                      "| --- | --- |\n"
                      "| ok | Very long description with [file](file:///tmp/x.el) and words |\n\n"
                      "```markdown\n| raw | table |\n| --- | --- |\n```\n"))
      (emash-markdown-render-region (point-min) (point-max))
      (let* ((txt (buffer-string))
             (tlines (cl-remove-if-not
                      (lambda (l) (or (string-prefix-p "│" l) (string-prefix-p "├" l)))
                      (split-string txt "\n"))))
        (should (> (length tlines) 3))
        (should (<= (emash-core-test--visual-width (car tlines)) 40))
        (should (string-match-p "| raw | table |" txt))))))

(ert-deftest emash-core-test-transcript-streaming-diff-and-fragments ()
  "Verify O(1) fragments, LCS diff formatting, streaming prose, and footer."
  (with-temp-buffer
    (emash-mode)
    (setq emash-transcript-mode-line-fn (lambda () (list "core-model" "high"))
          emash-transcript--busy t
          emash-transcript--ctx-used 200
          emash-transcript--ctx-size 1000)
    (let ((ml (emash-transcript-mode-line)))
      (should (string-match-p "core-model" ml))
      (should (string-match-p "high" ml))
      (should (string-match-p "20%%" ml)))

    (emash-transcript-user-message "Hello")
    (emash-transcript-thought-chunk "Thinking...")
    (let ((diff (emash-transcript-format-diff-hunks
                 '(("/tmp/a.txt" "line 1\nold\nline 3\n" "line 1\nnew\nline 3\n")))))
      (emash-transcript-upsert-tool-card
       "c1" :title "Edit a.txt" :status "completed" :body diff :location "/tmp/a.txt"))
    (let ((tb (emash-ui-find-fragment "tool-c1")))
      (should tb)
      ;; The newest card is auto-expanded, so the first toggle folds it.
      (should (string-match-p "- old" (buffer-string)))
      (goto-char (car tb))
      (emash-ui-toggle-fold-at-point)
      (should-not (string-match-p "- old" (buffer-string)))
      (goto-char (car tb))
      (emash-ui-toggle-fold-at-point))
    (let ((txt (buffer-string)))
      (should (string-match-p "- old" txt))
      (should (string-match-p "\\+ new" txt))
      (should (string-match-p "└ \\+1 -1" txt)))
    ;; Reply prose folds the last process block before streaming in.
    (emash-transcript-assistant-chunk "Done **bold**.")
    (should-not (string-match-p "- old" (buffer-string)))
    (emash-transcript-finish-turn 100 20 "completed")
    (let ((txt (buffer-string)))
      (should (string-match-p "Hello" txt))
      (should (string-match-p "✶ Think" txt))
      (should (string-match-p "Edit a.txt" txt))
      (should-not (string-match-p "- old" txt))
      (should (string-match-p "Done bold\\." txt))
      (should (string-match-p "100 tok (20 out)" txt))
      (should (string-match-p "Copy" txt)))))

(ert-deftest emash-core-test-read-file-tool-body-omits-output ()
  "Verify file-read cards keep their input but omit bulky file contents."
  (let ((raw-in (make-hash-table :test 'equal)))
    (puthash "file_path" "/tmp/example.el" raw-in)
    (let ((body (emash-transcript-format-tool-body
                 :kind "read" :raw-in raw-in :out-text "file contents")))
      (should (string-match-p "IN" body))
      (should (string-match-p "/tmp/example.el" body))
      (should-not (string-match-p "OUT" body))
      (should-not (string-match-p "file contents" body)))))

(ert-deftest emash-core-test-non-file-read-tool-body-keeps-output ()
  "Verify read-kind tools that are not file reads still show their output."
  (let ((raw-in (make-hash-table :test 'equal)))
    (puthash "url" "https://example.com" raw-in)
    (let ((body (emash-transcript-format-tool-body
                 :kind "read" :raw-in raw-in :out-text "page contents")))
      (should (string-match-p "OUT" body))
      (should (string-match-p "page contents" body)))))

(ert-deftest emash-core-test-skill-tool-body-omits-output ()
  "Verify skill cards keep their input but omit loaded skill instructions."
  (let ((raw-in (make-hash-table :test 'equal)))
    (puthash "skill" "using-superpowers" raw-in)
    (let ((body (emash-transcript-format-tool-body
                 :kind "other" :raw-in raw-in :out-text "skill instructions")))
      (should (string-match-p "IN" body))
      (should (string-match-p "using-superpowers" body))
      (should-not (string-match-p "OUT" body))
      (should-not (string-match-p "skill instructions" body)))))

(ert-deftest emash-core-test-composer-history-capf-safety-and-queue ()
  "Verify composer history, `@` file & `/` CAPFs, safety rules, and queue."
  (let* ((tmp-dir (file-name-as-directory (make-temp-file "emash-core-" t)))
         (f1 (expand-file-name "demo.el" tmp-dir)))
    (unwind-protect
        (progn
          (with-temp-file f1 (insert ";; demo\n"))
          (with-temp-buffer
            (setq default-directory tmp-dir)
            (emash-mode)
            (setq-local project-find-functions nil)
            (setq-local emash-composer-command-alist-fn
                        (lambda () '(("/compact" . "Compact"))))
            (emash-composer-record-history "one")
            (emash-composer-replace "draft")
            (emash-composer-history-prev)
            (should (equal (emash-composer-text) "one"))
            (emash-composer-history-next)
            (should (equal (emash-composer-text) "draft"))

            (emash-composer-replace "/")
            (goto-char (point-max))
            (should (member "/compact" (nth 2 (emash-composer-command-capf))))

            (emash-composer-replace "@")
            (goto-char (point-max))
            (should (member "demo.el" (nth 2 (emash-composer-file-capf))))

            (should (emash-composer-should-auto-approve-p "bash" "git status" 'rules))
            (should-not (emash-composer-should-auto-approve-p "bash" "git status && rm -rf /tmp/x" 'rules))
            (should (emash-composer-should-auto-approve-p "bash" "git status --short" 'rules))
            (should (emash-composer-should-auto-approve-p "read" nil 'rules))
            (should-not (emash-composer-should-auto-approve-p "read" "unknown" 'rules))
            (dolist (tool '("edit" "write"))
              (should-not (emash-composer-should-auto-approve-p tool nil 'rules))
              (should-not (emash-composer-should-auto-approve-p tool "ls" 'rules)))
            (dolist (cmd '("lsdemo" "git statusdemo" "pwd-example" "ls > out" "ls | cat"))
              (should-not (emash-composer-should-auto-approve-p "bash" cmd 'rules)))
            (should-not (emash-composer-should-auto-approve-p "bash" "git push --force" 'all-safe))))
      (delete-directory tmp-dir t))))

(ert-deftest emash-core-test-hyperbole-and-session-list ()
  "Verify Hyperbole target detection and session list rendering."
  (let* ((tmp-dir (file-name-as-directory (make-temp-file "emash-hb-" t)))
         (f1 (expand-file-name "a.el" tmp-dir)))
    (unwind-protect
        (progn
          (with-temp-file f1 (insert "x\ny\n"))
          (with-temp-buffer
            (setq default-directory tmp-dir)
            (emash-mode)
            (setq-local project-find-functions nil)
            (emash-transcript-assistant-chunk (format "See [link](file://%s#L2) and a.el.\n" f1))
            (emash-transcript-finish-turn)
            (goto-char (point-min))
            (search-forward "link")
            (goto-char (match-beginning 0))
            (let ((tgt (emash-ui--hyperbole-at-point)))
              (should (eq (plist-get tgt :kind) 'link)))
            (search-forward "and a")
            (let ((tgt (emash-ui--hyperbole-at-point)))
              (should (eq (plist-get tgt :kind) 'file))
              (should (equal (plist-get tgt :path) f1)))))
      (delete-directory tmp-dir t)))

  (with-temp-buffer
    (emash-session-list-mode)
    (emash-session-render
     '((:id "s1" :cwd "/tmp/p1" :title "First" :updated "2026-12-08T01:00:00Z" :running t)))
    (let ((txt (buffer-string)))
      (should (string-match-p "Recents" txt))
      (should (string-match-p "First" txt))
      (should (string-match-p "/tmp/p1" txt)))))

(ert-deftest emash-core-test-markdown-local-link-opens-line ()
  "Open Codex-style Markdown targets as local files."
  (let* ((dir (make-temp-file "emash-links-" t))
         (file (expand-file-name "example.el" dir))
         (default-directory (file-name-as-directory dir)))
    (unwind-protect
        (progn
          (with-temp-file file (insert "one\ntwo\nthree\n"))
          (dolist (target (list (concat file ":2")
                                "example.el:2"
                                (concat "file://" file "#L2")))
            (with-temp-buffer
              (emash-mode)
              (emash-transcript-assistant-chunk (format "[source](%s)" target))
              (emash-transcript-finish-turn)
              (goto-char (point-min))
              (search-forward "source")
              (backward-char 2)
              (save-window-excursion
                (emash-ui--hyperbole-act (emash-ui--hyperbole-at-point))
                (should (equal (buffer-file-name) file))
                (should (= (line-number-at-pos) 2))))))
      (when-let* ((buffer (get-file-buffer file))) (kill-buffer buffer))
      (delete-directory dir t))))

(ert-deftest emash-core-test-adjacent-folded-fragments-isolate-mouse-face ()
  "Verify consecutive folded fragment headers do not share a contiguous `mouse-face'."
  (with-temp-buffer
    (emash-mode)
    (emash-ui-upsert-fragment "f1" :header "Think 1" :body "b1" :folded t)
    (emash-ui-upsert-fragment "f2" :header "Tool 2" :body "b2" :folded t)
    (let* ((b1 (emash-ui-find-fragment "f1"))
           (b2 (emash-ui-find-fragment "f2"))
           (eol1 (1- (cdr b1))))
      (should (eq (get-text-property (car b1) 'mouse-face) 'highlight))
      (should-not (get-text-property eol1 'mouse-face))
      (should (eq (get-text-property eol1 'keymap) emash-ui-header-map))
      (should (eq (get-text-property (car b2) 'mouse-face) 'highlight))
      (should (= (next-single-property-change (car b1) 'mouse-face) eol1)))))

(defun emash-core-test--fragment-expanded-p (block-id)
  "Return non-nil when fragment BLOCK-ID exists and is not folded."
  (let ((bounds (emash-ui-find-fragment block-id)))
    (and bounds
         (not (plist-get (get-text-property (car bounds) 'emash-fragment-state)
                         :folded)))))

(ert-deftest emash-core-test-long-process-fold ()
  "Fold once past 20 logical lines, preserving manual expansion and prose."
  (with-temp-buffer
    (emash-mode)
    (let* ((short (apply #'concat (make-list 20 "line\n")))
           (long (concat short "last")))
      (emash-transcript-thought-chunk short)
      (should (emash-core-test--fragment-expanded-p "thought-1"))
      (emash-transcript-thought-chunk "last")
      (emash-transcript-flush-thought)
      (should-not (emash-core-test--fragment-expanded-p "thought-1"))
      (emash-transcript-upsert-tool-card "a" :title "Run" :body short)
      (should (emash-core-test--fragment-expanded-p "tool-a"))
      (emash-transcript-upsert-tool-card "a" :title "Run" :body long)
      (should-not (emash-core-test--fragment-expanded-p "tool-a"))
      (should-not (string-match-p "last" (buffer-string)))
      (goto-char (car (emash-ui-find-fragment "tool-a")))
      (emash-ui-toggle-fold-at-point)
      (emash-transcript-upsert-tool-card "a" :title "Run" :body (concat long "\nmore"))
      (should (emash-core-test--fragment-expanded-p "tool-a"))
      (should (string-match-p "more" (buffer-string)))
      (emash-transcript-upsert-tool-card "b" :title "Read" :body long)
      (should-not (emash-core-test--fragment-expanded-p "tool-b"))
      (emash-transcript-assistant-chunk (concat long " answer"))
      (emash-transcript-finish-turn)
      (should (string-match-p (regexp-quote (concat long " answer")) (buffer-string))))))

(ert-deftest emash-core-test-auto-expand-active-fragment ()
  "Verify only the newest thinking/tool fragment is auto-expanded."
  (with-temp-buffer
    (emash-mode)
    (emash-transcript-thought-chunk "first thought")
    (should (emash-core-test--fragment-expanded-p "thought-1"))
    ;; The header carries no truncated preview: the body is shown instead.
    (should (string-match-p "^▾ ✶ Think\n" (buffer-string)))
    ;; A newer card folds the thinking block and expands itself.
    (emash-transcript-upsert-tool-card "c1" :title "Read a" :status "in_progress"
                                       :body "  body one")
    (should (emash-core-test--fragment-expanded-p "tool-c1"))
    (should-not (emash-core-test--fragment-expanded-p "thought-1"))
    (should (string-match-p "^▸ ✶ Think\n" (buffer-string)))
    (should-not (string-match-p "first thought" (buffer-string)))
    ;; Card bodies are indented past the `▸ ● ' header prefix, and wrapped
    ;; body lines align under the body text instead of under the header icon.
    (should (string-match-p "^    body one$" (buffer-string)))
    (should (equal (substring-no-properties
                    (get-text-property (1+ (string-match "body one" (buffer-string)))
                                       'wrap-prefix))
                   (concat "┆ " "    ")))
    (should (string-match-p "body one" (buffer-string)))
    ;; Streaming the same card again keeps its expanded state.
    (emash-transcript-upsert-tool-card "c1" :title "Read a" :status "completed"
                                       :body "  body one")
    (should (emash-core-test--fragment-expanded-p "tool-c1"))
    ;; A manual collapse on the active card survives later updates.
    (goto-char (car (emash-ui-find-fragment "tool-c1")))
    (emash-ui-toggle-fold-at-point)
    (emash-transcript-upsert-tool-card "c1" :title "Read a" :status "completed"
                                       :body "  body one")
    (should-not (emash-core-test--fragment-expanded-p "tool-c1"))
    ;; The next card folds the previous one again.
    (emash-transcript-upsert-tool-card "c2" :title "Read b" :status "in_progress"
                                       :body "  body two")
    (should (emash-core-test--fragment-expanded-p "tool-c2"))
    (should-not (emash-core-test--fragment-expanded-p "tool-c1"))
    ;; The final reply prose folds the last process block as well.
    (emash-transcript-assistant-chunk "final answer")
    (should-not (emash-core-test--fragment-expanded-p "tool-c2"))))

(ert-deftest emash-core-test-json-args-formatting ()
  "Verify tool arguments render as stable multi-line key/value blocks."
  (let* ((args (emash-ht "command" "grep foo /var/log/messages"
                         "host" "10.1.2.3"
                         "opts" (vector (emash-ht "retries" 2))
                         "script" "line one\n  indented\n"))
         (txt (emash-transcript-format-json-args args)))
    (should (equal (split-string txt "\n")
                   '("command: grep foo /var/log/messages"
                     "host: 10.1.2.3"
                     "opts:"
                     "  - retries: 2"
                     "script:"
                     "  line one"
                     "    indented"))))
  (should-not (emash-transcript-format-json-args nil))
  (should-not (emash-transcript-format-json-args (make-hash-table :test 'equal)))
  (let ((body (emash-transcript-format-tool-body
               :kind "other" :raw-in (emash-ht "server" "rcos-ssh" "tool" "rcos_ssh")
               :out-text "ok")))
    (should (string-match-p "^  IN$" body))
    (should (string-match-p "^    server: rcos-ssh$" body))
    (should (string-match-p "^    tool: rcos_ssh$" body))
    (should (string-match-p "^  OUT$" body))
    (should (string-match-p "^    ok$" body))))

(defun emash-core-test--fragment-header-line (block-id)
  "Return the header line text of fragment BLOCK-ID, without properties."
  (let* ((bounds (emash-ui-find-fragment block-id))
         (text (and bounds (buffer-substring-no-properties
                            (car bounds) (cdr bounds)))))
    (when text (car (split-string text "\n")))))

(ert-deftest emash-core-test-long-command-hangs-under-prompt ()
  "Verify long commands stay one logical line and hang after wrapping."
  (let* ((long-cmd (mapconcat #'identity (make-list 40 "arg") " "))
         (body (emash-transcript-format-tool-body :kind "execute" :cmd long-cmd)))
    ;; No hard wrapping: the window decides where lines break.
    (should-not (string-match-p "\n" body))
    (should (string-prefix-p "  $ arg" body))
    (with-temp-buffer
      (emash-mode)
      (emash-transcript-upsert-tool-card
       "c1" :title "run" :status "completed" :body body)
      (let* ((buf (buffer-string))
             (pos (string-match "arg arg" buf)))
        (should pos)
        ;; Command lines wrap 2 columns further right than ordinary body text.
        (should (equal (substring-no-properties
                        (get-text-property pos 'wrap-prefix))
                       (concat "┆ " (make-string (+ emash-ui--body-wrap-cols 2) ?\s)))))))
  ;; Short commands keep the single-line form.
  (should (equal (emash-transcript-format-tool-body :kind "execute" :cmd "ls -l")
                 "  $ ls -l"))
  ;; Explicit newlines stay hard breaks with a hanging indent.
  (should (equal (split-string (emash-transcript-format-tool-body
                                :kind "execute"
                                :cmd "for i in 1 2; do\n  echo $i\ndone")
                               "\n")
                 '("  $ for i in 1 2; do" "      echo $i" "    done"))))

(ert-deftest emash-core-test-header-follows-window-width ()
  "Verify tool headers retruncate when the window width changes."
  (with-temp-buffer
    (emash-mode)
    (let* ((cmd (concat "cd /home/pandaye/aish/sources/rccpcangjie-worktrees/hotfix-721862-memory"
                        " && git push origin hotfix-develop-sp-1.0R8P1-721862 && python3 -c '"
                        "\nimport os, json, subprocess\n"
                        (make-string 120 ?x))))
      (emash-transcript-upsert-tool-card
       "c1" :title cmd :status "completed" :subtitle " (run_command)"
       :body (emash-transcript-format-tool-body :kind "execute" :cmd cmd))
      ;; Multi-line titles collapse to a single truncated header line.
      (let ((wide (emash-core-test--fragment-header-line "tool-c1")))
        (should (string-prefix-p "▾ ● cd /home/pandaye/aish/" wide))
        (should (string-suffix-p "… (run_command)" wide))
        (should (<= (string-width wide) 100))
        (should (string-match-p "\$ cd /home/pandaye/aish/" (buffer-string)))
        (should (string-match-p "import os, json, subprocess" (buffer-string)))
        ;; A narrower window re-renders the header shorter without a reload.
        (cl-letf (((symbol-function 'emash-ui--window-width)
                   (lambda (&optional _window) 60)))
          (emash-ui-refresh-fragments)
          (let ((narrow (emash-core-test--fragment-header-line "tool-c1")))
            (should (< (string-width narrow) (string-width wide)))
            (should (string-suffix-p " (run_command)" narrow))
            (should (string-suffix-p "… (run_command)" narrow)))))))
  ;; Short titles are untouched.
  (should (equal (emash-transcript-single-line-title "Read a.txt") "Read a.txt")))

(ert-deftest emash-core-test-thinking-coalesced ()
  "Verify reasoning deltas are coalesced instead of re-rendered per token."
  (with-temp-buffer
    (emash-mode)
    (dotimes (i 40) (emash-transcript-thought-chunk (format "chunk-%d " i)))
    ;; The first delta opens the fragment synchronously; the rest queue up.
    (should (string-match-p "chunk-0" (buffer-string)))
    (should-not (string-match-p "chunk-39" (buffer-string)))
    (should (timerp emash-transcript--thought-timer))
    ;; A flush (tool card, reply, end of turn) renders everything at once.
    (emash-transcript-flush-thought)
    (should (string-match-p "chunk-0" (buffer-string)))
    (should (string-match-p "chunk-39" (buffer-string)))
    (should-not (timerp emash-transcript--thought-timer))
    (should (emash-core-test--fragment-expanded-p "thought-1"))
    ;; Only one thinking fragment, however many deltas arrived.
    (let ((count 0))
      (goto-char (point-min))
      (while (search-forward "✶ Think" nil t) (setq count (1+ count)))
      (should (= count 1)))))

(ert-deftest emash-core-test-thinking-regains-focus-after-tool-card ()
  "Verify reasoning that resumes after a tool card expands and folds the card."
  (with-temp-buffer
    (emash-mode)
    (emash-transcript-thought-chunk "first")
    (should (emash-core-test--fragment-expanded-p "thought-1"))
    (emash-transcript-upsert-tool-card "c1" :title "Read a" :status "in_progress"
                                       :body "  body")
    (should (emash-core-test--fragment-expanded-p "tool-c1"))
    (should-not (emash-core-test--fragment-expanded-p "thought-1"))
    ;; New reasoning opens expanded and folds the tool card back down.
    (emash-transcript-thought-chunk "second")
    (should (emash-core-test--fragment-expanded-p "thought-2"))
    (should-not (emash-core-test--fragment-expanded-p "tool-c1"))
    ;; Coalesced deltas of the active fragment keep it expanded.
    (emash-transcript-thought-chunk " more")
    (emash-transcript-flush-thought)
    (should (emash-core-test--fragment-expanded-p "thought-2"))
    ;; The reply folds the newest reasoning block.
    (emash-transcript-assistant-chunk "done")
    (should-not (emash-core-test--fragment-expanded-p "thought-2"))))

(ert-deftest emash-core-test-fragment-refresh-keeps-point ()
  "Verify streaming re-renders never yank the cursor to a block start."
  (with-temp-buffer
    (emash-mode)
    (emash-transcript-thought-chunk "第一段思考")
    (emash-transcript-flush-thought)
    (emash-transcript-upsert-tool-card "c1" :title "Read a" :status "in_progress"
                                       :body "  out")
    ;; Point inside a body stays on its text while the body keeps growing.
    (goto-char (- (cdr (emash-ui-find-fragment "thought-1")) 3))
    (let ((pt (point)))
      (setq emash-transcript--thought-id "thought-1"
            emash-transcript--thought-pending (list "更多思考"))
      (emash-transcript--render-thought)
      (should (= (point) pt)))
    ;; Point at the next block's start does not fall back to the previous block.
    (goto-char (car (emash-ui-find-fragment "tool-c1")))
    (setq emash-transcript--thought-id "thought-1"
          emash-transcript--thought-pending (list "还要更多"))
    (emash-transcript--render-thought)
    (should (= (point) (car (emash-ui-find-fragment "tool-c1"))))))

(ert-deftest emash-core-test-refresh-leaves-point-before-fragment ()
  "Verify re-rendering a fragment never drags a point that sits before it."
  (with-temp-buffer
    (emash-mode)
    (emash-transcript-user-message "读上面这段时的光标不该动")
    (emash-transcript-thought-chunk "最新思考块")
    (emash-transcript-flush-thought)
    ;; Point sits in the user message above the streaming thinking block.
    (goto-char (+ (point-min) 4))
    (let ((pt (point)))
      (setq emash-transcript--thought-id "thought-1"
            emash-transcript--thought-pending (list "追加思考"))
      (emash-transcript--render-thought)
      (should (= (point) pt)))
    ;; Updating a tool card below the point must not move it either.
    (goto-char (+ (point-min) 4))
    (let ((pt (point)))
      (emash-transcript-upsert-tool-card "c1" :title "Read a" :status "in_progress"
                                         :body "  out")
      (emash-transcript-upsert-tool-card "c1" :title "Read a" :status "completed"
                                         :body "  out2")
      (should (= (point) pt)))))

(ert-deftest emash-core-test-following-windows-heuristic ()
  "Verify only windows parked at the transcript bottom follow new output."
  (with-temp-buffer
    (switch-to-buffer (current-buffer))
    (emash-mode)
    (emash-transcript-user-message "hi")
    (emash-transcript-thought-chunk "思考内容")
    (emash-transcript-flush-thought)
    ;; Reading/searching higher up: not following, so nothing may scroll away.
    (goto-char (point-min))
    (should-not (emash-ui--following-windows))
    (let ((isearch-mode t))
      (goto-char (point-max))
      (should-not (emash-ui--following-windows)))
    ;; Parked in the composer: following.
    (goto-char (point-max))
    (should (equal (emash-ui--following-windows)
                   (get-buffer-window-list (current-buffer) nil t)))))

(ert-deftest emash-core-test-refresh-keeps-active-selection ()
  "Verify an active selection keeps its anchor when a block re-renders.
Without this the mark collapses onto the fragment start on every streaming
tick, so a meow `,t'/`,l' selection visually grows back to the block start."
  (with-temp-buffer
    (emash-mode)
    (emash-transcript-thought-chunk "第一行思考\n第二行思考\n第三行思考")
    (emash-transcript-flush-thought)
    (let* ((frag (emash-ui-find-fragment "thought-1"))
           (start (+ (car frag) 8)))
      (goto-char (+ start 3))
      (set-mark (copy-marker start))
      (activate-mark)
      (let ((pt (point))
            (mk (mark t)))
        (setq emash-transcript--thought-id "thought-1"
              emash-transcript--thought-pending (list "追加一句"))
        (emash-transcript--render-thought)
        (should (= (point) pt))
        (should (= (mark t) mk))
        (should mark-active))
      ;; A buffer without an active mark must re-render without error.
      (deactivate-mark)
      (setq emash-transcript--thought-id "thought-1"
            emash-transcript--thought-pending (list "再追加一句"))
      (emash-transcript--render-thought)
      (should (string-match-p "再追加一句" (buffer-string))))))


(defun emash-test-read (client)
  (let ((end (+ (float-time) 2)))
    (with-current-buffer (process-buffer client)
      (while (and (not (string-search "\n" (buffer-string))) (< (float-time) end))
        (accept-process-output nil 0.01))
      (goto-char (point-min))
      (prog1 (json-parse-string (buffer-substring (point) (line-end-position))
                                :object-type 'alist)
        (delete-region (point) (progn (forward-line) (point)))))))

(defmacro emash-test-socket (&rest forms)
  (declare (indent 0))
  `(let* ((socket-dir (make-temp-file "emash" t))
          (path (expand-file-name "sock" socket-dir))
          (emash-mcp--server nil) (emash-mcp--clients nil) clients)
     (unwind-protect
         (cl-flet ((connect ()
                     (car (push (make-network-process
                                 :name "emash-test" :family 'local :service path
                                 :buffer (generate-new-buffer " *emash-test*")
                                 :coding 'utf-8-unix :noquery t) clients))))
           (emash-mcp-start path)
           ,@forms)
       (dolist (client clients)
         (delete-process client)
         (kill-buffer (process-buffer client)))
       (emash-mcp-stop)
       (delete-directory socket-dir t))))

(ert-deftest emash-mcp-test-handshake ()
  (emash-test-socket
    (let ((a (connect)))
      (process-send-string a "{\"jsonrpc\":\"2.0\",\"method\":\"initialize\",\"id\":1,\"params\":{\"clientInfo\":{\"name\":\"中")
      (process-send-string a "文\"}}}\n{\"jsonrpc\":\"2.0\",\"method\":\"notifications/initialized\"}\n{\"jsonrpc\":\"2.0\",\"method\":\"bad\",\"id\":2}\n")
      (let ((result (alist-get 'result (emash-test-read a))))
        (should (alist-get 'protocolVersion result))
        (should (string-search "mcp__emash__list_agents" (alist-get 'instructions result))))
      (should (= -32601 (alist-get 'code (alist-get 'error (emash-test-read a))))))))

(ert-deftest emash-mcp-test-two-clients ()
  (emash-test-socket
    (delete-process (connect))
    (let ((a (connect)) (b (connect)))
      (dolist (client (list a b))
        (process-send-string client "{\"jsonrpc\":\"2.0\",\"id\":7,\"method\":\"tools/list\"}\n"))
      (dolist (client (list a b))
        (should (alist-get 'tools (alist-get 'result (emash-test-read client))))))))

(defmacro emash-test-jobs (&rest body)
  (declare (indent 0))
  `(let* ((dir (make-temp-file "emash-root" t))
          (emash-agent-profiles '(("test" :backend mock :model "m" :effort "high" :access read-only)))
          (emash-agent-allowed-roots (list dir))
          (emash-agent--tasks (make-hash-table :test 'equal))
          (emash-agent--backends nil)
          (emash-composer--pending-interactions nil)
          (emash-agent-confirm nil)
          sent
          (send (lambda (job n text)
                  (push text sent)
                  (emash-agent-update job n 'progress))))
     (unwind-protect
         (progn
           (emash-agent-register-backend 'mock :start send :send send
                                         :cancel (lambda (job n) (emash-agent-update job n 'cancelled)))
           ,@body)
       (delete-directory dir t))))

(ert-deftest emash-agent-test-cwd ()
  (emash-test-jobs
    (make-symbolic-link "/tmp" (expand-file-name "escape" dir))
    (dolist (bad (list "/tmp" "/ssh:host:/tmp" "." (concat dir "/escape")))
      (should-error (emash-agent-delegate "test" bad "task") :type 'emash-agent-error))
    (should-error (emash-agent-delegate "test" dir "  "))
    (should-error (emash-agent-delegate "missing" dir "task"))
    (let ((emash-agent-allowed-roots nil))
      (should-error (emash-agent-delegate "test" dir "task")))))

(ert-deftest emash-agent-test-all-local-directories ()
  (emash-test-jobs
    (let ((emash-agent-allowed-roots t))
      (dolist (bad (list "/ssh:host:/tmp" "." (expand-file-name "missing" dir)))
        (should-error (emash-agent--cwd bad) :type 'emash-agent-error))
      (emash-agent-delegate "test" temporary-file-directory "first")
      (sleep-for .03)
      (should (equal sent '("first"))))))

(ert-deftest emash-agent-test-queued-rounds ()
  (emash-test-jobs
    (let* ((id (plist-get (emash-agent-delegate "test" dir "one") :task_id))
           (job (gethash id emash-agent--tasks)) answer)
      (emash-agent-wait id 30 (lambda (v) (setq answer v)))
      (should (equal "queued" (plist-get (emash-agent-send id "two") :status)))
      (emash-agent-send id "three")
      (sleep-for .02)
      (should (equal sent '("one")))
      (emash-agent-update job 1 'completed "first")
      (sleep-for .02)
      (emash-agent-update job 1 'completed "old")
      (should (equal (plist-get answer :result) "first"))
      (should (equal sent '("two" "one")))
      (emash-agent-update job 2 'permission)
      (emash-agent-wait id 0 (lambda (v) (setq answer v)))
      (should (plist-get answer :blocked_by))
      (emash-agent-cancel id)
      (emash-agent-update job 2 'completed "late")
      (emash-agent-wait id 0 (lambda (v) (setq answer v)))
      (should (equal "cancelled" (plist-get answer :status)))
      (emash-agent-wait id 0 (lambda (v) (setq answer v)) 1)
      (should (equal (plist-get answer :result) "first"))
      (should-error (emash-agent-send id "four")))))

(ert-deftest emash-agent-test-pending-origin ()
  (let* ((a (generate-new-buffer " *first*"))
         (b (generate-new-buffer " *second*"))
         (emash-composer--pending-interactions nil)
         (emash-permission-prompt-policy 'always-queue)
         seen)
    (unwind-protect
        (progn
          (dolist (buf (list a b))
            (emash-composer-enqueue-or-prompt
             (list :buffer buf :id "a" :title "same"
                   :prompt-fn (lambda (item) (push (plist-get item :buffer) seen)))))
          (cl-letf (((symbol-function 'completing-read)
                     (lambda (_ choices &rest _) (caar (last choices)))))
            (emash-composer-answer-pending (current-buffer)))
          (should (equal seen (list b)))
          (should (= (emash-composer-pending-count a) 1)))
      (kill-buffer a) (kill-buffer b))))

(ert-deftest emash-agent-test-confirm ()
  (emash-test-jobs
    (let* ((emash-agent-confirm t)
           (v (emash-agent-delegate "test" dir "task"))
           (item (car emash-composer--pending-interactions)))
      (should (equal "waiting-user" (plist-get v :status)))
      (emash-agent-cancel (plist-get v :task_id))
      (should-not emash-composer--pending-interactions)
      (emash-composer--dispatch-pending item)
      (should-not sent))))

(ert-deftest emash-mcp-test-delegate-roundtrip ()
  (emash-test-jobs
    (let (response)
      (cl-letf (((symbol-function 'emash-mcp--reply)
                 (lambda (_ _id value &optional _code)
                   (setq response (json-parse-string
                                   (plist-get (aref (plist-get value :content) 0) :text)
                                   :object-type 'alist)))))
        (cl-flet ((call (name args)
                    (emash-mcp--call nil 1 (json-parse-string
                                            (json-serialize (list :name name :arguments args))))))
          (call "delegate" (list :agent "test" :cwd dir :task "hi" :access "all"))
          (should (alist-get 'error response))
          (call "delegate" (list :agent "test" :cwd dir :task "hi"))
          (let ((id (alist-get 'task_id response)))
            (should (stringp id))
            (call "send" (list :task_id id :message "again"))
            (should (= (alist-get 'round response) 2))
            (call "wait" (list :task_id id :timeout_seconds 31))
            (should (alist-get 'error response))
            (call "cancel" (list :task_id id))
            (should (equal "cancelled" (alist-get 'status response)))))))))

(ert-deftest emash-mcp-test-wait-cancel ()
  (emash-test-jobs
    (emash-test-socket
      (let* ((client (connect))
             (id (plist-get (emash-agent-delegate "test" dir "test") :task_id))
             (job (emash-agent--get id)))
        (process-send-string
         client (format "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"tools/call\",\"params\":{\"name\":\"wait\",\"arguments\":{\"task_id\":\"%s\"}}}\n{\"jsonrpc\":\"2.0\",\"id\":2,\"method\":\"ping\"}\n" id))
        (should (= 2 (alist-get 'id (emash-test-read client))))
        (should (emash-agent-task-waiters job))
        (process-send-string client "{\"jsonrpc\":\"2.0\",\"method\":\"notifications/cancelled\",\"params\":{\"requestId\":1}}\n{\"jsonrpc\":\"2.0\",\"id\":3,\"method\":\"ping\"}\n")
        (should (= 3 (alist-get 'id (emash-test-read client))))
        (should-not (emash-agent-task-waiters job))
        (should (emash-agent-active-p job 1))
        (emash-agent-update job 1 'completed "done")))))

(ert-deftest emash-agent-test-profiles ()
  (emash-test-jobs
    (should (= 1 (length (plist-get (emash-agent-list) :agents))))
    (let ((emash-agent-allowed-roots (list (expand-file-name "~"))))
      (should-error (emash-agent-delegate "test" "~/" "hello") :type 'emash-agent-error))
    (let ((emash-agent-profiles '(("unsafe" :backend mock :model "m" :effort "low"
                                   :access workspace-write))))
      (should (equal (emash-agent-list) '(:agents []))))
    (emash-agent-register-backend 'mock :start send :send send :cancel #'ignore
                                  :available (lambda () nil))
    (should (equal (emash-agent-list) '(:agents [])))))

(ert-deftest emash-agent-test-shared-directory ()
  (emash-test-jobs
    (let* ((a (expand-file-name "a/src" dir))
           (b (expand-file-name "b/src" dir))
           (buf (generate-new-buffer " *unsaved*")))
      (make-directory a t) (make-directory b t)
      (unwind-protect
          (progn
            (with-current-buffer buf
              (setq buffer-file-name (expand-file-name "draft" b))
              (insert "pending edit"))
            (let* ((id1 (plist-get (emash-agent-delegate "test" a "one") :task_id))
                   (id2 (plist-get (emash-agent-delegate "test" b "two") :task_id)))
              (emash-agent-cancel id1)
              (sleep-for .03)
              (should (equal sent '("two")))
              (should (file-equal-p b (emash-agent-task-cwd (emash-agent--get id2))))
              (should (buffer-modified-p buf))
              (should-not (file-exists-p (expand-file-name "draft" b)))))
        (with-current-buffer buf (set-buffer-modified-p nil))
        (kill-buffer buf)))))

(ert-deftest emash-agent-test-wait-once ()
  (emash-test-jobs
    (let* ((id (plist-get (emash-agent-delegate "test" dir "go") :task_id))
           (job (emash-agent--get id))
           results)
      (should-error (emash-agent-wait id 0 #'ignore 9) :type 'emash-agent-error)
      (dotimes (_ 2)
        (emash-agent-wait id 30 (lambda (v) (push (plist-get v :status) results))))
      (emash-agent-update job 1 'input-needed)
      (emash-agent-update job 1 'progress)
      (emash-agent-update job 1 'completed "done")
      (should (equal results '("waiting-user" "waiting-user")))
      (should-not (emash-agent-task-waiters job)))))

(ert-deftest emash-mcp-test-reconnect-roundtrip ()
  (emash-test-jobs
    (emash-test-socket
      (let ((client (connect)))
        (cl-flet ((call (name args)
                    (process-send-string
                     client (concat (json-serialize
                                     (list :jsonrpc "2.0" :id 9 :method "tools/call"
                                           :params (list :name name :arguments args))) "\n"))
                    (let* ((response (emash-test-read client))
                           (result (alist-get 'result response))
                           (content (aref (alist-get 'content result) 0)))
                      (json-parse-string (alist-get 'text content) :object-type 'alist))))
          (let* ((first (call "delegate" (list :agent "test" :cwd dir :task "检查")))
                 (id (alist-get 'task_id first))
                 (job (emash-agent--get id)))
            (should (= 1 (alist-get 'round first)))
            (should (= 2 (alist-get 'round (call "send" (list :task_id id :message "复查")))))
            (delete-process client)
            (setq client (connect))
            (run-at-time .03 nil #'emash-agent-update job 1 'completed "测试失败")
            (should (equal "测试失败" (alist-get 'result (call "wait" (list :task_id id :round 1)))))
            (should (equal "cancelled" (alist-get 'status (call "cancel" (list :task_id id)))))
            (should (equal "测试失败" (alist-get 'result (call "wait" (list :task_id id :round 1)))))))))))

(ert-deftest emash-mcp-test-answer-question-and-block-permission ()
  (emash-test-jobs
    (let* ((buf (generate-new-buffer " *emash-q*"))
           (emash-permission-prompt-policy 'always-queue)
           (resolved nil)
           response)
      (unwind-protect
          (cl-letf (((symbol-function 'emash-mcp--reply)
                     (lambda (_ _id value &optional _code)
                       (setq response (json-parse-string
                                       (plist-get (aref (plist-get value :content) 0) :text)
                                       :object-type 'alist)))))
            (cl-flet ((call (name args)
                        (emash-mcp--call nil 1 (json-parse-string
                                                (json-serialize (list :name name :arguments args))))))
              (should (seq-some (lambda (tool) (equal (plist-get tool :name) "answer"))
                                (emash-mcp--tools)))
              (let* ((id (plist-get (emash-agent-delegate "test" dir "work") :task_id))
                     (job (emash-agent--get id)))
                (sleep-for .02)
                (setf (emash-agent-task-buffer job) buf)
                ;; Enqueue both a permission item and a question item
                (emash-composer-enqueue-or-prompt
                 (list :id "perm-1" :round 1 :kind 'approval :buffer buf :title "Run rm"))
                (emash-composer-enqueue-or-prompt
                 (list :id "q-1" :round 1 :kind 'question :buffer buf :title "Ask"
                       :questions (vector (list :id "choice" :question "Pick one?"
                                                :multi_select :false
                                                :options (vector (list :label "A") (list :label "B"))))
                       :answer-fn (lambda (it ans rej)
                                    (push (list (plist-get it :id) ans rej) resolved))))
                (emash-agent-update job 1 'input-needed)
                ;; wait(0) exposes only the question interaction, not the permission
                (let (snap)
                  (emash-agent-wait id 0 (lambda (v) (setq snap v)))
                  (should (equal (plist-get snap :status) "waiting-user"))
                  (should (= (length (plist-get snap :interactions)) 1))
                  (should (equal (plist-get (aref (plist-get snap :interactions) 0) :interaction_id)
                                 "q-1")))
                ;; Permission cannot be answered via MCP
                (call "answer" (list :task_id id :interaction_id "perm-1"
                                     :answers (vector (list :id "choice" :selected ["A"]))))
                (should (equal (alist-get 'error response) "interaction_not_answerable"))
                ;; Unknown question ID is rejected
                (call "answer" (list :task_id id :interaction_id "q-1"
                                     :answers (vector (list :id "wrong" :selected ["A"]))))
                (should (equal (alist-get 'error response) "invalid_arguments"))
                ;; Both answers and reject together are invalid
                (call "answer" (list :task_id id :interaction_id "q-1" :reject t
                                     :answers (vector (list :id "choice" :selected ["A"]))))
                (should (equal (alist-get 'error response) "invalid_arguments"))
                ;; Valid answer resolves question; permission still keeps status waiting-user
                (call "answer" (list :task_id id :interaction_id "q-1"
                                     :answers (vector (list :id "choice" :selected ["A"]))))
                (should-not (alist-get 'error response))
                (should (equal (alist-get 'status response) "waiting-user"))
                (should-not (alist-get 'interactions response))
                (should (= (length resolved) 1))
                (should (equal (caar resolved) "q-1"))
                ;; Answering again fails cleanly
                (call "answer" (list :task_id id :interaction_id "q-1" :reject t))
                (should (equal (alist-get 'error response) "interaction_not_found"))
                ;; Clear permission and test reject transitions back to running
                (setq emash-composer--pending-interactions nil)
                (emash-composer-enqueue-or-prompt
                 (list :id "q-2" :round 1 :kind 'question :buffer buf :title "Ask 2"
                       :questions (vector (list :id "q2" :question "Continue?"
                                                :multi_select :false :options []))
                       :answer-fn (lambda (it ans rej)
                                    (push (list (plist-get it :id) ans rej) resolved))))
                (emash-agent-update job 1 'input-needed)
                (call "answer" (list :task_id id :interaction_id "q-2" :reject t))
                (should (equal (alist-get 'status response) "running"))
                (should (eq (nth 2 (car resolved)) t)))))
        (kill-buffer buf)))))

(ert-deftest emash-agent-test-prune-and-cleanup-finished-buffers ()
  (emash-test-jobs
    (let* ((emash-agent-max-finished-buffers 1)
           (b1 (generate-new-buffer " *emash-fin-1*"))
           (b2 (generate-new-buffer " *emash-fin-2*"))
           (b3 (generate-new-buffer " *emash-run-3*"))
           (id1 (plist-get (emash-agent-delegate "test" dir "one") :task_id))
           (id2 (plist-get (emash-agent-delegate "test" dir "two") :task_id))
           (id3 (plist-get (emash-agent-delegate "test" dir "three") :task_id))
           (j1 (emash-agent--get id1))
           (j2 (emash-agent--get id2))
           (j3 (emash-agent--get id3)))
      (unwind-protect
          (progn
            (sleep-for .02)
            (with-current-buffer b1 (emash-agent-bind j1))
            (with-current-buffer b2 (emash-agent-bind j2))
            (with-current-buffer b3 (emash-agent-bind j3))
            (emash-agent-update j1 1 'completed "res-1")
            (setf (emash-agent-task-finished-at j1) 100.0)
            (emash-agent-update j2 1 'completed "res-2")
            (setf (emash-agent-task-finished-at j2) 200.0)
            (sleep-for .02)
            ;; Oldest finished buffer (b1) pruned, newest (b2) and running (b3) kept
            (should-not (buffer-live-p b1))
            (should (buffer-live-p b2))
            (should (buffer-live-p b3))
            ;; Completed result of pruned job remains queryable via wait
            (let (snap)
              (emash-agent-wait id1 0 (lambda (v) (setq snap v)) 1)
              (should (equal (plist-get snap :result) "res-1")))
            ;; Manual cleanup kills remaining finished buffer but keeps running one
            (should (= (emash-agent-cleanup t) 1))
            (should-not (buffer-live-p b2))
            (should (buffer-live-p b3)))
        (dolist (b (list b1 b2 b3))
          (when (buffer-live-p b) (kill-buffer b)))))))

(ert-deftest emash-core-test-height-change-skips-fragment-refresh ()
  "Opening/closing a minibuffer only changes height and must not re-render."
  (with-temp-buffer
    (emash-mode)
    (let ((width 120)
          (scheduled 0))
      (cl-letf (((symbol-function 'window-list) (lambda (&rest _) (list 'win)))
                ((symbol-function 'window-buffer) (lambda (_) (current-buffer)))
                ((symbol-function 'emash-ui--window-width) (lambda (&optional _) width))
                ((symbol-function 'emash-ui-schedule-refresh)
                 (lambda (_) (setq scheduled (1+ scheduled)))))
        ;; First size-change (e.g. minibuffer opens): records width, skips refresh
        (emash-ui--on-frame-size-change nil)
        (should (= scheduled 0))
        (should (= emash-ui--last-render-width 120))
        ;; Repeated height-only changes (minibuffer grows/closes): still skipped
        (emash-ui--on-frame-size-change nil)
        (should (= scheduled 0))
        ;; Actual width change schedules a refresh
        (setq width 80)
        (emash-ui--on-frame-size-change nil)
        (should (= scheduled 1))))))

(provide 'emash-core-test)
;;; emash-core-test.el ends here
