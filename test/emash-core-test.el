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

(defun emash-core-test--visual-width (str)
  "Return terminal visual width of STR treating box-drawing glyphs as 1 column."
  (let ((w 0))
    (dotimes (i (length str))
      (let ((ch (aref str i)))
        (setq w (+ w (if (memq ch '(?│ ?├ ?─ ?┼ ?┤))
                         1
                       (char-width ch))))))
    w))

(ert-deftest emash-core-test-markdown-rendering ()
  "Verify headings, fenced code blocks, links, and user-body face defaults."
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
      (should (equal (face-attribute 'emash-user-body-face :background) "#3c3836"))
      (should (eq (face-attribute 'emash-user-body-face :extend) t))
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
      (should (= (length lines) 5))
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
      (goto-char (car tb))
      (emash-ui-toggle-fold-at-point))
    (emash-transcript-assistant-chunk "Done **bold**.")
    (emash-transcript-finish-turn 100 20 "completed")
    (let ((txt (buffer-string)))
      (should (string-match-p "Hello" txt))
      (should (string-match-p "✶ Think" txt))
      (should (string-match-p "- old" txt))
      (should (string-match-p "\\+ new" txt))
      (should (string-match-p "└ \\+1 -1" txt))
      (should (string-match-p "Done bold\\." txt))
      (should (string-match-p "100 tok (20 out)" txt))
      (should (string-match-p "Copy" txt)))))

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
            (should (emash-composer-should-auto-approve-p "edit" nil 'rules))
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

(ert-deftest emash-core-test-ibuffer-merge-filter-marks-and-actions ()
  "Verify `emash-ibuffer' merges live buffers & backends, filters, marks, and acts."
  (let* ((emash-ibuffer-backends nil)
         (emash-ibuffer-before-refresh-hook nil)
         (opened nil)
         (archived nil)
         (renamed nil)
         (live-buf (generate-new-buffer " *test-emash-live*"))
         (ibuf-name " *Test-Emash-Ibuffer*"))
    (unwind-protect
        (let ((emash-ibuffer-buffer-name ibuf-name))
          (with-current-buffer live-buf
            (setq default-directory "/tmp/proj-live/")
            (emash-mode)
            (setq emash-chat--backend "dsh"
                  emash-chat--session-id "d1"
                  emash-transcript--busy t)
            (emash-transcript-set-title "Live Chat"))
          (emash-ibuffer-register-backend
           "dsh"
           :label "dsh"
           :list-fn (lambda (_cwd cb)
                      (funcall cb t
                               (list (list :id "d1" :cwd "/tmp/proj-live"
                                           :title "Live Chat" :updated 1764732741000 :running t)
                                     (list :id "d2" :cwd "/tmp/proj-old"
                                           :title "Remote DSH" :updated 1764732700000 :running nil))))
           :open-fn (lambda (sid cwd title) (push (list 'dsh sid cwd title) opened))
           :rename-fn (lambda (sid title cb)
                        (push (list sid title) renamed)
                        (funcall cb t nil))
           :archive-fn (lambda (sid cb)
                         (push sid archived)
                         (funcall cb t nil)))
          (emash-ibuffer-register-backend
           "agy"
           :label "agy"
           :list-fn (lambda (_cwd cb)
                      (funcall cb t
                               (list (list :id "a1" :cwd "/tmp/proj-agy"
                                           :title "Remote AGY" :updated "2026-12-09T09:00:00Z"))))
           :open-fn (lambda (sid cwd title) (push (list 'agy sid cwd title) opened)))
          (emash-ibuffer)
          (with-current-buffer ibuf-name
            (let ((txt (buffer-string)))
              ;; `d1' is merged into one row (shows live buffer name + busy/live badge)
              (should (string-match-p "Live Chat" txt))
              (should (string-match-p "\\*test-emash-live\\*" txt))
              (should (string-match-p "Remote DSH" txt))
              (should (string-match-p "Remote AGY" txt))
              (should (= (hash-table-count emash-ibuffer--rows) 3)))
            ;; Filter by backend and clear
            (emash-ibuffer-filter-by-backend "agy")
            (should (= (length tabulated-list-entries) 1))
            (should (string-match-p "Remote AGY" (buffer-string)))
            (emash-ibuffer-filter-disable)
            (should (= (length tabulated-list-entries) 3))
            ;; Filter live-only
            (emash-ibuffer-toggle-live-only)
            (should (= (length tabulated-list-entries) 1))
            (emash-ibuffer-toggle-live-only)
            ;; Rename `d2' remotely
            (goto-char (point-min))
            (while (and (not (eobp)) (not (equal (tabulated-list-get-id) "dsh:d2")))
              (forward-line 1))
            (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "Renamed DSH")))
              (emash-ibuffer-rename))
            (should (equal renamed '(("d2" "Renamed DSH"))))
            (should (string-match-p "Renamed DSH" (buffer-string)))
            ;; Visit remote `agy:a1' calls backend :open-fn
            (goto-char (point-min))
            (while (and (not (eobp)) (not (equal (tabulated-list-get-id) "agy:a1")))
              (forward-line 1))
            (emash-ibuffer-visit)
            (should (equal opened '((agy "a1" "/tmp/proj-agy" "Remote AGY"))))
            ;; Mark `dsh:d2' for archive (`D') and execute (`x')
            (goto-char (point-min))
            (while (and (not (eobp)) (not (equal (tabulated-list-get-id) "dsh:d2")))
              (forward-line 1))
            (emash-ibuffer-mark-delete)
            (let ((emash-ibuffer--confirm-fn (lambda (_p) t)))
              (emash-ibuffer-do-execute))
            (should (equal archived '("d2")))
            (should-not (gethash "dsh:d2" emash-ibuffer--rows))
            ;; Mark live `dsh:d1' for buffer kill (`K') and execute (`x')
            (goto-char (point-min))
            (while (and (not (eobp)) (not (equal (tabulated-list-get-id) "dsh:d1")))
              (forward-line 1))
            (emash-ibuffer-mark-kill)
            (let ((emash-ibuffer--confirm-fn (lambda (_p) t)))
              (emash-ibuffer-do-execute))
            (should-not (buffer-live-p live-buf))))
      (when (buffer-live-p live-buf) (kill-buffer live-buf))
      (when (get-buffer ibuf-name) (kill-buffer ibuf-name)))))

(provide 'emash-core-test)
;;; emash-core-test.el ends here
