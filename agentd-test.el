;;; agentd-test.el --- Tests for the agentd Emacs client  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: AGPL-3.0-or-later

(require 'ert)
(require 'agentd)

(defmacro agentd-test--with-conversation (&rest body)
  "Run BODY with a conversation and its queue buffer.
BODY can refer to `root', `conversation', and `queue'."
  (declare (indent 0) (debug t))
  `(let* ((root (agentd--canonical temporary-file-directory))
          (conversation (agentd--make-conversation :root root))
          (queue (agentd--make-queue-buffer conversation))
          (agentd--conversations (make-hash-table :test #'equal)))
     (puthash root conversation agentd--conversations)
     (setf (agentd--conversation-queue-buffer conversation) queue)
     (unwind-protect
         (progn ,@body)
       (when (buffer-live-p queue) (kill-buffer queue)))))

(defun agentd-test--goto-queue-entry (prompt)
  "Move point to the queue entry containing PROMPT in the current buffer."
  (goto-char (point-min))
  (unless (search-forward prompt nil t)
    (error "No queue entry containing %S" prompt))
  (beginning-of-line))

(ert-deftest agentd-canonical-directory-has-trailing-slash ()
  (let ((root (agentd--canonical temporary-file-directory)))
    (should (string-suffix-p "/" root))
    (should (equal root (agentd--canonical (concat root "sub/../"))))))

(ert-deftest agentd-do-resolves-a-project-root ()
  (let* ((root (agentd--canonical temporary-file-directory))
         (nested (expand-file-name "agentd-test-nested/" root)))
    (make-directory nested t)
    (unwind-protect
        (progn
          (cl-letf (((symbol-function 'agentd--project-root)
                     (lambda (&optional _directory) root)))
            (should (equal root (agentd--default-root nested))))
          (cl-letf (((symbol-function 'agentd--read-project)
                     (lambda (&optional _directory) root)))
            (should (equal root (agentd--default-root nested t)))))
      (delete-directory nested t))))

(ert-deftest agentd-record-tracks-session-and-result ()
  (agentd-test--with-conversation
    (agentd--record conversation '((type . "session") (id . "s1")
                                   (provider . "openai") (model . "gpt")))
    (should (equal "s1" (agentd--conversation-session conversation)))
    (should (equal "openai" (agentd--conversation-provider conversation)))
    (should (equal "gpt" (agentd--conversation-model conversation)))
    (agentd--record conversation '((type . "result") (outcome . "error")
                                   (error . "boom") (session_id . "s2")
                                   (provider . "anthropic") (model . "claude")))
    (should (equal "s2" (agentd--conversation-session conversation)))
    (should (equal "anthropic" (agentd--conversation-provider conversation)))
    (should (equal "claude" (agentd--conversation-model conversation)))
    (should (equal "error" (agentd--conversation-outcome conversation)))
    (should (equal "boom" (agentd--conversation-error conversation)))))

(ert-deftest agentd-queued-record-marks-status-queued ()
  (agentd-test--with-conversation
    (let ((messages nil))
      (cl-letf (((symbol-function 'message)
                 (lambda (format &rest args)
                   (push (apply #'format format args) messages))))
        (agentd--record conversation '((type . "queued") (ahead . 2))))
      (should (agentd--conversation-queued conversation))
      (should (equal "queued" (agentd--conversation-status conversation)))
      (should (equal '("agentd: queued (2 runs ahead)") messages))
      (agentd--record conversation '((type . "session") (id . "s1")))
      (should-not (agentd--conversation-queued conversation))
      (should (equal "idle" (agentd--conversation-status conversation))))))

(ert-deftest agentd-process-filter-handles-partial-records ()
  (agentd-test--with-conversation
    (let ((process (make-pipe-process :name "agentd-test-filter" :noquery t))
          (work (generate-new-buffer " *agentd-test-json*")))
      (unwind-protect
          (progn
            (process-put process 'agentd-conversation conversation)
            (process-put process 'agentd-buffer work)
            (agentd--process-filter process "{\"type\":\"session\",\"id\"")
            (should-not (agentd--conversation-session conversation))
            (agentd--process-filter process ":\"s1\",\"model\":\"gpt\"}\n")
            (should (equal "s1" (agentd--conversation-session conversation)))
            (should (equal "gpt" (agentd--conversation-model conversation))))
        (delete-process process)
        (when (buffer-live-p work) (kill-buffer work))))))

(ert-deftest agentd-flush-partial-reports-protocol-error ()
  (agentd-test--with-conversation
    (let ((process (make-pipe-process :name "agentd-test-flush" :noquery t))
          (work (generate-new-buffer " *agentd-test-json*"))
          (messages nil))
      (unwind-protect
          (progn
            (process-put process 'agentd-conversation conversation)
            (process-put process 'agentd-buffer work)
            (agentd--process-filter process "{\"type\":\"session\"")
            (cl-letf (((symbol-function 'message)
                       (lambda (format &rest args)
                         (push (apply #'format format args) messages))))
              (agentd--flush-partial process))
            (should (string-match-p "^agentd: protocol error: "
                                    (car messages))))
        (delete-process process)
        (when (buffer-live-p work) (kill-buffer work))))))

(ert-deftest agentd-run-arguments-build-the-command-line ()
  (let ((conversation (agentd--make-conversation :root "/tmp/" :session "s1")))
    (should (equal '("do" "--json" "--continue" "--" "do it")
                   (agentd--run-arguments conversation "do it")))
    (setf (agentd--conversation-session conversation) "")
    (should (equal '("do" "--json" "--" "plain")
                   (agentd--run-arguments conversation "plain")))))

(ert-deftest agentd-start-run-pipes-context-on-standard-input ()
  (agentd-test--with-conversation
    (let ((agentd-do-program shell-file-name)
          (capture (make-temp-file "agentd-test-context"))
          process)
      (unwind-protect
          (progn
            (cl-letf (((symbol-function 'agentd--run-arguments)
                       (lambda (_conversation _prompt)
                         (list "-c"
                               (concat "cat > "
                                       (shell-quote-argument capture)
                                       "; printf '{\"type\":\"result\","
                                       "\"outcome\":\"complete\"}\\n'")))))
              (agentd--start-run conversation "explain"
                                 "Region from a.el (line 1):\n\n(+ 1 2)")
              (setq process (agentd--conversation-process conversation))
              (let ((deadline (+ (float-time) 5)))
                (while (and (process-live-p process) (< (float-time) deadline))
                  (accept-process-output nil 0.05)))
              (should (equal "Region from a.el (line 1):\n\n(+ 1 2)"
                             (with-temp-buffer
                               (insert-file-contents capture)
                               (buffer-string))))
              (should (null (agentd--conversation-process conversation)))))
        (when (file-exists-p capture) (delete-file capture))))))

(ert-deftest agentd-start-run-closes-standard-input-and-reports-diagnostics ()
  (agentd-test--with-conversation
    (let ((agentd-do-program shell-file-name)
          (messages nil)
          process)
      (cl-letf (((symbol-function 'agentd--run-arguments)
                 (lambda (_conversation _prompt)
                   (list "-c"
                         (concat "cat >/dev/null; printf diag >&2; "
                                 "printf '{\"type\":\"result\",\"outcome\":\"complete\"}\\n'"))))
                ((symbol-function 'message)
                 (lambda (format &rest args)
                   (push (apply #'format format args) messages))))
        (agentd--start-run conversation "prompt")
        (setq process (agentd--conversation-process conversation))
        (should (process-live-p process))
        (let ((deadline (+ (float-time) 5)))
          (while (and (process-live-p process) (< (float-time) deadline))
            (accept-process-output nil 0.05)))
        (should (not (process-live-p process)))
        (should (null (agentd--conversation-process conversation)))
        (should (equal "diag" (string-trim
                               (agentd--conversation-stderr conversation))))
        (should (member "agentd: diag" messages))))))

(ert-deftest agentd-lock-file-makes-buffer-read-only-and-restores-it ()
  (agentd-test--with-conversation
    (let* ((file (expand-file-name "notes.txt" root))
           (buffer (find-file-noselect file)))
      (unwind-protect
          (progn
            (agentd--record conversation
                            (list (cons 'kind "tool_call")
                                  (cons 'tool_name "write")
                                  (cons 'arguments "{\"path\":\"notes.txt\"}")))
            (with-current-buffer buffer
              (should buffer-read-only)
              (should agentd--locked))
            (should (agentd--find-lock conversation buffer))
            (agentd--release-file-locks conversation)
            (with-current-buffer buffer
              (should-not buffer-read-only)
              (should-not agentd--locked))
            (should (null (agentd--conversation-locks conversation))))
        (when (buffer-live-p buffer) (kill-buffer buffer))
        (when (file-exists-p file) (delete-file file))))))

(ert-deftest agentd-lock-file-skips-buffers-with-unsaved-changes ()
  (agentd-test--with-conversation
    (let* ((file (expand-file-name "notes.txt" root))
           (buffer (find-file-noselect file)))
      (unwind-protect
          (progn
            (with-current-buffer buffer
              (insert "unsaved draft\n"))
            (agentd--record conversation
                            (list (cons 'kind "tool_call")
                                  (cons 'tool_name "write")
                                  (cons 'arguments "{\"path\":\"notes.txt\"}")))
            (with-current-buffer buffer
              (should-not buffer-read-only)
              (should-not agentd--locked)
              (should (buffer-modified-p))
              (should (equal "unsaved draft\n" (buffer-string))))
            (should-not (agentd--find-lock conversation buffer))
            (should (null (agentd--conversation-locks conversation))))
        (when (buffer-live-p buffer)
          (with-current-buffer buffer (set-buffer-modified-p nil))
          (kill-buffer buffer))
        (when (file-exists-p file) (delete-file file))))))

(ert-deftest agentd-enqueue-assigns-increasing-ids ()
  (agentd-test--with-conversation
    (let ((messages nil))
      (cl-letf (((symbol-function 'message)
                 (lambda (format &rest args)
                   (push (apply #'format format args) messages))))
        (should (= 1 (agentd--enqueue conversation "first")))
        (should (= 2 (agentd--enqueue conversation "second")))))
    (should (equal '((1 . "first") (2 . "second"))
                   (agentd--conversation-pending conversation)))
    (with-current-buffer queue
      (should (string-match-p "first" (buffer-string)))
      (should (string-match-p "second" (buffer-string))))))

(ert-deftest agentd-start-next-skips-blank-entries ()
  (agentd-test--with-conversation
    (setf (agentd--conversation-pending conversation)
          '((1 . "   ") (2 . "second") (3 . "third")))
    (let (started)
      (cl-letf (((symbol-function 'agentd--start-run)
                 (lambda (_conversation prompt &optional _context)
                   (setq started prompt))))
        (agentd--start-next conversation))
      (should (equal "second" started))
      (should (equal '((3 . "third"))
                     (agentd--conversation-pending conversation))))))

(ert-deftest agentd-start-next-keeps-queued-context ()
  (agentd-test--with-conversation
    (agentd--enqueue conversation "first")
    (agentd--enqueue conversation "second" "context body")
    (let (started)
      (cl-letf (((symbol-function 'agentd--start-run)
                 (lambda (_conversation prompt &optional context)
                   (setq started (list prompt context)))))
        (agentd--start-next conversation))
      (should (equal '("first" nil) started))
      (should (equal '((2 . "second"))
                     (agentd--conversation-pending conversation)))
      (should (equal "context body"
                     (agentd--queue-entry-context conversation 2))))))

(ert-deftest agentd-kill-entry-deletes-entry-at-point ()
  (agentd-test--with-conversation
    (agentd--enqueue conversation "first")
    (agentd--enqueue conversation "second")
    (with-current-buffer queue
      (agentd-test--goto-queue-entry "first")
      (call-interactively #'agentd-kill-entry))
    (should (equal '((2 . "second"))
                   (agentd--conversation-pending conversation)))))

(ert-deftest agentd-queue-shows-entry-ids-and-prompts ()
  (agentd-test--with-conversation
    (agentd--enqueue conversation "first")
    (agentd--enqueue conversation "second")
    (with-current-buffer queue
      (should (equal '("ID" "Prompt")
                     (mapcar #'car tabulated-list-format)))
      (should (string-match-p "^1 +first$" (buffer-string)))
      (should (string-match-p "^2 +second$" (buffer-string))))))

(ert-deftest agentd-submit-or-edit-queues-while-running ()
  (agentd-test--with-conversation
    (let ((agentd--history nil)
          (process (make-pipe-process :name "agentd-test-busy" :noquery t)))
      (unwind-protect
          (progn
            (setf (agentd--conversation-process conversation) process)
            (agentd--submit-or-edit conversation "first prompt")
            (agentd--submit-or-edit conversation "second\nprompt")
            (should (equal '((1 . "first prompt") (2 . "second\nprompt"))
                           (agentd--conversation-pending conversation)))
            (with-current-buffer queue
              (should (string-match-p "first prompt" (buffer-string)))
              (should (string-match-p "second prompt" (buffer-string)))))
        (delete-process process)))))

(ert-deftest agentd-submit-or-edit-runs-when-idle ()
  (agentd-test--with-conversation
    (let ((agentd--history nil)
          (started nil))
      (cl-letf (((symbol-function 'agentd--start-run)
                 (lambda (_conversation prompt &optional context)
                   (setq started (list prompt context)))))
        (agentd--submit-or-edit conversation "hello" "context"))
      (should (equal '("hello" "context") started))
      (should (null (agentd--conversation-pending conversation)))
      (should (equal '("hello") agentd--history)))))

(ert-deftest agentd-submit-or-edit-keeps-context-through-the-queue ()
  (agentd-test--with-conversation
    (let ((agentd--history nil)
          (process (make-pipe-process :name "agentd-test-busy" :noquery t)))
      (unwind-protect
          (progn
            (setf (agentd--conversation-process conversation) process)
            (agentd--submit-or-edit conversation "first" "first context")
            (should (equal "first context"
                           (agentd--queue-entry-context conversation 1)))
            (should (equal "running"
                           (agentd--conversation-status conversation))))
        (delete-process process)))))

(ert-deftest agentd-queue-recreates-a-killed-queue-buffer ()
  (agentd-test--with-conversation
    (agentd--enqueue conversation "queued prompt")
    (let ((displayed nil))
      (kill-buffer queue)
      (cl-letf (((symbol-function 'display-buffer)
                 (lambda (buffer &rest _) (setq displayed buffer))))
        (let ((agentd--buffer-conversation conversation))
          (agentd-queue root)))
      (unwind-protect
          (progn
            (should (buffer-live-p displayed))
            (should (eq displayed
                        (agentd--conversation-queue-buffer conversation)))
            (with-current-buffer displayed
              (should (string-match-p "queued prompt" (buffer-string)))))
        (when (buffer-live-p displayed) (kill-buffer displayed))))))

(ert-deftest agentd-queue-q-keeps-special-mode-quit ()
  (agentd-test--with-conversation
    (with-current-buffer queue
      (should (eq (key-binding (kbd "q")) #'quit-window)))))

(ert-deftest agentd-region-context-names-file-mode-and-lines ()
  (let* ((root (agentd--canonical temporary-file-directory))
         (file (expand-file-name "notes.txt" root))
         (buffer (find-file-noselect file)))
    (unwind-protect
        (with-current-buffer buffer
          (insert "first\nsecond\nthird\n")
          (set-buffer-modified-p t)
          (let ((context (agentd--region-context
                          (point-min) (point-max) root)))
            (should (string-match-p
                     (regexp-quote
                      "Region from notes.txt (lines 1-3, text-mode, unsaved changes), provided as context:")
                     context))
            (should (string-suffix-p "first\nsecond\nthird\n" context)))
          (save-excursion
            (goto-char (point-min))
            (should (string-match-p
                     (regexp-quote "Region from notes.txt (line 1, text-mode")
                     (agentd--region-context
                      (point-min) (line-end-position) root)))))
      (when (buffer-live-p buffer) (kill-buffer buffer))
      (when (file-exists-p file) (delete-file file)))))

(ert-deftest agentd-region-context-ignores-whitespace ()
  (with-temp-buffer
    (insert "  \n\t\n")
    (should (null (agentd--region-context
                   (point-min) (point-max) temporary-file-directory)))))

(ert-deftest agentd-region-context-names-an-unvisited-buffer ()
  (with-temp-buffer
    (rename-buffer "scratch notes")
    (insert "(+ 1 2)")
    (let ((context (agentd--region-context
                    (point-min) (point-max) temporary-file-directory)))
      (should (string-match-p
               (regexp-quote "Region from buffer scratch notes (line 1, fundamental-mode")
               context))
      (should (string-suffix-p "(+ 1 2)" context)))))

(ert-deftest agentd-conversation-status-reports-activity ()
  (agentd-test--with-conversation
    (should (equal "idle" (agentd--conversation-status conversation)))
    (let ((process (make-pipe-process :name "agentd-test-status" :noquery t)))
      (unwind-protect
          (progn
            (setf (agentd--conversation-process conversation) process)
            (should (equal "running"
                           (agentd--conversation-status conversation)))
            (setf (agentd--conversation-queued conversation) t)
            (should (equal "queued"
                           (agentd--conversation-status conversation))))
        (setf (agentd--conversation-process conversation) nil)
        (delete-process process)))))

(ert-deftest agentd-lighter-shows-status-and-lock ()
  (agentd-test--with-conversation
    (let ((agentd-mode t)
          (buffer (generate-new-buffer " *agentd-test-buffer*")))
      (unwind-protect
          (progn
            (with-current-buffer buffer
              (setq default-directory root)
              (should (equal " agentd:idle" (agentd--lighter)))
              (setf (agentd--conversation-pending conversation)
                    '((1 . "queued prompt")))
              (should (equal " agentd:queued" (agentd--lighter)))
              (setq agentd--locked t)
              (should (equal " agentd:queued:locked" (agentd--lighter))))
            (with-temp-buffer
              (setq default-directory "/agentd-test-elsewhere/")
              (should (null (agentd--lighter)))))
        (kill-buffer buffer)))
    (let ((agentd-mode nil))
      (should (null (agentd--lighter))))))

(ert-deftest agentd-lighter-matches-project-subdirectories ()
  (agentd-test--with-conversation
    (let ((agentd-mode t)
          (sub (expand-file-name "sub/" root))
          (buffer (generate-new-buffer " *agentd-test-buffer*")))
      (make-directory sub t)
      (unwind-protect
          (with-current-buffer buffer
            (setq default-directory sub)
            (should (equal " agentd:idle" (agentd--lighter))))
        (kill-buffer buffer)
        (delete-directory sub t)))))

(ert-deftest agentd-commands-declare-their-modes ()
  (should (equal '(agentd-queue-mode)
                 (command-modes #'agentd-kill-entry)))
  (should (null (command-modes #'agentd-do))))

(provide 'agentd-test)
;;; agentd-test.el ends here
