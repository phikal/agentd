;;; agentd-test.el --- Tests for the agentd Emacs client  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: AGPL-3.0-or-later

(require 'ert)
(require 'agentd)

(defmacro agentd-test--with-conversation (&rest body)
  "Run BODY with a conversation for a temporary directory.
BODY can refer to `root' and `conversation'."
  (declare (indent 0) (debug t))
  `(let* ((root (agentd--canonical temporary-file-directory))
          (conversation (agentd--make-conversation :root root))
          (agentd--conversations (make-hash-table :test #'equal)))
     (puthash root conversation agentd--conversations)
     ,@body))

(defun agentd-test--pending-prompts (conversation)
  "Return the prompts queued in CONVERSATION."
  (mapcar #'agentd--entry-prompt (agentd--conversation-pending conversation)))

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
          (cl-letf (((symbol-function 'project-prompt-project-dir)
                     (lambda (&rest _) root)))
            (should (equal root (agentd--default-root nested t)))))
      (delete-directory nested t))))

(ert-deftest agentd-record-tracks-session-and-result ()
  (agentd-test--with-conversation
    (agentd--record conversation '((type . "session") (id . "s1")))
    (should (equal "s1" (agentd--conversation-session conversation)))
    (agentd--record conversation '((type . "result") (outcome . "error")
                                   (error . "boom") (session_id . "s2")))
    (should (equal "s2" (agentd--conversation-session conversation)))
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
    (let ((process (make-pipe-process :name "agentd-test-filter" :noquery t)))
      (unwind-protect
          (progn
            (process-put process 'agentd-conversation conversation)
            (process-put process 'agentd-partial "")
            (agentd--process-filter process "{\"type\":\"session\",\"id\"")
            (should-not (agentd--conversation-session conversation))
            (agentd--process-filter process ":\"s1\"}\n")
            (should (equal "s1" (agentd--conversation-session conversation))))
        (delete-process process)))))

(ert-deftest agentd-process-filter-reports-malformed-records ()
  (agentd-test--with-conversation
    (let ((process (make-pipe-process :name "agentd-test-filter" :noquery t))
          (messages nil))
      (unwind-protect
          (progn
            (process-put process 'agentd-conversation conversation)
            (process-put process 'agentd-partial "")
            (cl-letf (((symbol-function 'message)
                       (lambda (format &rest args)
                         (push (apply #'format format args) messages))))
              (agentd--process-filter process "{\"type\":\"session\"\n"))
            (should (string-match-p "^agentd: protocol error: "
                                    (car messages))))
        (delete-process process)))))

(ert-deftest agentd-run-arguments-build-the-command-line ()
  (let ((conversation (agentd--make-conversation :root "/tmp/" :session "s1")))
    (should (equal '("do" "--json" "--continue" "--" "do it")
                   (agentd--run-arguments conversation "do it")))
    (setf (agentd--conversation-session conversation) nil)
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
            (should (assoc buffer (agentd--conversation-locks conversation)))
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
            (should-not (assoc buffer (agentd--conversation-locks conversation)))
            (should (null (agentd--conversation-locks conversation))))
        (when (buffer-live-p buffer)
          (with-current-buffer buffer (set-buffer-modified-p nil))
          (kill-buffer buffer))
        (when (file-exists-p file) (delete-file file))))))

(ert-deftest agentd-enqueue-appends-prompts ()
  (agentd-test--with-conversation
    (let ((messages nil))
      (cl-letf (((symbol-function 'message)
                 (lambda (format &rest args)
                   (push (apply #'format format args) messages))))
        (agentd--enqueue conversation "first")
        (agentd--enqueue conversation "second")
        (should (equal '("agentd: prompt queued" "agentd: prompt queued")
                       (reverse messages)))))
    (should (equal '("first" "second")
                   (agentd-test--pending-prompts conversation)))))

(ert-deftest agentd-start-next-skips-blank-entries ()
  (agentd-test--with-conversation
    (setf (agentd--conversation-pending conversation)
          (list (agentd--make-entry :prompt "   ")
                (agentd--make-entry :prompt "second")
                (agentd--make-entry :prompt "third")))
    (let (started)
      (cl-letf (((symbol-function 'agentd--start-run)
                 (lambda (_conversation prompt &optional _context)
                   (setq started prompt))))
        (agentd--start-next conversation))
      (should (equal "second" started))
      (should (equal '("third")
                     (agentd-test--pending-prompts conversation))))))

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
      (should (equal '("second")
                     (agentd-test--pending-prompts conversation)))
      (should (equal "context body"
                     (agentd--entry-context
                      (car (agentd--conversation-pending conversation))))))))

(ert-deftest agentd-submit-queues-while-running ()
  (agentd-test--with-conversation
    (let ((process (make-pipe-process :name "agentd-test-busy" :noquery t)))
      (unwind-protect
          (progn
            (setf (agentd--conversation-process conversation) process)
            (agentd--submit conversation "first prompt")
            (agentd--submit conversation "second\nprompt")
            (should (equal '("first prompt" "second\nprompt")
                           (agentd-test--pending-prompts conversation))))
        (delete-process process)))))

(ert-deftest agentd-submit-runs-when-idle ()
  (agentd-test--with-conversation
    (let ((started nil))
      (cl-letf (((symbol-function 'agentd--start-run)
                 (lambda (_conversation prompt &optional context)
                   (setq started (list prompt context)))))
        (agentd--submit conversation "hello" "context"))
      (should (equal '("hello" "context") started))
      (should (null (agentd--conversation-pending conversation))))))

(ert-deftest agentd-submit-keeps-context-through-the-queue ()
  (agentd-test--with-conversation
    (let ((process (make-pipe-process :name "agentd-test-busy" :noquery t)))
      (unwind-protect
          (progn
            (setf (agentd--conversation-process conversation) process)
            (agentd--submit conversation "first" "first context")
            (should (equal "first context"
                           (agentd--entry-context
                            (car (agentd--conversation-pending conversation)))))
            (should (equal "running"
                           (agentd--conversation-status conversation))))
        (delete-process process)))))

(ert-deftest agentd-shell-starts-a-comint-buffer-for-the-root ()
  (let* ((root (agentd--canonical temporary-file-directory))
         (name (agentd--buffer-name root))
         (created nil)
         (displayed nil))
    (unwind-protect
        (progn
          (cl-letf (((symbol-function 'comint-check-proc) (lambda (&optional _) nil))
                    ((symbol-function 'make-comint-in-buffer)
                     (lambda (process-name buffer program &optional startfile &rest switches)
                       (setq created (list process-name buffer program startfile switches))
                       buffer))
                    ((symbol-function 'pop-to-buffer)
                     (lambda (buffer &rest _) (setq displayed buffer))))
            (agentd-shell root))
          (let ((buffer (get-buffer name)))
            (should (buffer-live-p buffer))
            (should (equal (list (format "agentd:%s" root) buffer
                                 agentd-shell-program nil '("shell"))
                           created))
            (should (eq displayed buffer))
            (with-current-buffer buffer
              (should (derived-mode-p 'comint-mode))
              (should (equal root default-directory))
              (should (equal "^> " comint-prompt-regexp))
              (should (member "AGENTD_SHELL_RLWRAP=1" process-environment)))))
      (let ((buffer (get-buffer name)))
        (when (buffer-live-p buffer)
          (kill-buffer buffer))))))

(ert-deftest agentd-shell-switches-to-a-live-buffer ()
  (let* ((root (agentd--canonical temporary-file-directory))
         (buffer (get-buffer-create (agentd--buffer-name root)))
         (displayed nil))
    (unwind-protect
        (progn
          (cl-letf (((symbol-function 'comint-check-proc) (lambda (&optional _) t))
                    ((symbol-function 'make-comint-in-buffer)
                     (lambda (&rest _) (error "Started a second shell")))
                    ((symbol-function 'pop-to-buffer)
                     (lambda (buffer &rest _) (setq displayed buffer))))
            (agentd-shell root))
          (should (eq displayed buffer)))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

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
                    (list (agentd--make-entry :prompt "queued prompt")))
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

(provide 'agentd-test)
;;; agentd-test.el ends here
