;;; agentd-test.el --- Tests for the agentd Emacs client  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: AGPL-3.0-or-later

(require 'ert)
(require 'agentd)

(defmacro agentd-test--with-process (&rest body)
  "Run BODY with an empty root table and a tracked prompt process.
BODY can refer to `root' and `process'."
  (declare (indent 0) (debug t))
  `(let* ((root (agentd--canonical temporary-file-directory))
          (agentd--states (make-hash-table :test #'equal))
          (agentd--sessions (make-hash-table :test #'equal))
          (agentd--roots-version 0)
          (process (make-pipe-process :name "agentd-test-process" :noquery t)))
     (unwind-protect
         (progn
           (process-put process 'agentd-root root)
           (agentd-test--track-process process)
           ,@body)
       (delete-process process))))

(defun agentd-test--track-process (process)
  "Record PROCESS in the state of the root it belongs to."
  (let* ((root (process-get process 'agentd-root))
         (state (agentd--state root t)))
    (setcar state (cons process (car state)))
    (agentd--refresh-root root)))

(defun agentd-test--wait (process)
  "Wait for PROCESS to exit, or for five seconds."
  (let ((deadline (+ (float-time) 5)))
    (while (and (process-live-p process) (< (float-time) deadline))
      (accept-process-output nil 0.05))))

(defun agentd-test--session-known-p (root)
  "Return non-nil when the client knows a session for ROOT."
  (gethash root agentd--sessions))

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
          (cl-letf (((symbol-function 'project-current)
                     (lambda (&rest _) 'fake-project))
                    ((symbol-function 'project-root)
                     (lambda (&rest _) root)))
            (should (equal root (agentd--default-root nested))))
          (cl-letf (((symbol-function 'project-prompt-project-dir)
                     (lambda (&rest _) root)))
            (should (equal root (agentd--default-root nested t)))))
      (delete-directory nested t))))

(ert-deftest agentd-record-tracks-the-session ()
  (agentd-test--with-process
    (agentd--record process '((type . "session") (id . "s1")))
    (should (agentd-test--session-known-p root))
    (agentd--record process '((type . "result") (outcome . "complete")
                              (session_id . "s2")))
    (should (agentd-test--session-known-p root))
    (should (equal "complete" (process-get process 'agentd-outcome)))
    (agentd--record process '((type . "result") (outcome . "error")
                              (error . "boom")))
    (should-not (agentd-test--session-known-p root))
    (should (equal "error" (process-get process 'agentd-outcome)))
    (should (equal "boom" (process-get process 'agentd-error)))))

(ert-deftest agentd-queued-record-marks-status-queued ()
  (agentd-test--with-process
    (let ((messages nil))
      (should (equal "running" (agentd--status root)))
      (cl-letf (((symbol-function 'message)
                 (lambda (format &rest args)
                   (push (apply #'format format args) messages))))
        (agentd--record process '((type . "queued") (ahead . 2))))
      (should (equal "queued" (agentd--status root)))
      (should (equal '("agentd: queued (2 runs ahead)") messages))
      (agentd--record process '((type . "session") (id . "s1")))
      (should (equal "running" (agentd--status root))))))

(ert-deftest agentd-status-is-nil-without-a-process ()
  (let ((agentd--states (make-hash-table :test #'equal))
        (agentd--roots-version 0)
        (root (agentd--canonical temporary-file-directory)))
    (should (null (agentd--status root)))
    (agentd--state root t)
    (should (null (agentd--status root)))))

(ert-deftest agentd-process-filter-handles-partial-records ()
  (agentd-test--with-process
    (process-put process 'agentd-partial "")
    (agentd--process-filter process "{\"type\":\"session\",\"id\"")
    (should-not (agentd-test--session-known-p root))
    (agentd--process-filter process ":\"s1\"}\n")
    (should (agentd-test--session-known-p root))))

(ert-deftest agentd-process-filter-reports-malformed-records ()
  (agentd-test--with-process
    (let ((messages nil))
      (process-put process 'agentd-partial "")
      (cl-letf (((symbol-function 'message)
                 (lambda (format &rest args)
                   (push (apply #'format format args) messages))))
        (agentd--process-filter process "{\"type\":\"session\"\n"))
      (should (string-match-p "^agentd: protocol error: " (car messages))))))

(ert-deftest agentd-run-arguments-continue-a-known-session ()
  (let ((agentd--states (make-hash-table :test #'equal))
        (agentd--sessions (make-hash-table :test #'equal))
        (agentd--roots-version 0)
        (root (agentd--canonical temporary-file-directory)))
    (puthash root t agentd--sessions)
    (should (equal '("do" "--json" "--continue" "--" "do it")
                   (agentd--run-arguments root "do it")))))

(ert-deftest agentd-run-arguments-start-a-session-first ()
  (let ((agentd--states (make-hash-table :test #'equal))
        (agentd--sessions (make-hash-table :test #'equal))
        (agentd--roots-version 0)
        (root (agentd--canonical temporary-file-directory)))
    (should (equal '("do" "--json" "--" "plain")
                   (agentd--run-arguments root "plain")))))

(ert-deftest agentd-run-arguments-continue-behind-a-live-prompt ()
  (agentd-test--with-process
    ;; The daemon runs a directory's prompts in order, so the session of the
    ;; prompt in flight exists by the time this one starts.
    (should (equal '("do" "--json" "--continue" "--" "next")
                   (agentd--run-arguments root "next")))))

(ert-deftest agentd-start-run-pipes-context-on-standard-input ()
  (let* ((root (agentd--canonical temporary-file-directory))
         (agentd--states (make-hash-table :test #'equal))
         (agentd--sessions (make-hash-table :test #'equal))
         (agentd--roots-version 0)
         (agentd-control-program shell-file-name)
         (capture (make-temp-file "agentd-test-context")))
    (unwind-protect
        (progn
          (cl-letf (((symbol-function 'agentd--run-arguments)
                     (lambda (_root _prompt)
                       (list "-c"
                             (concat "cat > "
                                     (shell-quote-argument capture)
                                     "; printf '{\"type\":\"result\","
                                     "\"outcome\":\"complete\"}\\n'")))))
            (let ((started (agentd--start-run
                            root "explain"
                            "Region from a.el (line 1):\n\n(+ 1 2)")))
              (should started)
              (agentd-test--wait started)
              (should (equal "Region from a.el (line 1):\n\n(+ 1 2)"
                             (with-temp-buffer
                               (insert-file-contents capture)
                               (buffer-string)))))))
      (when (file-exists-p capture) (delete-file capture)))))

(ert-deftest agentd-start-run-closes-standard-input-and-reports-diagnostics ()
  (let* ((root (agentd--canonical temporary-file-directory))
         (agentd--states (make-hash-table :test #'equal))
         (agentd--sessions (make-hash-table :test #'equal))
         (agentd--roots-version 0)
         (agentd-control-program shell-file-name)
         (messages nil))
    (cl-letf (((symbol-function 'agentd--run-arguments)
               (lambda (_root _prompt)
                 (list "-c"
                       (concat "cat >/dev/null; printf diag >&2; "
                               "printf '{\"type\":\"result\",\"outcome\":\"complete\"}\\n'"))))
              ((symbol-function 'message)
               (lambda (format &rest args)
                 (push (apply #'format format args) messages))))
      (let ((started (agentd--start-run root "prompt")))
        (should (process-live-p started))
        (should (equal "running" (agentd--status root)))
        (agentd-test--wait started)
        (should (not (process-live-p started)))
        (should (null (agentd--status root)))
        (should (member "agentd: diag" messages))))))

(ert-deftest agentd-lock-file-makes-buffer-read-only-and-restores-it ()
  (agentd-test--with-process
    (let* ((file (expand-file-name "notes.txt" root))
           (buffer (find-file-noselect file)))
      (unwind-protect
          (progn
            (agentd--record process
                            (list (cons 'kind "tool_call")
                                  (cons 'tool_name "write")
                                  (cons 'arguments "{\"path\":\"notes.txt\"}")))
            (with-current-buffer buffer
              (should buffer-read-only)
              (should agentd--locked))
            (should (assoc buffer (process-get process 'agentd-locks)))
            (agentd--release-file-locks process)
            (with-current-buffer buffer
              (should-not buffer-read-only)
              (should-not agentd--locked))
            (should (null (process-get process 'agentd-locks))))
        (when (buffer-live-p buffer) (kill-buffer buffer))
        (when (file-exists-p file) (delete-file file))))))

(ert-deftest agentd-lock-file-skips-buffers-with-unsaved-changes ()
  (agentd-test--with-process
    (let* ((file (expand-file-name "notes.txt" root))
           (buffer (find-file-noselect file)))
      (unwind-protect
          (progn
            (with-current-buffer buffer
              (insert "unsaved draft\n"))
            (agentd--record process
                            (list (cons 'kind "tool_call")
                                  (cons 'tool_name "write")
                                  (cons 'arguments "{\"path\":\"notes.txt\"}")))
            (with-current-buffer buffer
              (should-not buffer-read-only)
              (should-not agentd--locked)
              (should (buffer-modified-p))
              (should (equal "unsaved draft\n" (buffer-string))))
            (should (null (process-get process 'agentd-locks))))
        (when (buffer-live-p buffer)
          (with-current-buffer buffer (set-buffer-modified-p nil))
          (kill-buffer buffer))
        (when (file-exists-p file) (delete-file file))))))

(ert-deftest agentd-do-submits-through-the-daemon-while-busy ()
  (agentd-test--with-process
    (let (submitted)
      (cl-letf (((symbol-function 'agentd--start-run)
                 (lambda (root prompt &optional context)
                   (push (list root prompt context) submitted))))
        (agentd-do "first prompt" root)
        (agentd-do "second\nprompt" root "context body"))
      (should (equal (list (list root "second\nprompt" "context body")
                           (list root "first prompt" nil))
                     submitted)))))

(ert-deftest agentd-do-rejects-an-empty-prompt ()
  (should-error (agentd-do "  \n" (agentd--canonical temporary-file-directory))
                :type 'user-error))

(ert-deftest agentd-shell-starts-a-comint-buffer-for-the-root ()
  (let* ((root (agentd--canonical temporary-file-directory))
         (name (format "*agentd shell: %s*" (abbreviate-file-name root)))
         (created nil)
         (displayed nil))
    (unwind-protect
        (progn
          (cl-letf (((symbol-function 'comint-check-proc) (lambda (&optional _) nil))
                    ((symbol-function 'make-comint-in-buffer)
                     (lambda (process-name buffer program &optional startfile &rest switches)
                       (setq created (list process-name buffer program startfile switches))
                       buffer))
                    ((symbol-function 'display-buffer)
                     (lambda (buffer &rest _) (setq displayed buffer))))
            (agentd-shell root))
          (let ((buffer (get-buffer name)))
            (should (buffer-live-p buffer))
            (should (equal (list (format "agentd:%s" root) buffer
                                 agentd-control-program nil '("shell"))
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

(ert-deftest agentd-shell-displays-a-live-buffer ()
  (let* ((root (agentd--canonical temporary-file-directory))
         (buffer (get-buffer-create
                  (format "*agentd shell: %s*" (abbreviate-file-name root))))
         (displayed nil))
    (unwind-protect
        (progn
          (cl-letf (((symbol-function 'comint-check-proc) (lambda (&optional _) t))
                    ((symbol-function 'make-comint-in-buffer)
                     (lambda (&rest _) (error "Started a second shell")))
                    ((symbol-function 'display-buffer)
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
                      "Region from notes.txt (lines 1-3, major mode: text-mode, unsaved changes), provided as context:")
                     context))
            (should (string-suffix-p "first\nsecond\nthird\n" context)))
          (save-excursion
            (goto-char (point-min))
            (should (string-match-p
                     (regexp-quote "Region from notes.txt (line 1, major mode: text-mode")
                     (agentd--region-context
                      (point-min) (line-end-position) root))))
          (save-restriction
            (goto-char (point-min))
            (forward-line 1)
            (narrow-to-region (point) (line-end-position))
            (should (string-match-p
                     (regexp-quote
                      "Region from notes.txt (line 2, major mode: text-mode, unsaved changes)")
                     (agentd--region-context (point-min) (point-max) root)))))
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
    (set-buffer-modified-p nil)
    (let ((context (agentd--region-context
                    (point-min) (point-max) temporary-file-directory)))
      (should (string-match-p
               (regexp-quote
                "Region from buffer scratch notes (line 1, major mode: fundamental-mode, no unsaved changes)")
               context))
      (should (string-suffix-p "(+ 1 2)" context)))))

(ert-deftest agentd-lighter-shows-status-and-lock ()
  (agentd-test--with-process
    (let ((agentd-mode t)
          (buffer (generate-new-buffer " *agentd-test-buffer*")))
      (unwind-protect
          (progn
            (with-current-buffer buffer
              (setq default-directory root)
              (should (equal " agentd:running" (agentd--lighter)))
              (let ((messages nil))
                (cl-letf (((symbol-function 'message)
                           (lambda (format &rest args)
                             (push (apply #'format format args) messages))))
                  (agentd--record process '((type . "queued") (ahead . 1)))))
              (should (equal " agentd:queued" (agentd--lighter)))
              (setq agentd--locked t)
              (should (equal " agentd:queued:locked" (agentd--lighter)))
              (should (eq 'warning
                          (get-text-property 0 'face (agentd--lighter)))))
            (with-temp-buffer
              (setq default-directory "/agentd-test-elsewhere/")
              (should (null (agentd--lighter)))))
        (kill-buffer buffer)))
    (let ((agentd-mode nil)
          (buffer (generate-new-buffer " *agentd-test-buffer*")))
      (unwind-protect
          (with-current-buffer buffer
            (setq default-directory root)
            (should (null (agentd--lighter))))
        (kill-buffer buffer)))))

(ert-deftest agentd-lighter-returns-the-stored-string ()
  (agentd-test--with-process
    (let ((agentd-mode t)
          (buffer (generate-new-buffer " *agentd-test-buffer*")))
      (unwind-protect
          (with-current-buffer buffer
            (setq default-directory root)
            ;; The lighter is built when the status changes, so drawing it
            ;; returns that very string and never rebuilds it.
            (let ((lighter (agentd--lighter)))
              (should (eq lighter (cdr (agentd--state root))))
              (should (string-match-p
                       (regexp-quote (format "agentd: running in %s" root))
                       (get-text-property 0 'help-echo lighter))))
            ;; Marking the process queued without refreshing the state leaves
            ;; the stored lighter alone; the lighter only looks it up.
            (process-put process 'agentd-queued t)
            (should (equal " agentd:running" (agentd--lighter)))
            (agentd--refresh-root root)
            (should (equal " agentd:queued" (agentd--lighter)))
            ;; Locked lighters are rebuilt on demand and never stored.
            (setq agentd--locked t)
            (should (equal " agentd:queued:locked" (agentd--lighter)))
            (should (equal " agentd:queued" (cdr (agentd--state root)))))
        (kill-buffer buffer)))))

(ert-deftest agentd-lighter-matches-project-subdirectories ()
  (agentd-test--with-process
    (let ((agentd-mode t)
          (sub (expand-file-name "sub/" root))
          (buffer (generate-new-buffer " *agentd-test-buffer*")))
      (make-directory sub t)
      (unwind-protect
          (with-current-buffer buffer
            (setq default-directory sub)
            (should (equal " agentd:running" (agentd--lighter))))
        (kill-buffer buffer)
        (delete-directory sub t)))))

(ert-deftest agentd-lighter-prefers-the-closest-root ()
  (agentd-test--with-process
    (let* ((inner (expand-file-name "inner/" root))
           (other (make-pipe-process :name "agentd-test-inner" :noquery t))
           (agentd-mode t)
           (buffer (generate-new-buffer " *agentd-test-buffer*")))
      (make-directory inner t)
      (unwind-protect
          (progn
            (process-put other 'agentd-root inner)
            (agentd-test--track-process other)
            (let ((messages nil))
              (cl-letf (((symbol-function 'message)
                         (lambda (format &rest args)
                           (push (apply #'format format args) messages))))
                (agentd--record other '((type . "queued") (ahead . 1)))))
            (with-current-buffer buffer
              (setq default-directory inner)
              (should (equal " agentd:queued" (agentd--lighter))))
            (with-temp-buffer
              (setq default-directory root)
              (should (equal " agentd:running" (agentd--lighter)))))
        (delete-process other)
        (kill-buffer buffer)
        (delete-directory inner t)))))

(ert-deftest agentd-lighter-reports-other-clients-runs ()
  (let ((root (agentd--canonical temporary-file-directory))
        (agentd--states (make-hash-table :test #'equal))
        (agentd-mode t)
        (buffer (generate-new-buffer " *agentd-test-buffer*")))
    (unwind-protect
        (with-current-buffer buffer
          (setq default-directory root)
          (cl-letf (((symbol-function 'call-process)
                     (lambda (&rest _)
                       (insert (format (concat "{\"daemon\":{\"root\":\"%s\"},"
                                              "\"runs\":[{\"state\":\"queued\"},"
                                              "{\"state\":\"running\"}]}\n")
                                       root))
                       0)))
            (should (equal " agentd:running" (agentd--lighter))))
          ;; No run in flight: no lighter, and a failed query is ignored.
          (cl-letf (((symbol-function 'call-process)
                     (lambda (&rest _)
                       (insert (format "{\"daemon\":{\"root\":\"%s\"},\"runs\":[]}\n"
                                       root))
                       0)))
            (should (null (agentd--lighter))))
          (cl-letf (((symbol-function 'call-process)
                     (lambda (&rest _) 1)))
            (should (null (agentd--lighter)))))
      (kill-buffer buffer))))

(ert-deftest agentd-buffer-root-caches-the-lookup-key ()
  (let* ((root (agentd--canonical temporary-file-directory))
         (inner (agentd--canonical (expand-file-name "inner/" root)))
         (agentd--states (make-hash-table :test #'equal))
         (agentd--roots-version 0)
         (calls 0)
         (original (symbol-function 'maphash))
         (buffer (generate-new-buffer " *agentd-test-buffer*")))
    (make-directory inner t)
    (unwind-protect
        (cl-letf (((symbol-function 'maphash)
                   (lambda (function table)
                     (setq calls (1+ calls))
                     (funcall original function table))))
          (with-current-buffer buffer
            (setq default-directory inner)
            ;; Without any known root the nil result is cached as well.
            (should (null (agentd--buffer-root)))
            (should (null (agentd--buffer-root)))
            (should (= calls 1))
            ;; Adding a root invalidates the cached key.
            (agentd--state root t)
            (should (equal root (agentd--buffer-root)))
            (should (= calls 2))
            (agentd--state inner t)
            (should (equal inner (agentd--buffer-root)))
            (should (= calls 3))
            (should (equal inner (agentd--buffer-root)))
            (should (= calls 3))
            ;; So does changing the buffer's directory.
            (setq default-directory root)
            (should (equal root (agentd--buffer-root)))
            (should (= calls 4))))
      (kill-buffer buffer)
      (delete-directory inner t))))

(provide 'agentd-test)
;;; agentd-test.el ends here
