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
          (agentd--roots-version 0)
          (process (make-pipe-process :name "agentd-test-process" :noquery t)))
     (unwind-protect
         (progn
           (process-put process 'agentd-root root)
           (agentd--track process)
           ,@body)
       (delete-process process))))

(defun agentd-test--wait (process)
  "Wait for PROCESS to exit, or for five seconds."
  (let ((deadline (+ (float-time) 5)))
    (while (and (process-live-p process) (< (float-time) deadline))
      (accept-process-output nil 0.05))))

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

(ert-deftest agentd-record-keeps-the-outcome-and-error ()
  (agentd-test--with-process
    (agentd--record process '((type . "result") (outcome . "complete")))
    (should (equal "complete" (process-get process 'agentd-outcome)))
    (agentd--record process '((type . "result") (outcome . "error")
                              (error . "boom")))
    (should (equal "error" (process-get process 'agentd-outcome)))
    (should (equal "boom" (process-get process 'agentd-error)))))

(ert-deftest agentd-queued-record-reports-the-queue ()
  (agentd-test--with-process
    (let ((messages nil))
      (cl-letf (((symbol-function 'message)
                 (lambda (format &rest args)
                   (push (apply #'format format args) messages))))
        (agentd--record process '((type . "queued") (ahead . 2)))
        (agentd--record process '((type . "queued") (ahead . 1))))
      (should (equal '("agentd: queued (1 run ahead)" "agentd: queued (2 runs ahead)")
                     messages)))))

(ert-deftest agentd-process-filter-handles-partial-records ()
  (agentd-test--with-process
    (process-put process 'agentd-partial "")
    (agentd--process-filter process "{\"type\":\"result\",\"outcome\":\"comp")
    (should-not (process-get process 'agentd-outcome))
    (agentd--process-filter process "lete\"}\n")
    (should (equal "complete" (process-get process 'agentd-outcome)))))

(ert-deftest agentd-process-filter-reports-malformed-records ()
  (agentd-test--with-process
    (let ((messages nil))
      (process-put process 'agentd-partial "")
      (cl-letf (((symbol-function 'message)
                 (lambda (format &rest args)
                   (push (apply #'format format args) messages))))
        (agentd--process-filter process "{\"type\":\"session\"\n"))
      (should (string-match-p "^agentd: protocol error: " (car messages))))))

(ert-deftest agentd-run-arguments-always-continue ()
  (should (equal '("do" "--json" "--continue" "--" "do it")
                 (agentd--run-arguments "do it"))))

(ert-deftest agentd-start-run-pipes-context-on-standard-input ()
  (let* ((root (agentd--canonical temporary-file-directory))
         (agentd--states (make-hash-table :test #'equal))
         (agentd--roots-version 0)
         (agentd-control-program shell-file-name)
         (capture (make-temp-file "agentd-test-context")))
    (unwind-protect
        (progn
          (cl-letf (((symbol-function 'agentd--run-arguments)
                     (lambda (_prompt)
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
         (agentd--roots-version 0)
         (agentd-control-program shell-file-name)
         (messages nil))
    (cl-letf (((symbol-function 'agentd--run-arguments)
               (lambda (_prompt)
                 (list "-c"
                       (concat "cat >/dev/null; printf diag >&2; "
                               "printf '{\"type\":\"result\",\"outcome\":\"complete\"}\\n'"))))
              ((symbol-function 'message)
               (lambda (format &rest args)
                 (push (apply #'format format args) messages))))
      (let ((started (agentd--start-run root "prompt")))
        (should (process-live-p started))
        (should (memq started (car (agentd--state root))))
        (agentd-test--wait started)
        (should (not (process-live-p started)))
        (should (null (car (agentd--state root))))
        (should (member "agentd: diag" messages))))))

(ert-deftest agentd-lock-file-makes-buffer-read-only-and-restores-it ()
  (agentd-test--with-process
    (let* ((file (expand-file-name "notes.txt" root))
           (agentd-mode t)
           (buffer (find-file-noselect file)))
      (unwind-protect
          (progn
            (agentd--record process
                            (list (cons 'type "file_edit")
                                  (cons 'path file)))
            (with-current-buffer buffer
              (should buffer-read-only)
              (should (overlayp agentd--lock-overlay))
              (should (eq 'agentd-locked
                          (overlay-get agentd--lock-overlay 'face))))
            (should (assoc buffer (process-get process 'agentd-locks)))
            (agentd--release-file-locks process)
            (with-current-buffer buffer
              (should-not buffer-read-only)
              (should-not agentd--lock-overlay)
              (should (null (overlays-in (point-min) (point-max)))))
            (should (null (process-get process 'agentd-locks))))
        (when (buffer-live-p buffer) (kill-buffer buffer))
        (when (file-exists-p file) (delete-file file))))))

(ert-deftest agentd-lock-file-reloads-changes-preserving-position ()
  (agentd-test--with-process
    (let* ((file (expand-file-name "notes.txt" root))
           (agentd-mode t)
           (buffer (progn
                     (with-temp-file file (insert "one\ntwo\nthree\n"))
                     (find-file-noselect file))))
      (unwind-protect
          (progn
            (with-current-buffer buffer
              (goto-char (point-min))
              (forward-line 1)
              (forward-char 1))
            (agentd--record process
                            (list (cons 'type "file_edit")
                                  (cons 'path file)))
            (with-current-buffer buffer
              (should (= (point-min) (overlay-start agentd--lock-overlay)))
              (should (= (point-max) (overlay-end agentd--lock-overlay))))
            (with-temp-file file (insert "zero\none\ntwo\nthree\n"))
            (agentd--release-file-locks process)
            (with-current-buffer buffer
              (should (equal "zero\none\ntwo\nthree\n" (buffer-string)))
              (should (equal "two"
                             (buffer-substring (line-beginning-position)
                                               (line-end-position))))
              (should (= 1 (current-column)))
              (should-not buffer-read-only)
              (should-not agentd--lock-overlay)))
        (when (buffer-live-p buffer) (kill-buffer buffer))
        (when (file-exists-p file) (delete-file file))))))

(ert-deftest agentd-lock-file-skips-buffers-with-unsaved-changes ()
  (agentd-test--with-process
    (let* ((file (expand-file-name "notes.txt" root))
           (agentd-mode t)
           (buffer (find-file-noselect file)))
      (unwind-protect
          (progn
            (with-current-buffer buffer
              (insert "unsaved draft\n"))
            (agentd--record process
                            (list (cons 'type "file_edit")
                                  (cons 'path file)))
            (with-current-buffer buffer
              (should-not buffer-read-only)
              (should-not agentd--lock-overlay)
              (should (buffer-modified-p))
              (should (equal "unsaved draft\n" (buffer-string))))
            (should (null (process-get process 'agentd-locks))))
        (when (buffer-live-p buffer)
          (with-current-buffer buffer (set-buffer-modified-p nil))
          (kill-buffer buffer))
        (when (file-exists-p file) (delete-file file))))))

(ert-deftest agentd-lock-file-does-nothing-while-the-mode-is-off ()
  (agentd-test--with-process
    (let* ((file (expand-file-name "notes.txt" root))
           (agentd-mode nil)
           (buffer (find-file-noselect file)))
      (unwind-protect
          (progn
            (agentd--record process
                            (list (cons 'type "file_edit")
                                  (cons 'path file)))
            (with-current-buffer buffer
              (should-not buffer-read-only)
              (should-not agentd--lock-overlay))
            (should (null (process-get process 'agentd-locks))))
        (when (buffer-live-p buffer) (kill-buffer buffer))
        (when (file-exists-p file) (delete-file file))))))

(ert-deftest agentd-turning-the-mode-off-releases-its-locks ()
  (agentd-test--with-process
    (let* ((file (expand-file-name "notes.txt" root))
           (buffer (find-file-noselect file))
           (was (default-value 'agentd-mode)))
      (unwind-protect
          (progn
            (agentd-mode 1)
            (agentd--record process
                            (list (cons 'type "file_edit")
                                  (cons 'path file)))
            (with-current-buffer buffer
              (should buffer-read-only))
            (agentd-mode -1)
            (with-current-buffer buffer
              (should-not buffer-read-only)
              (should-not agentd--lock-overlay))
            ;; The prompt keeps the buffer on its lock list, so external
            ;; changes are still loaded when it finishes.
            (should (assoc buffer (process-get process 'agentd-locks)))
            (agentd--release-file-locks process))
        (set-default 'agentd-mode was)
        (when (buffer-live-p buffer) (kill-buffer buffer))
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
                    ((symbol-function 'pop-to-buffer)
                     (lambda (buffer &rest _) (setq displayed buffer))))
            (agentd-shell root))
          (let ((buffer (get-buffer name)))
            (should (buffer-live-p buffer))
            (should (equal (list (format "agentd:%s" root) buffer
                                 agentd-control-program nil '("shell"))
                           created))
            (should (eq displayed buffer))
            (with-current-buffer buffer
              (should (derived-mode-p 'agentd-shell-mode 'comint-mode))
              (should (equal root default-directory))
              (should (equal "^> " comint-prompt-regexp))
              (should (member "AGENTD_SHELL_RLWRAP=1" process-environment)))))
      (let ((buffer (get-buffer name)))
        (when (buffer-live-p buffer)
          (kill-buffer buffer))))))

(ert-deftest agentd-shell-highlights-annotations ()
  (with-temp-buffer
    (agentd-shell-mode)
    (insert "> prompt\n"
            "assistant text\n"
            "[bash] ls -la\n"
            "[read] agentd.el\n"
            "[task] t1: exited 0\n"
            "[compacted]\n"
            "[exit 7]\n"
            "\toutput line\n"
            "agentctl: queued (1 run ahead)\n"
            "agentctl: failed\n"
            "error: prompt failed\n")
    (font-lock-ensure)
    (cl-flet ((face-of (text &optional offset)
                (goto-char (point-min))
                (search-forward text)
                (get-text-property (+ (match-beginning 0) (or offset 0))
                                   'face)))
      (should (eq 'agentd-shell-annotation (face-of "[bash]")))
      (should-not (face-of "ls -la"))
      (should (eq 'agentd-shell-annotation (face-of "[read]")))
      (should (eq 'agentd-shell-warning (face-of "[task]")))
      (should (eq 'agentd-shell-detail (face-of "[compacted]")))
      (should (eq 'agentd-shell-warning (face-of "[exit 7]")))
      (should (eq 'agentd-shell-detail (face-of "\toutput line")))
      (should (eq 'agentd-shell-warning (face-of "agentctl: queued")))
      (should (eq 'agentd-shell-error (face-of "agentctl: failed")))
      (should (eq 'agentd-shell-error (face-of "error: prompt failed")))
      (should-not (face-of "assistant text"))
      (should (eq 'agentd-shell-prompt (face-of "> prompt"))))))

(ert-deftest agentd-shell-folds-output-below-prompts ()
  (with-temp-buffer
    (agentd-shell-mode)
    (insert "> first\nanswer\n> second\nmore\n")
    (goto-char (point-min))
    (should outline-minor-mode)
    (should (equal "^> " outline-regexp))
    (should (outline-on-heading-p))
    (should (eq (key-binding (kbd "TAB")) #'outline-cycle))
    (cl-flet ((visible-p (text)
                (save-excursion
                  (goto-char (point-min))
                  (search-forward text)
                  (not (eq (get-char-property (match-beginning 0) 'invisible)
                           'outline)))))
      (call-interactively #'outline-cycle)
      (should-not (visible-p "answer"))
      (should (visible-p "> second"))
      (should (visible-p "more"))
      (call-interactively #'outline-cycle)
      (should (visible-p "answer")))))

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

(ert-deftest agentd-lighter-asks-the-daemon-once-per-buffer-root ()
  (let ((parent (agentd--canonical (make-temp-file "agentd-test" t)))
        (agentd--states (make-hash-table :test #'equal))
        (agentd--roots-version 0)
        (agentd-mode t)
        (calls nil)
        (buffer (generate-new-buffer " *agentd-test-buffer*"))
        (other (generate-new-buffer " *agentd-test-buffer*")))
    (let ((root (expand-file-name "tree/" parent))
          (sub (expand-file-name "tree/sub/" parent))
          (outside (expand-file-name "elsewhere/" parent))
          (missing (expand-file-name "missing/" parent)))
      (dolist (directory (list root sub outside missing))
        (make-directory directory t))
      (unwind-protect
          (progn
            (with-current-buffer buffer
              (setq default-directory sub)
              (cl-letf (((symbol-function 'call-process)
                         (lambda (program _infile _destination _display &rest args)
                           (push (list program default-directory args) calls)
                           (insert (format (concat "{\"daemon\":{\"root\":\"%s\"},"
                                                  "\"activity\":\"running\"}\n")
                                           root))
                           0)))
                (should (equal " agentd:running" (agentd--lighter)))
                (should (equal (list agentd-control-program sub
                                     '("status" "--json"))
                               (car calls)))
                ;; The lighter is the string stored for the root: drawing it
                ;; again neither asks the daemon nor builds it anew.
                (let ((lighter (agentd--lighter)))
                  (should (eq lighter (cdr (agentd--state root))))
                  (should (string-match-p
                           (regexp-quote (format "agentd: running in %s" root))
                           (get-text-property 0 'help-echo lighter))))
                (should (= 1 (length calls)))
                (should-not (get-text-property 0 'face (agentd--lighter)))))
            (with-current-buffer other
              (setq default-directory outside)
              ;; A directory outside the known root asks its own daemon,
              ;; which answers without activity: it is up and idle.
              (cl-letf (((symbol-function 'call-process)
                         (lambda (&rest _)
                           (insert (format "{\"daemon\":{\"root\":\"%s\"}}\n"
                                           outside))
                           0)))
                (should (equal " agentd:idle" (agentd--lighter))))
              ;; No daemon answers here at all.
              (setq default-directory missing)
              (cl-letf (((symbol-function 'call-process)
                         (lambda (&rest _) 1)))
                (should (null (agentd--lighter))))))
        (kill-buffer buffer)
        (kill-buffer other)
        (delete-directory parent t)))))

(ert-deftest agentd-refresh-daemons-reports-other-clients ()
  (let ((root (agentd--canonical temporary-file-directory))
        (agentd--states (make-hash-table :test #'equal))
        (agentd--roots-version 0)
        (agentd-mode t)
        (activity "running")
        (exited nil)
        (calls 0)
        (buffer (generate-new-buffer " *agentd-test-buffer*")))
    (unwind-protect
        (with-current-buffer buffer
          (setq default-directory root)
          (cl-letf (((symbol-function 'call-process)
                     (lambda (&rest _)
                       (setq calls (1+ calls))
                       (if exited
                           1
                         (insert (if activity
                                   (format (concat "{\"daemon\":{\"root\":\"%s\"},"
                                                   "\"activity\":\"%s\"}\n")
                                           root activity)
                                 (format "{\"daemon\":{\"root\":\"%s\"}}\n"
                                         root)))
                         0))))
            (should (equal " agentd:running" (agentd--lighter)))
            (should (= 1 calls))
            ;; The daemon is asked while Emacs is idle, so a run another
            ;; client finishes clears the lighter.
            (setq activity "queued")
            (agentd--refresh-daemons)
            (should (= 2 calls))
            (should (equal " agentd:queued" (agentd--lighter)))
            ;; An idle daemon keeps its lighter; an exited one loses it.
            (setq activity nil)
            (agentd--refresh-daemons)
            (should (= 3 calls))
            (should (equal " agentd:idle" (agentd--lighter)))
            (setq exited t)
            (agentd--refresh-daemons)
            (should (= 4 calls))
            (should (null (agentd--lighter)))))
      (kill-buffer buffer))))

(ert-deftest agentd-refresh-daemons-keeps-this-clients-prompt-status ()
  (let ((root (agentd--canonical temporary-file-directory))
        (agentd--states (make-hash-table :test #'equal))
        (agentd--roots-version 0)
        (agentd-mode t)
        (process (make-pipe-process :name "agentd-test-process" :noquery t))
        (buffer (generate-new-buffer " *agentd-test-buffer*")))
    (unwind-protect
        (with-current-buffer buffer
          (setq default-directory root)
          (process-put process 'agentd-root root)
          (agentd--track process)
          (agentd--set-activity root "queued")
          (cl-letf (((symbol-function 'call-process)
                     (lambda (&rest _)
                       (error "refresh asked a busy root"))))
            (agentd--refresh-daemons))
          (should (equal " agentd:queued" (agentd--lighter))))
      (delete-process process)
      (kill-buffer buffer))))

(ert-deftest agentd-lighter-updates-from-records-without-asking-the-daemon ()
  (agentd-test--with-process
    (let ((sub (expand-file-name "sub/" root))
          (agentd-mode t)
          (buffer (generate-new-buffer " *agentd-test-buffer*")))
      (make-directory sub t)
      (unwind-protect
          (with-current-buffer buffer
            (setq default-directory sub)
            (cl-letf (((symbol-function 'call-process)
                       (lambda (&rest _)
                         (error "the lighter asked the daemon"))))
              (should (equal " agentd:running" (agentd--lighter)))
              (agentd--record process '((type . "queued") (ahead . 2)))
              (should (equal " agentd:queued" (agentd--lighter)))
              (agentd--record process '((type . "session")))
              (should (equal " agentd:running" (agentd--lighter)))
              (agentd--untrack process)
              (should (equal " agentd:idle" (agentd--lighter)))))
        (kill-buffer buffer)
        (delete-directory sub t)))))

(ert-deftest agentd-lighter-rediscovers-a-daemon-started-later ()
  (let ((root (agentd--canonical temporary-file-directory))
        (agentd--states (make-hash-table :test #'equal))
        (agentd--roots-version 0)
        (agentd--rediscover-interval 0)
        (agentd-mode t)
        (available nil)
        (buffer (generate-new-buffer " *agentd-test-buffer*")))
    (unwind-protect
        (with-current-buffer buffer
          (setq default-directory root)
          (cl-letf (((symbol-function 'call-process)
                     (lambda (&rest _)
                       (if available
                           (progn
                             (insert (format (concat "{\"daemon\":{\"root\":\"%s\"},"
                                                     "\"activity\":\"running\"}\n")
                                             root))
                             0)
                         1))))
            (should (null (agentd--lighter)))
            (setq available t)
            (agentd--refresh-daemons)
            (should (equal " agentd:running" (agentd--lighter)))))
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
        (cl-letf (((symbol-function 'call-process) (lambda (&rest _) 1))
                  ((symbol-function 'maphash)
                   (lambda (function table)
                     (when (eq table agentd--states)
                       (setq calls (1+ calls)))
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
