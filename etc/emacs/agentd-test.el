;;; agentd-test.el --- Tests for the agentd Emacs client  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: AGPL-3.0-or-later

(require 'ert)
(require 'agentd)

(defmacro agentd-test--with-queue (&rest body)
  "Run BODY with a conversation and its empty transcript and queue buffers."
  (declare (indent 0) (debug t))
  `(let* ((root (file-name-as-directory temporary-file-directory))
          (transcript (generate-new-buffer " *agentd-test-transcript*"))
          (queue (generate-new-buffer " *agentd-test-queue*"))
          (conversation
           (agentd--make-conversation :root root :buffer transcript :queue-buffer queue))
          (agentd--queue-counter 0))
     (unwind-protect
         (progn
           (with-current-buffer transcript (agentd-transcript-mode))
           (with-current-buffer queue
             (agentd-queue-mode)
             (insert "* Pending prompts\n"))
           ,@body)
       (kill-buffer transcript)
       (kill-buffer queue))))

(ert-deftest agentd-queue-entry-id-reads-only-the-number ()
  (with-temp-buffer
    (agentd-queue-mode)
    (insert "* Pending prompts\n* Queue entry 42\nbody\n")
    (goto-char (point-min))
    (forward-line 1)
    (should (= 42 (agentd--queue-entry-id)))
    (forward-line 1)
    (should (= 42 (agentd--queue-entry-id)))))

(ert-deftest agentd-queue-follows-buffer-order-and-deletions ()
  (agentd-test--with-queue
    (agentd--enqueue conversation "first")
    (agentd--enqueue conversation "second")
    (agentd--enqueue conversation "third")
    (with-current-buffer queue
      (goto-char (point-min))
      (re-search-forward "^\\* Queue entry 2$")
      (goto-char (match-beginning 0))
      (call-interactively #'outline-move-subtree-up))
    (agentd--sync-queue conversation)
    (should (equal '(2 1 3) (agentd--conversation-pending conversation)))
    (should (equal "second" (agentd--take-next-queue-entry conversation)))
    (with-current-buffer queue
      (goto-char (point-min))
      (re-search-forward "^\\* Queue entry 3$")
      (agentd--delete-entry))
    (should (equal "first" (agentd--take-next-queue-entry conversation)))
    (should (null (agentd--take-next-queue-entry conversation)))
    (should (null (agentd--conversation-pending conversation)))))

(ert-deftest agentd-outline-level-counts-only-stars ()
  (with-temp-buffer
    (agentd-queue-mode)
    (insert "* Queue entry 1\nbody\n\n** Details\nmore\n")
    (goto-char (point-min))
    (looking-at outline-regexp)
    (should (= 1 (funcall outline-level)))
    (forward-line 3)
    (looking-at outline-regexp)
    (should (= 2 (funcall outline-level)))))

(ert-deftest agentd-json-lines-skips-blank-and-invalid-lines ()
  (should (equal '(((a . 1)) ((b . 2)))
                 (agentd--json-lines "{\"a\":1}\n\n  {\"b\":2}\n   \n")))
  (should (null (agentd--json-lines "")))
  (should (equal '(((a . 1)))
                 (agentd--json-lines "garbage\n{\"a\":1}\ngarbage\n"))))

(ert-deftest agentd-call-captures-standard-error ()
  (let ((default-directory temporary-file-directory))
    (pcase-let ((`(,status ,output ,error-text)
                 (agentd--call shell-file-name
                               (list "-c" "printf output; printf error >&2; exit 7")
                               default-directory)))
      (should (= 7 status))
      (should (equal "output" output))
      (should (equal "error" error-text)))))

(ert-deftest agentd-start-run-closes-standard-input ()
  (agentd-test--with-queue
    (let ((agentd-do-program shell-file-name)
          (agentd--conversations (make-hash-table :test #'equal))
          process)
      (cl-letf (((symbol-function 'agentd--run-arguments)
                 (lambda (_conversation _prompt)
                   (list "-c" "cat >/dev/null; printf '{\"type\":\"result\",\"outcome\":\"complete\"}\\n'"))))
        (agentd--start-run conversation "prompt")
        (setq process (agentd--conversation-process conversation))
        (should (process-live-p process))
        (let ((deadline (+ (float-time) 5)))
          (while (and (process-live-p process) (< (float-time) deadline))
            (accept-process-output nil 0.05)))
        (should (not (process-live-p process)))
        (should (null (agentd--conversation-process conversation)))))))

(ert-deftest agentd-commands-declare-their-modes ()
  (should (equal '(agentd-queue-mode)
                 (command-modes #'agentd-kill-entry)))
  (should (equal '(agentd-transcript-mode agentd-queue-mode)
                 (command-modes #'agentd-send-entry)))
  (should (null (command-modes #'agentd-do))))

(ert-deftest agentd-local-mode-shows-the-lighter-in-one-buffer ()
  (let* ((root (file-name-as-directory
                (file-truename temporary-file-directory)))
         (agentd-mode nil)
         (agentd--daemons nil)
         (buffer (generate-new-buffer " *agentd-test-lighter*")))
    (cl-letf (((symbol-function 'agentd--running-daemons)
               (lambda () (list root)))
              ((symbol-function 'agentd--recent-models)
               (lambda (_root) '("model-a" "model-b"))))
      (unwind-protect
          (progn
            (with-current-buffer buffer
              (setq default-directory temporary-file-directory)
              (agentd-local-mode 1)
              (should agentd-local-mode)
              (should (string-match-p "agentd:model-a,model-b"
                                      (agentd--lighter t))))
            (with-temp-buffer
              (setq default-directory temporary-file-directory)
              (should (null (agentd--lighter t)))))
        (with-current-buffer buffer
          (when agentd-local-mode (agentd-local-mode -1)))
        (kill-buffer buffer)
        (agentd--update-timer)))))

(ert-deftest agentd-do-resolves-a-project-root ()
  (let* ((root (file-name-as-directory (file-truename temporary-file-directory)))
         (nested (expand-file-name "agentd-test-nested/" root)))
    (make-directory nested t)
    (unwind-protect
        (cl-letf (((symbol-function 'agentd--project-root)
                   (lambda (&optional _directory) root))
                  ((symbol-function 'agentd--daemon-root)
                   (lambda (&optional _directory) nil)))
          (should (equal root (agentd--default-root nested))))
      (delete-directory nested t))))

(ert-deftest agentd-finds-agentctl-next-to-agentd-do ()
  (let* ((directory (make-temp-file "agentd-test-bin-" t))
         (do-program (expand-file-name "agentd_do.exe" directory))
         (sibling (expand-file-name "agentctl.exe" directory)))
    (unwind-protect
        (progn
          (with-temp-file do-program (insert "#!/bin/sh\n"))
          (set-file-modes do-program #o755)
          (cl-letf (((symbol-function 'file-executable-p)
                     (lambda (file)
                       (or (equal file sibling) (file-exists-p file)))))
            (let ((agentd-agentctl-program nil)
                  (agentd-do-program do-program))
              (should (equal sibling (agentd--find-agentctl))))
            (let ((agentd-agentctl-program "custom-agentctl")
                  (agentd-do-program do-program))
              (should (equal "custom-agentctl" (agentd--find-agentctl))))
            (let ((agentd-agentctl-program nil)
                  (agentd-do-program (expand-file-name "elsewhere/agentd-do" directory)))
              (should (equal "agentctl" (agentd--find-agentctl))))))
      (delete-directory directory t))))

(provide 'agentd-test)
;;; agentd-test.el ends here
