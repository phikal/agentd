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
           (with-current-buffer transcript (agentd-mode))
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

(provide 'agentd-test)
;;; agentd-test.el ends here
