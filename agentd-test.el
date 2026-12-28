;;; agentd-test.el --- Tests for the agentd Emacs client  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: AGPL-3.0-or-later

(require 'ert)
(require 'agentd)

(defmacro agentd-test--with-conversation (&rest body)
  "Run BODY with a conversation and its fresh transcript and queue buffers.
BODY can refer to `root', `conversation', `transcript', and `queue'."
  (declare (indent 0) (debug t))
  `(let* ((root (agentd--canonical temporary-file-directory))
          (conversation (agentd--make-conversation :root root))
          (transcript (agentd--make-transcript-buffer conversation))
          (queue (agentd--make-queue-buffer conversation)))
     (setf (agentd--conversation-buffer conversation) transcript
           (agentd--conversation-queue-buffer conversation) queue)
     ;; Keep tests independent of an installed pandoc or cmark.
     (unwind-protect
         (progn ,@body)
       (dolist (buffer (list transcript queue))
         (when (buffer-live-p buffer) (kill-buffer buffer))))))

(defun agentd-test--goto-queue-entry (prompt)
  "Move point to the queue entry containing PROMPT in the current buffer."
  (goto-char (point-min))
  (unless (search-forward prompt nil t)
    (error "No queue entry containing %S" prompt))
  (beginning-of-line))

(defun agentd-test--log-string ()
  "Return the transcript log text, excluding the read-only input prompt."
  (buffer-substring-no-properties
   (point-min) (or (marker-position agentd--prompt-start-marker) (point-max))))

(ert-deftest agentd-canonical-directory-has-trailing-slash ()
  (let ((root (agentd--canonical temporary-file-directory)))
    (should (string-suffix-p "/" root))
    (should (equal root (agentd--canonical (concat root "sub/../"))))))

(ert-deftest agentd-agentctl-inserts-json-and-reads-records ()
  (let* ((seen nil)
         (records nil))
    (cl-letf (((symbol-function 'process-file)
               (lambda (program _infile destination _display &rest arguments)
                 (setq seen (cons program arguments))
                 (with-current-buffer (car destination)
                   (insert "{\"id\":\"openai\"}\n\n  {\"id\":\"anthropic\"}\n"))
                 0)))
      (agentd--agentctl '("providers") temporary-file-directory
                        (lambda (record) (push record records)))
      (should (equal "agentctl" (car seen)))
      (should (equal '("providers" "--json") (cdr seen)))
      (should (equal '(((id . "openai")) ((id . "anthropic")))
                     (nreverse records))))))

(ert-deftest agentd-agentctl-signals-on-failure ()
  (cl-letf (((symbol-function 'process-file)
             (lambda (_program _infile destination _display &rest _arguments)
               (with-temp-file (nth 1 destination) (insert "no daemon\n"))
               1)))
    (let ((err (should-error (agentd--agentctl '("list") temporary-file-directory
                                               #'ignore))))
      (should (equal "agentctl list (status 1): no daemon"
                     (error-message-string err))))))

(ert-deftest agentd-read-daemon-defaults-to-owning-daemon ()
  (let* ((root (directory-file-name (agentd--canonical temporary-file-directory)))
         (child (expand-file-name "sub" root))
         (prompted nil))
    (cl-letf (((symbol-function 'agentd--agentctl)
               (lambda (_arguments _directory function)
                 (funcall function `((id . "parent") (root . ,root) (pid . 10)))
                 (funcall function `((id . "child") (root . ,child) (pid . 11)))))
              ((symbol-function 'completing-read)
               (lambda (_prompt candidates _predicate _require-match
                                _initial _history default)
                 (setq prompted (list candidates default))
                 default)))
      (should (equal child (agentd--read-daemon (concat child "/"))))
      (should (equal (list root child) (car prompted)))
      (should (equal child (cadr prompted))))))

(ert-deftest agentd-stop-stops-the-selected-daemon ()
  (let* ((root (directory-file-name (agentd--canonical temporary-file-directory)))
         (requested nil)
         (messages nil))
    (cl-letf (((symbol-function 'agentd--read-daemon) (lambda (&rest _) root))
              ((symbol-function 'message)
               (lambda (format &rest arguments)
                 (push (apply #'format format arguments) messages)))
              ((symbol-function 'agentd--agentctl)
               (lambda (arguments directory function)
                 (setq requested (list arguments directory))
                 (funcall function `((action . "stop") (root . ,root)
                                     (stopped . t))))))
      (agentd-stop root))
    (should (equal (list (list "stop" (concat root "/")) (concat root "/"))
                   requested))
    (should (equal (list (format "agentd: stopped daemon in %s" root))
                   messages))))

(ert-deftest agentd-record-renders-records-and-tracks-selection ()
  (agentd-test--with-conversation
    (agentd--record conversation '((type . "session") (id . "s1")
                                   (provider . "openai") (model . "gpt")
                                   (effort . "high")))
    (should (equal "s1" (agentd--conversation-session conversation)))
    (should (equal "openai" (agentd--conversation-provider conversation)))
    (should (equal "gpt" (agentd--conversation-model conversation)))
    (should (equal "high" (agentd--conversation-effort conversation)))
    (agentd--record conversation '((type . "result") (outcome . "complete")
                                   (run_id . "abcdef123456")
                                   (session_id . "s2")
                                   (provider . "anthropic") (model . "claude")))
    (should (equal "abcdef123456" (agentd--conversation-run-id conversation)))
    (should (equal "s2" (agentd--conversation-session conversation)))
    (should (equal "anthropic" (agentd--conversation-provider conversation)))
    (should (equal "claude" (agentd--conversation-model conversation)))
    (with-current-buffer transcript
      (should (equal "" (agentd-test--log-string))))
    (agentd--record conversation '((type . "result") (outcome . "error")
                                   (error . "boom")))
    (with-current-buffer transcript
      (should (equal "error: boom\n" (agentd-test--log-string))))))

(ert-deftest agentd-record-renders-items-like-agentctl-shell ()
  (agentd-test--with-conversation
    (agentd--record conversation '((kind . "user") (text . "hello")))
    (agentd--record conversation '((kind . "user") (origin . "task_note")
                                   (text . "t1: exited 0\nline one\nline two")))
    (agentd--record conversation '((kind . "user") (origin . "compact_seed")
                                   (text . "summary")))
    (agentd--record conversation '((kind . "user") (origin . "continuation")
                                   (text . "ignored")))
    (agentd--record conversation '((kind . "assistant") (text . "hi there")))
    (agentd--record conversation '((kind . "tool_call") (call_id . "c1")
                                   (tool_name . "bash")
                                   (arguments . "{\"command\":\"ls -la\"}")))
    (agentd--record conversation '((kind . "tool_result") (call_id . "c1")
                                   (output . "file.txt\n")))
    (agentd--record conversation '((kind . "reasoning") (reasoning_text . "thinking")))
    (agentd--record conversation '((kind . "turn_boundary")))
    (with-current-buffer transcript
      (should (equal (concat "> hello\n"
                             "[task] t1: exited 0\n"
                             "\tline one\n\tline two\n"
                             "[compacted]\n"
                             "hi there\n"
                             "[bash] ls -la\n"
                             "\tfile.txt\n")
                     (agentd-test--log-string)))
      (goto-char (point-min))
      (should (eq 'agentd-user (get-text-property (point) 'face)))
      (search-forward "hi there")
      (should (eq 'agentd-assistant (get-text-property (match-beginning 0) 'face)))
      (search-forward "[bash]")
      (should (eq 'agentd-tool-call (get-text-property (match-beginning 0) 'face)))
      (search-forward "\tfile.txt")
      (should (eq 'agentd-tool-output (get-text-property (match-beginning 0) 'face)))
      (should-not (string-match-p "thinking" (buffer-string))))))

(ert-deftest agentd-assistant-fills-plain-text ()
  (agentd-test--with-conversation
    (with-current-buffer transcript
      (setq fill-column 32))
    (agentd--record conversation
                     '((kind . "assistant")
                       (text . "This is a long sentence that should wrap beyond the configured fill column.\n\n- This is a long list item that should wrap nicely and keep its bullet indentation on continuation lines.\n\n```elisp\n(defun foo () (message \"this line is deliberately longer than the fill column\"))\n```\n")))
    (with-current-buffer transcript
      (let ((log (agentd-test--log-string)))
        (should (equal (concat "This is a long sentence that\n"
                               "should wrap beyond the\n"
                               "configured fill column.\n"
                               "\n"
                               "- This is a long list item that\n"
                               "  should wrap nicely and keep\n"
                               "  its bullet indentation on\n"
                               "  continuation lines.\n"
                               "\n"
                               "```elisp\n"
                               "(defun foo () (message \"this line is deliberately longer than the fill column\"))\n"
                               "```\n")
                       log))
        (goto-char (point-min))
        (should (eq 'agentd-assistant (get-text-property (point) 'face)))))))

(ert-deftest agentd-process-filter-renders-partial-lines ()
  (agentd-test--with-conversation
    (let ((process (make-pipe-process :name "agentd-test-filter" :noquery t))
          (work (generate-new-buffer " *agentd-test-json*")))
      (unwind-protect
          (progn
            (process-put process 'agentd-conversation conversation)
            (process-put process 'agentd-buffer work)
            (agentd--process-filter process "{\"kind\":\"assistant\",\"te")
            (with-current-buffer transcript
              (should (equal "" (agentd-test--log-string))))
            (agentd--process-filter process "xt\":\"hello\"}\n\n{\"kind\":\"assistant\"")
            (with-current-buffer transcript
              (should (equal "hello\n" (agentd-test--log-string))))
            (agentd--process-filter process ",\"text\":\"again\"}\n")
            (with-current-buffer transcript
              (should (equal "hello\nagain\n" (agentd-test--log-string)))))
        (delete-process process)
        (when (buffer-live-p work) (kill-buffer work))))))

(ert-deftest agentd-flush-partial-reports-protocol-error ()
  (agentd-test--with-conversation
    (let ((process (make-pipe-process :name "agentd-test-flush" :noquery t))
          (work (generate-new-buffer " *agentd-test-json*")))
      (unwind-protect
          (progn
            (process-put process 'agentd-conversation conversation)
            (process-put process 'agentd-buffer work)
            (agentd--process-filter process "{\"kind\":\"assistant\"")
            (agentd--flush-partial process)
            (with-current-buffer transcript
              (should (string-match-p "^protocol error: " (agentd-test--log-string)))))
        (delete-process process)
        (when (buffer-live-p work) (kill-buffer work))))))

(ert-deftest agentd-transcript-folds-tool-output-with-outline ()
  (agentd-test--with-conversation
    (agentd--record conversation '((kind . "user") (text . "hello")))
    (agentd--record conversation '((kind . "tool_call") (call_id . "c1")
                                   (tool_name . "bash")
                                   (arguments . "{\"command\":\"ls\"}")))
    (agentd--record conversation '((kind . "tool_result") (call_id . "c1")
                                   (output . "a\nb\n")))
    (agentd--record conversation '((kind . "assistant") (text . "after")))
    (with-current-buffer transcript
      (should outline-minor-mode)
      (should (equal agentd--outline-regexp outline-regexp))
      (should (eq (key-binding (kbd "TAB")) #'outline-cycle))
      (goto-char (point-min))
      (search-forward "[bash]")
      (beginning-of-line)
      (should (outline-on-heading-p))
      ;; The tool output arrives already folded behind its tool call.
      (let ((overlay (cl-find-if (lambda (o)
                                   (eq (overlay-get o 'invisible) 'outline))
                                 (overlays-in (point-min) (point-max)))))
        (should overlay)
        (let ((hidden (buffer-substring-no-properties
                       (overlay-start overlay) (overlay-end overlay))))
          (should (string-match-p "\ta\n\tb" hidden))
          (should-not (string-match-p "after" hidden))))
      ;; `outline-cycle' expands it.
      (call-interactively #'outline-cycle)
      (should-not (cl-some (lambda (o)
                             (eq (overlay-get o 'invisible) 'outline))
                           (overlays-in (point-min) (point-max))))
      ;; and a second cycle folds it back, still leaving the model prose below
      ;; visible.
      (call-interactively #'outline-cycle)
      (let ((overlay (cl-find-if (lambda (o)
                                   (eq (overlay-get o 'invisible) 'outline))
                                 (overlays-in (point-min) (point-max)))))
        (should overlay)
        (let ((hidden (buffer-substring-no-properties
                       (overlay-start overlay) (overlay-end overlay))))
          (should (string-match-p "\ta\n\tb" hidden))
          (should-not (string-match-p "after" hidden))))
      (goto-char (point-min))
      (search-forward "> hello")
      (beginning-of-line)
      (should (outline-on-heading-p))
      (goto-char (point-min))
      (search-forward "\ta")
      (should-not (outline-on-heading-p))
      (goto-char (point-min))
      (search-forward "after")
      (beginning-of-line)
      (should-not (outline-on-heading-p)))))

(ert-deftest agentd-transcript-folds-tool-output-automatically ()
  (agentd-test--with-conversation
    (agentd--record conversation '((kind . "tool_call") (call_id . "c1")
                                   (tool_name . "bash")
                                   (arguments . "{\"command\":\"ls\"}")))
    (agentd--record conversation '((kind . "tool_result") (call_id . "c1")
                                   (output . "a\nb\n")))
    (agentd--record conversation '((kind . "assistant") (text . "done")))
    (with-current-buffer transcript
      ;; The tool call heading and following prose stay visible...
      (goto-char (point-min))
      (search-forward "[bash]")
      (should (outline-on-heading-p))
      (search-forward "done")
      (should-not (eq (get-char-property (match-beginning 0) 'invisible)
                      'outline))
      ;; ...while the indented tool output is hidden behind the heading.
      ;; Its trailing newline stays visible so the next log line does not
      ;; run together with the heading.
      (goto-char (point-min))
      (search-forward "\ta")
      (should (eq (get-char-property (match-beginning 0) 'invisible)
                  'outline))
      (search-forward "\tb")
      (should (eq (get-char-property (match-beginning 0) 'invisible)
                  'outline))
      (should-not (eq (get-char-property (point) 'invisible) 'outline)))))

(ert-deftest agentd-tool-output-mode-toggles-all-tool-output ()
  (agentd-test--with-conversation
    (agentd--record conversation '((kind . "tool_call") (call_id . "c1")
                                   (tool_name . "bash")
                                   (arguments . "{\"command\":\"ls\"}")))
    (agentd--record conversation '((kind . "tool_result") (call_id . "c1")
                                   (output . "a\n")))
    (agentd--record conversation '((kind . "tool_call") (call_id . "c2")
                                   (tool_name . "bash")
                                   (arguments . "{\"command\":\"pwd\"}")))
    (agentd--record conversation '((kind . "tool_result") (call_id . "c2")
                                   (output . "b\n")))
    (agentd--record conversation '((kind . "assistant") (text . "after")))
    (with-current-buffer transcript
      (cl-flet ((hidden-p ()
                  (cl-some (lambda (o)
                             (eq (overlay-get o 'invisible) 'outline))
                           (overlays-in (point-min) (point-max)))))
        (should agentd-tool-output-mode)
        (should (eq (key-binding (kbd "C-c C-o"))
                    #'agentd-tool-output-mode))
        (should (hidden-p))
        (call-interactively #'agentd-tool-output-mode)
        (should-not agentd-tool-output-mode)
        (should-not (hidden-p))
        (goto-char (point-min))
        (search-forward "\ta")
        (should-not (eq (get-char-property (match-beginning 0) 'invisible)
                        'outline))
        (search-forward "after")
        (should-not (eq (get-char-property (match-beginning 0) 'invisible)
                        'outline))
        (call-interactively #'agentd-tool-output-mode)
        (should agentd-tool-output-mode)
        (should (hidden-p))))))

(ert-deftest agentd-tool-output-mode-off-keeps-arriving-output-visible ()
  (agentd-test--with-conversation
    (with-current-buffer transcript
      (agentd-tool-output-mode -1))
    (agentd--record conversation '((kind . "tool_call") (call_id . "c1")
                                   (tool_name . "bash")
                                   (arguments . "{\"command\":\"ls\"}")))
    (agentd--record conversation '((kind . "tool_result") (call_id . "c1")
                                   (output . "a\n")))
    (with-current-buffer transcript
      (should-not agentd-tool-output-mode)
      (should-not (cl-some (lambda (o)
                             (eq (overlay-get o 'invisible) 'outline))
                           (overlays-in (point-min) (point-max)))))))

(ert-deftest agentd-fold-tool-output-custom-chooses-initial-mode ()
  (let* ((root (agentd--canonical temporary-file-directory))
         (agentd-fold-tool-output nil)
         (conversation (agentd--make-conversation :root root))
         (transcript (agentd--make-transcript-buffer conversation)))
    (unwind-protect
        (with-current-buffer transcript
          (should-not agentd-tool-output-mode))
      (when (buffer-live-p transcript) (kill-buffer transcript)))))

(ert-deftest agentd-transcript-fold-keeps-newline-before-next-log-line ()
  (agentd-test--with-conversation
    (agentd--record conversation '((kind . "tool_call") (call_id . "c1")
                                   (tool_name . "bash")
                                   (arguments . "{\"command\":\"ls\"}")))
    (agentd--record conversation '((kind . "tool_result") (call_id . "c1")
                                   (output . "a\nb\n")))
    (agentd--record conversation '((kind . "tool_call") (call_id . "c2")
                                   (tool_name . "bash")
                                   (arguments . "{\"command\":\"pwd\"}")))
    (with-current-buffer transcript
      ;; Folding hides only the indented body, leaving a visible newline
      ;; before the next log line so tool calls stay on separate lines.
      (goto-char (point-min))
      (search-forward "[bash]")
      (should (eq 'agentd-tool-call (get-text-property (match-beginning 0) 'face)))
      (search-forward "[bash] pwd")
      (should-not (eq (get-char-property (match-beginning 0) 'invisible)
                      'outline))
      (should-not (eq (get-char-property (1- (match-beginning 0)) 'invisible)
                      'outline)))))

(ert-deftest agentd-transcript-outline-headings-and-navigation ()
  (agentd-test--with-conversation
    (agentd--record conversation '((kind . "user") (text . "hello")))
    (agentd--record conversation '((kind . "assistant") (text . "line one\nline two")))
    (agentd--record conversation '((kind . "tool_call") (call_id . "c1")
                                   (tool_name . "bash")
                                   (arguments . "{\"command\":\"ls\"}")))
    (agentd--record conversation '((kind . "tool_result") (call_id . "c1")
                                   (output . "a\n")))
    (with-current-buffer transcript
      ;; Multi-line model prose is body, not a run of headings.
      (goto-char (point-min))
      (search-forward "line one")
      (beginning-of-line)
      (should-not (outline-on-heading-p))
      (search-forward "line two")
      (beginning-of-line)
      (should-not (outline-on-heading-p))
      ;; Heading navigation skips the prose between headings.
      (goto-char (point-min))
      (outline-next-visible-heading 1)
      (should (looking-at-p "\\[bash\\]"))
      (outline-previous-visible-heading 1)
      (should (looking-at-p "> hello")))))

(ert-deftest agentd-transcript-is-editable-and-submits-prompt ()
  (agentd-test--with-conversation
    (agentd--record conversation '((kind . "user") (text . "hello")))
    (with-current-buffer transcript
      (should-not buffer-read-only)
      ;; Plain letters are not shadowed in the transcript, so a prompt can
      ;; be typed freely at the end of the buffer.
      (goto-char (point-max))
      (should (eq (key-binding (kbd "n")) #'self-insert-command))
      ;; Composing a prompt at the end and pressing RET submits and clears it.
      (insert "do the thing")
      (let ((submitted nil))
        (cl-letf (((symbol-function 'agentd--submit-or-edit)
                   (lambda (_conversation prompt) (setq submitted prompt))))
          (call-interactively #'agentd-transcript-send))
        (should (equal "do the thing" submitted)))
      (should (equal "" (buffer-substring-no-properties
                         agentd--prompt-marker (point-max)))))))

(ert-deftest agentd-transcript-keeps-prompt-at-end ()
  (agentd-test--with-conversation
    (with-current-buffer transcript
      (goto-char (point-max))
      (insert "pending prompt"))
    (agentd--record conversation '((kind . "assistant") (text . "new log")))
    (with-current-buffer transcript
      (should (equal "new log\n> pending prompt" (buffer-string)))
      (should (equal "pending prompt"
                     (buffer-substring-no-properties
                      agentd--prompt-marker (point-max)))))))

(ert-deftest agentd-transcript-prompt-is-read-only-and-faced ()
  (agentd-test--with-conversation
    (agentd--record conversation '((kind . "assistant") (text . "hi")))
    (with-current-buffer transcript
      ;; The read-only "> " prompt sits between the two prompt markers and
      ;; carries its own face and field so text typed after it is unadorned.
      (should (equal "> " (buffer-substring-no-properties
                           agentd--prompt-start-marker agentd--prompt-marker)))
      (should (eq 'agentd-prompt
                  (get-text-property agentd--prompt-start-marker 'face)))
      (should (eq 'agentd-prompt
                  (get-text-property agentd--prompt-start-marker 'field)))
      (should (get-text-property agentd--prompt-start-marker 'read-only))
      (should (get-text-property agentd--prompt-start-marker 'rear-nonsticky)))))

(ert-deftest agentd-transcript-typed-prompt-inherits-no-face ()
  (agentd-test--with-conversation
    (agentd--record conversation '((kind . "assistant") (text . "hi")))
    (with-current-buffer transcript
      (goto-char (point-max))
      (insert "typed")
      ;; The prompt is read-only, but text typed after it is editable and
      ;; does not inherit the prompt's face or the preceding log's face.
      (should (equal "typed" (buffer-substring-no-properties
                              agentd--prompt-marker (point-max))))
      (should-not (get-text-property agentd--prompt-marker 'face))
      (should-not (get-text-property agentd--prompt-marker 'read-only)))))

(ert-deftest agentd-transcript-mode-ignores-text-mode-hooks ()
  (let (ran)
    (let ((text-mode-hook
           (list (lambda ()
                   (setq ran t)
                   (auto-fill-mode 1)
                   (font-lock-mode 1)))))
      (agentd-test--with-conversation
        (should-not ran)
        (with-current-buffer transcript
          (should-not (derived-mode-p 'text-mode))
          (should-not auto-fill-function)
          (should-not font-lock-mode)
          (agentd--record conversation '((kind . "assistant") (text . "hi")))
          (goto-char (point-min))
          (should (eq 'agentd-assistant (get-text-property (point) 'face))))))))

(ert-deftest agentd-transcript-send-focuses-prompt-from-log ()
  (agentd-test--with-conversation
    (agentd--record conversation '((kind . "user") (text . "hello")))
    (with-current-buffer transcript
      (goto-char (point-min))
      (call-interactively #'agentd-transcript-send)
      (should (= (point-max) (point))))))

(ert-deftest agentd-run-arguments-build-the-command-line ()
  (let ((conversation (agentd--make-conversation
                       :root "/tmp/" :session "s1"
                       :selected-provider "openai" :selected-effort "high")))
    (should (equal '("do" "--json" "--resume" "s1" "--provider" "openai"
                     "--effort" "high" "--" "do it")
                   (agentd--run-arguments conversation "do it")))
    (setf (agentd--conversation-session conversation) ""
          (agentd--conversation-selected-provider conversation) nil
          (agentd--conversation-selected-effort conversation) nil)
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
              (with-current-buffer transcript
                (should (equal (concat "> explain\n\n"
                                       "Region from a.el (line 1):\n\n(+ 1 2)\n")
                               (agentd-test--log-string))))))
        (when (file-exists-p capture) (delete-file capture))))))

(ert-deftest agentd-start-run-closes-standard-input-and-reports-diagnostics ()
  (agentd-test--with-conversation
    (let ((agentd-do-program shell-file-name)
          process)
      (cl-letf (((symbol-function 'agentd--run-arguments)
                 (lambda (_conversation _prompt)
                   (list "-c"
                         (concat "cat >/dev/null; printf diag >&2; "
                                 "printf '{\"type\":\"result\",\"outcome\":\"complete\"}\\n'")))))
        (agentd--start-run conversation "prompt")
        (setq process (agentd--conversation-process conversation))
        (should (process-live-p process))
        (let ((deadline (+ (float-time) 5)))
          (while (and (process-live-p process) (< (float-time) deadline))
            (accept-process-output nil 0.05)))
        (should (not (process-live-p process)))
        (should (null (agentd--conversation-process conversation)))
        (with-current-buffer transcript
          (should (equal "> prompt\ndiag\n"
                         (agentd-test--log-string))))))))

(ert-deftest agentd-start-run-renders-prompt-before-daemon-echo ()
  (agentd-test--with-conversation
    (let ((process (make-pipe-process :name "agentd-test-run" :noquery t)))
      (unwind-protect
          (cl-letf (((symbol-function 'agentd--start-process)
                     (lambda (&rest _arguments) process)))
            (agentd--start-run conversation "do the thing")
            (with-current-buffer transcript
              (should (equal "> do the thing\n" (agentd-test--log-string)))
              ;; The daemon's matching user record is not rendered twice.
              (agentd--record conversation
                              '((kind . "user") (text . "do the thing")))
              (should (equal "> do the thing\n" (agentd-test--log-string)))
              ;; Later user records still render.
              (agentd--record conversation
                              '((kind . "user") (text . "a later note")))
              (should (equal "> do the thing\n> a later note\n"
                             (agentd-test--log-string)))))
        (setf (agentd--conversation-process conversation) nil)
        (delete-process process)))))

(ert-deftest agentd-start-run-clears-local-prompt-when-run-ends ()
  (agentd-test--with-conversation
    (let ((process (make-pipe-process :name "agentd-test-run" :noquery t)))
      (unwind-protect
          (cl-letf (((symbol-function 'agentd--start-process)
                     (lambda (&rest _arguments) process)))
            (agentd--start-run conversation "lost prompt")
            (agentd--record conversation
                            '((type . "result") (outcome . "error")
                              (error . "boom")))
            (with-current-buffer transcript
              (should (equal "> lost prompt\nerror: boom\n"
                             (agentd-test--log-string)))
              ;; A later user record with the same text is no longer
              ;; mistaken for the daemon's echo.
              (agentd--record conversation
                              '((kind . "user") (text . "lost prompt")))
              (should (equal "> lost prompt\nerror: boom\n> lost prompt\n"
                             (agentd-test--log-string)))))
        (setf (agentd--conversation-process conversation) nil)
        (delete-process process)))))

(ert-deftest agentd-transcript-send-moves-prompt-into-log-at-once ()
  (agentd-test--with-conversation
    (let ((process (make-pipe-process :name "agentd-test-run" :noquery t)))
      (unwind-protect
          (cl-letf (((symbol-function 'agentd--start-process)
                     (lambda (&rest _arguments) process)))
            (with-current-buffer transcript
              (goto-char (point-max))
              (insert "typed prompt")
              (call-interactively #'agentd-transcript-send)
              (should (equal "> typed prompt\n" (agentd-test--log-string)))
              (should (equal "" (buffer-substring-no-properties
                                 agentd--prompt-marker (point-max))))))
        (setf (agentd--conversation-process conversation) nil)
        (delete-process process)))))

(ert-deftest agentd-transcript-shows-pending-queue ()
  (agentd-test--with-conversation
    (let ((agentd--history nil)
          (process (make-pipe-process :name "agentd-test-busy" :noquery t)))
      (unwind-protect
          (progn
            (setf (agentd--conversation-process conversation) process)
            (agentd--submit-or-edit conversation "first prompt")
            (agentd--submit-or-edit conversation "second\nprompt")
            (with-current-buffer transcript
              (should (equal "  queued: first prompt\n  queued: second prompt\n> "
                             (buffer-string)))
              (should (eq 'agentd-notice
                          (get-text-property (point-min) 'face))))
            ;; New log output is inserted above the pending queue block.
            (agentd--record conversation
                            '((kind . "assistant") (text . "log line")))
            (with-current-buffer transcript
              (should (equal (concat "log line\n"
                                     "  queued: first prompt\n"
                                     "  queued: second prompt\n"
                                     "> ")
                             (buffer-string))))
            ;; Starting an entry removes it from the transcript queue.
            (delete-process process)
            (setf (agentd--conversation-process conversation) nil)
            (cl-letf (((symbol-function 'agentd--start-run)
                       (lambda (_conversation _prompt &optional _context)
                         nil)))
              (agentd--start-next conversation))
            (with-current-buffer transcript
              (should (equal "log line\n  queued: second prompt\n> "
                             (buffer-string)))))
        (when (process-live-p process) (delete-process process))))))

(ert-deftest agentd-mode-line-omits-the-queue-count ()
  (agentd-test--with-conversation
    (setf (agentd--conversation-pending conversation) '((1 . "queued prompt")))
    (let ((status (agentd--conversation-status conversation)))
      (should (string-match-p ":idle" status))
      (should-not (string-match-p "queued" status)))))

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

(ert-deftest agentd-ensure-transcript-buffer-recreates-a-killed-transcript ()
  (agentd-test--with-conversation
    (agentd--enqueue conversation "queued prompt")
    (kill-buffer transcript)
    (let ((buffer (agentd--ensure-transcript-buffer conversation)))
      (unwind-protect
          (progn
            (should (buffer-live-p buffer))
            (should (eq buffer (agentd--conversation-buffer conversation)))
            (with-current-buffer buffer
              (should (equal "  queued: queued prompt\n> " (buffer-string)))))
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest agentd-queue-q-keeps-special-mode-quit ()
  (agentd-test--with-conversation
    (with-current-buffer queue
      (should (eq (key-binding (kbd "q")) #'quit-window)))))

(ert-deftest agentd-enqueue-assigns-increasing-ids ()
  (agentd-test--with-conversation
    (should (= 1 (agentd--enqueue conversation "first")))
    (should (= 2 (agentd--enqueue conversation "second")))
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

(ert-deftest agentd-queue-start-removes-entry ()
  (agentd-test--with-conversation
    (agentd--enqueue conversation "first")
    (agentd--enqueue conversation "second")
    (let (started)
      (cl-letf (((symbol-function 'agentd--start-run)
                 (lambda (_conversation prompt &optional _context)
                   (setq started prompt))))
        (with-current-buffer queue
          (agentd-test--goto-queue-entry "second")
          (call-interactively #'agentd-queue-start)))
      (should (equal "second" started))
      (should (equal '((1 . "first"))
                     (agentd--conversation-pending conversation))))))

(ert-deftest agentd-queue-start-keeps-entry-while-running ()
  (agentd-test--with-conversation
    (agentd--enqueue conversation "first")
    (let ((process (make-pipe-process :name "agentd-test-busy" :noquery t))
          started)
      (unwind-protect
          (progn
            (setf (agentd--conversation-process conversation) process)
            (cl-letf (((symbol-function 'agentd--start-run)
                       (lambda (_conversation prompt &optional _context)
                   (setq started prompt))))
              (with-current-buffer queue
                (agentd-test--goto-queue-entry "first")
                (call-interactively #'agentd-queue-start)))
            (should (null started))
            (should (equal '((1 . "first"))
                           (agentd--conversation-pending conversation))))
        (delete-process process)))))

(ert-deftest agentd-queue-edit-rewrites-entry ()
  (agentd-test--with-conversation
    (agentd--enqueue conversation "first")
    (cl-letf (((symbol-function 'read-from-minibuffer)
               (lambda (&rest _arguments) "edited")))
      (with-current-buffer queue
        (agentd-test--goto-queue-entry "first")
        (call-interactively #'agentd-queue-edit)))
    (should (equal '((1 . "edited"))
                   (agentd--conversation-pending conversation)))))

(ert-deftest agentd-kill-entry-deletes-entry-at-point ()
  (agentd-test--with-conversation
    (agentd--enqueue conversation "first")
    (agentd--enqueue conversation "second")
    (with-current-buffer queue
      (agentd-test--goto-queue-entry "first")
      (call-interactively #'agentd-kill-entry))
    (should (equal '((2 . "second"))
                   (agentd--conversation-pending conversation)))))

(ert-deftest agentd-queue-move-reorders-entries ()
  (agentd-test--with-conversation
    (agentd--enqueue conversation "first")
    (agentd--enqueue conversation "second")
    (agentd--enqueue conversation "third")
    (with-current-buffer queue
      (agentd-test--goto-queue-entry "second")
      (call-interactively #'agentd-queue-move-up))
    (should (equal '((2 . "second") (1 . "first") (3 . "third"))
                   (agentd--conversation-pending conversation)))
    (with-current-buffer queue
      (agentd-test--goto-queue-entry "third")
      (call-interactively #'agentd-queue-move-down))
    (should (equal '((2 . "second") (1 . "first") (3 . "third"))
                   (agentd--conversation-pending conversation)))
    (cl-letf (((symbol-function 'tabulated-list-get-id) (lambda () 3)))
      (with-current-buffer queue
        (call-interactively #'agentd-queue-move-up)))
    (should (equal '((2 . "second") (3 . "third") (1 . "first"))
                   (agentd--conversation-pending conversation)))))

(ert-deftest agentd-enqueue-records-dependencies ()
  (agentd-test--with-conversation
    (should (= 1 (agentd--enqueue conversation "first")))
    (should (= 2 (agentd--enqueue conversation "second")))
    (should (= 3 (agentd--enqueue conversation "third" nil '(1 2))))
    (should (equal '(1 2)
                   (agentd--queue-entry-dependencies conversation 3)))
    (should-error (agentd--enqueue conversation "fourth" nil 9)
                  :type 'user-error)
    (should (= 3 (agentd--conversation-next-queue-id conversation)))))

(ert-deftest agentd-start-next-skips-blocked-entries ()
  (agentd-test--with-conversation
    (agentd--enqueue conversation "first")
    (agentd--enqueue conversation "second")
    (agentd--queue-add-dependency conversation 1 2)
    (let (started)
      (cl-letf (((symbol-function 'agentd--start-run)
                 (lambda (_conversation prompt &optional _context)
                   (setq started prompt))))
        (agentd--start-next conversation))
      (should (equal "second" started))
      (should (equal '((1 . "first"))
                     (agentd--conversation-pending conversation)))
      ;; Starting the dependency satisfies the wait.
      (should-not (agentd--queue-entry-dependencies conversation 1))
      (let (started)
        (cl-letf (((symbol-function 'agentd--start-run)
                   (lambda (_conversation prompt &optional _context)
                     (setq started prompt))))
          (agentd--start-next conversation))
        (should (equal "first" started))
        (should (null (agentd--conversation-pending conversation)))))))

(ert-deftest agentd-start-next-drops-blank-entries-with-dependencies ()
  (agentd-test--with-conversation
    (setf (agentd--conversation-pending conversation)
          '((1 . "   ") (2 . "second")))
    (agentd--queue-set-dependencies conversation 2 '(1))
    (let (started)
      (cl-letf (((symbol-function 'agentd--start-run)
                 (lambda (_conversation prompt &optional _context)
                   (setq started prompt))))
        (agentd--start-next conversation))
      (should (equal "second" started))
      (should (null (agentd--conversation-pending conversation)))
      (should (null (agentd--conversation-pending-dependencies
                     conversation))))))

(ert-deftest agentd-start-next-keeps-queued-context-with-dependencies ()
  (agentd-test--with-conversation
    (agentd--enqueue conversation "first")
    (agentd--enqueue conversation "second" "context body" 1)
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

(ert-deftest agentd-queue-add-dependency-rejects-cycles-and-unknown-ids ()
  (agentd-test--with-conversation
    (agentd--enqueue conversation "first")
    (agentd--enqueue conversation "second")
    (should (equal '(2) (agentd--queue-add-dependency conversation 1 2)))
    (should-error (agentd--queue-add-dependency conversation 2 1)
                  :type 'user-error)
    (should-error (agentd--queue-add-dependency conversation 1 1)
                  :type 'user-error)
    (should-error (agentd--queue-add-dependency conversation 1 9)
                  :type 'user-error)
    (should (equal '(2) (agentd--queue-entry-dependencies conversation 1)))
    (should (equal nil
                   (agentd--queue-remove-dependency conversation 1 2)))
    (should-error (agentd--queue-remove-dependency conversation 1 2)
                  :type 'user-error)))

(ert-deftest agentd-queue-shows-entry-ids-and-dependencies ()
  (agentd-test--with-conversation
    (agentd--enqueue conversation "first")
    (agentd--enqueue conversation "second" nil 1)
    (with-current-buffer transcript
      (should (equal "  queued: first\n  queued: second (after 1)\n> "
                     (buffer-string))))
    (with-current-buffer queue
      (should (equal '("ID" "After" "Prompt")
                     (mapcar #'car tabulated-list-format)))
      (should (string-match-p "^1 +first$" (buffer-string)))
      (should (string-match-p "^2 +1 +second$" (buffer-string))))))

(ert-deftest agentd-queue-commands-add-and-remove-dependency ()
  (agentd-test--with-conversation
    (agentd--enqueue conversation "first")
    (agentd--enqueue conversation "second")
    (with-current-buffer queue
      (should (eq (key-binding (kbd "a")) #'agentd-queue-add-dependency))
      (should (eq (key-binding (kbd "r")) #'agentd-queue-remove-dependency))
      (agentd-test--goto-queue-entry "second")
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_prompt collection &rest _arguments)
                   (caar collection))))
        (call-interactively #'agentd-queue-add-dependency)))
    (should (equal '(1) (agentd--queue-entry-dependencies conversation 2)))
    (with-current-buffer transcript
      (should (equal "  queued: first\n  queued: second (after 1)\n> "
                     (buffer-string))))
    (with-current-buffer queue
      (agentd-test--goto-queue-entry "second")
      (call-interactively #'agentd-queue-remove-dependency))
    (should-not (agentd--queue-entry-dependencies conversation 2))))

(ert-deftest agentd-queue-kill-drops-dependency-references ()
  (agentd-test--with-conversation
    (agentd--enqueue conversation "first")
    (agentd--enqueue conversation "second")
    (agentd--queue-add-dependency conversation 2 1)
    (with-current-buffer queue
      (agentd-test--goto-queue-entry "first")
      (call-interactively #'agentd-kill-entry))
    (should (equal '((2 . "second"))
                   (agentd--conversation-pending conversation)))
    (should-not (agentd--queue-entry-dependencies conversation 2))
    (should-not (agentd--conversation-pending-dependencies conversation))))

(ert-deftest agentd-queue-start-clears-dependencies ()
  (agentd-test--with-conversation
    (agentd--enqueue conversation "first")
    (agentd--enqueue conversation "second")
    (agentd--queue-add-dependency conversation 2 1)
    (let (started)
      (cl-letf (((symbol-function 'agentd--start-run)
                 (lambda (_conversation prompt &optional _context)
                   (setq started prompt))))
        (with-current-buffer queue
          (agentd-test--goto-queue-entry "first")
          (call-interactively #'agentd-queue-start)))
      (should (equal "first" started))
      (should (equal '((2 . "second"))
                     (agentd--conversation-pending conversation)))
      (should-not (agentd--queue-entry-dependencies conversation 2)))))

(ert-deftest agentd-submit-or-edit-idle-waits-for-dependency ()
  (agentd-test--with-conversation
    (let ((agentd--history nil)
          started)
      (agentd--enqueue conversation "first")
      (cl-letf (((symbol-function 'agentd--start-run)
                 (lambda (_conversation prompt &optional _context)
                   (setq started prompt))))
        (should (= 2 (agentd--submit-or-edit conversation "second" nil 1)))
        (should (equal "first" started))
        (should (equal '((2 . "second"))
                       (agentd--conversation-pending conversation)))
        (should-error (agentd--submit-or-edit conversation "third" nil 9)
                      :type 'user-error)))))

(ert-deftest agentd-submit-or-edit-queues-while-running ()
  (agentd-test--with-conversation
    (let ((agentd--history nil)
          (process (make-pipe-process :name "agentd-test-busy" :noquery t)))
      (unwind-protect
          (progn
            (setf (agentd--conversation-process conversation) process)
            (agentd--submit-or-edit conversation "queued prompt")
            (should (equal '((1 . "queued prompt"))
                           (agentd--conversation-pending conversation)))
            (should (equal '("queued prompt") agentd--history)))
        (delete-process process)))))

(ert-deftest agentd-submit-or-edit-keeps-context-through-the-queue ()
  (agentd-test--with-conversation
    (let ((agentd--history nil)
          (process (make-pipe-process :name "agentd-test-busy" :noquery t))
          started)
      (unwind-protect
          (progn
            (setf (agentd--conversation-process conversation) process)
            (agentd--submit-or-edit conversation "explain" "context body")
            (should (equal "context body"
                           (agentd--queue-entry-context conversation 1)))
            (cl-letf (((symbol-function 'read-from-minibuffer)
                       (lambda (&rest _arguments) "explain more")))
              (with-current-buffer queue
                (agentd-test--goto-queue-entry "explain")
                (call-interactively #'agentd-queue-edit)))
            (should (equal "context body"
                           (agentd--queue-entry-context conversation 1)))
            (delete-process process)
            (setf (agentd--conversation-process conversation) nil)
            (cl-letf (((symbol-function 'agentd--start-run)
                       (lambda (_conversation prompt context)
                         (setq started (list prompt context)))))
              (agentd--start-next conversation))
            (should (equal '("explain more" "context body") started))
            (should (null (agentd--conversation-pending-contexts conversation))))
        (when (process-live-p process) (delete-process process))))))

(ert-deftest agentd-submit-or-edit-runs-when-idle ()
  (agentd-test--with-conversation
    (let ((agentd--history nil)
          started)
      (cl-letf (((symbol-function 'agentd--start-run)
                 (lambda (_conversation prompt &optional _context)
                   (setq started prompt))))
        (agentd--submit-or-edit conversation "now"))
      (should (equal "now" started))
      (should (null (agentd--conversation-pending conversation)))
      (should (equal '("now") agentd--history))
      (should-error (agentd--submit-or-edit conversation "   ") :type 'user-error))))

(ert-deftest agentd-choose-effort-sets-and-clears ()
  (let ((conversation (agentd--make-conversation :root "/tmp/")))
    (cl-letf (((symbol-function 'completing-read) (lambda (&rest _arguments) "high")))
      (agentd--choose-effort conversation))
    (should (equal "high" (agentd--conversation-selected-effort conversation)))
    (cl-letf (((symbol-function 'completing-read) (lambda (&rest _arguments) "")))
      (agentd--choose-effort conversation))
    (should (null (agentd--conversation-selected-effort conversation)))))

(ert-deftest agentd-choose-provider-resets-selected-model ()
  (let ((conversation (agentd--make-conversation :root "/tmp/"
                                                 :selected-model "gpt")))
    (cl-letf (((symbol-function 'agentd--agentctl)
               (lambda (_arguments _directory function)
                 (funcall function '((id . "openai") (available . t)
                                     (internal . nil)))))
              ((symbol-function 'completing-read) (lambda (&rest _arguments) "openai")))
      (agentd--choose-provider conversation))
    (should (equal "openai" (agentd--conversation-selected-provider conversation)))
    (should (null (agentd--conversation-selected-model conversation)))))

(ert-deftest agentd-providers-lists-available-non-internal ()
  (cl-letf (((symbol-function 'agentd--agentctl)
             (lambda (_arguments _directory function)
               (funcall function '((id . "openai") (available . t)
                                   (internal . nil)))
               (funcall function '((id . "mock") (available . t)
                                   (internal . t)))
               (funcall function '((id . "anthropic") (available . nil)
                                   (internal . nil))))))
    (should (equal '("openai") (agentd--providers "/tmp/")))))

(ert-deftest agentd-configure-new-conversation-selects-provider-model-effort ()
  (let ((conversation (agentd--make-conversation :root "/tmp/"))
        (calls nil))
    (cl-letf (((symbol-function 'agentd--agentctl)
               (lambda (_arguments _directory function)
                 (funcall function '((id . "openai") (available . t)
                                     (internal . nil)))
                 (funcall function '((id . "anthropic") (available . t)
                                     (internal . nil)))))
              ((symbol-function 'agentd--choose-provider)
               (lambda (conv providers)
                 (should (eq conv conversation))
                 (should (equal '("openai" "anthropic") providers))
                 (push 'provider calls)))
              ((symbol-function 'agentd--choose-model)
               (lambda (conv) (should (eq conv conversation))
                 (push 'model calls)))
              ((symbol-function 'agentd--choose-effort)
               (lambda (conv) (should (eq conv conversation))
                 (push 'effort calls))))
      (agentd--configure-new-conversation conversation))
    (should (equal '(effort model provider) calls))))

(ert-deftest agentd-configure-new-conversation-skips-single-provider ()
  (let ((conversation (agentd--make-conversation :root "/tmp/"))
        (calls nil))
    (cl-letf (((symbol-function 'agentd--agentctl)
               (lambda (_arguments _directory function)
                 (funcall function '((id . "openai") (available . t)
                                     (internal . nil)))))
              ((symbol-function 'agentd--choose-provider)
               (lambda (_conv _providers) (push 'provider calls)))
              ((symbol-function 'agentd--choose-model)
               (lambda (_conv) (push 'model calls)))
              ((symbol-function 'agentd--choose-effort)
               (lambda (_conv) (push 'effort calls))))
      (agentd--configure-new-conversation conversation))
    (should (equal '(effort model) calls))))

(ert-deftest agentd-configure-new-conversation-reports-no-provider ()
  (let ((conversation (agentd--make-conversation :root "/tmp/"))
        (calls nil)
        (messages nil))
    (cl-letf (((symbol-function 'agentd--agentctl)
               (lambda (_arguments _directory _function) nil))
              ((symbol-function 'agentd--choose-provider)
               (lambda (_conv _providers) (push 'provider calls)))
              ((symbol-function 'agentd--choose-model)
               (lambda (_conv) (push 'model calls)))
              ((symbol-function 'agentd--choose-effort)
               (lambda (_conv) (push 'effort calls)))
              ((symbol-function 'message)
               (lambda (format &rest args)
                 (push (apply #'format format args) messages))))
      (agentd--configure-new-conversation conversation))
    (should (null calls))
    (should (equal '("agentd: no provider available; set credentials and retry")
                   messages))))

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

(ert-deftest agentd-commands-declare-their-modes ()
  (should (equal '(agentd-queue-mode)
                 (command-modes #'agentd-kill-entry)))
  (should (equal '(agentd-transcript-mode agentd-queue-mode)
                 (command-modes #'agentd-select-model)))
  (should (null (command-modes #'agentd-do))))

(ert-deftest agentd-register-conversation-tracks-project-and-transcript ()
  (let* ((root (agentd--canonical temporary-file-directory))
         (conversations (make-hash-table :test #'equal))
         (agentd--conversations conversations)
         (agentd--transcripts nil)
         (first (agentd--make-conversation :root root))
         (second (agentd--make-conversation :root root)))
    (agentd--register-conversation first root)
    (agentd--register-conversation second)
    (agentd--register-conversation first)
    (should (equal (list second first) agentd--transcripts))
    (should (eq first (gethash root conversations)))
    (agentd--drop-conversation second)
    (should (equal (list first) agentd--transcripts))
    (should (eq first (gethash root conversations)))
    (agentd--drop-conversation first)
    (should-not (gethash root conversations))
    (should (null agentd--transcripts))))

(ert-deftest agentd-close-transcripts-filters-by-directory-proximity ()
  (let* ((parent (agentd--canonical temporary-file-directory))
         (root (expand-file-name "project/" parent))
         (nested (expand-file-name "nested/" root))
         (other (expand-file-name "elsewhere/" parent))
         (agentd--transcripts
          (list (agentd--make-conversation :root nested)
                (agentd--make-conversation :root other)
                (agentd--make-conversation :root root)
                (agentd--make-conversation :root parent))))
    (should (equal (list nested root parent)
                   (mapcar #'agentd--conversation-root
                           (agentd--close-transcripts root))))))

(ert-deftest agentd-open-transcript-choice-offers-close-by ()
  (agentd-test--with-conversation
    (let ((agentd--transcripts (list conversation))
          (prompted nil))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_prompt labels _predicate _require-match
                                  _initial _history default)
                   (setq prompted (list labels default))
                   (agentd--transcript-label conversation))))
        (let ((choice (agentd--open-transcript-choice root)))
          (should (eq 'conversation (car choice)))
          (should (eq conversation (nth 1 choice))))
        (should (equal (list "new transcript"
                             (agentd--transcript-label conversation))
                       (nth 0 prompted)))
        (should (equal (agentd--transcript-label conversation)
                       (nth 1 prompted)))
        (cl-letf (((symbol-function 'completing-read)
                   (lambda (&rest _) (agentd--transcript-label conversation))))
          (let ((choice (agentd--open-transcript-choice root)))
            (should (eq 'conversation (car choice)))
            (should (eq conversation (nth 1 choice)))))))))

(ert-deftest agentd-open-transcript-choice-skips-closed-transcripts ()
  (agentd-test--with-conversation
    (let ((agentd--transcripts (list conversation)))
      (kill-buffer transcript)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (&rest _) (error "Should not prompt"))))
        (should (equal (list 'new root)
                       (agentd--open-transcript-choice root)))))))

(ert-deftest agentd-open-transcript-choice-skips-prompt-for-new-only ()
  (let* ((root (agentd--canonical temporary-file-directory))
         (agentd--transcripts nil))
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest _) (error "Should not prompt"))))
      (should (equal (list 'new root)
                     (agentd--open-transcript-choice root))))))

(ert-deftest agentd-conversation-for-command-prefers-current-buffer ()
  (let* ((root (agentd--canonical temporary-file-directory))
         (registered (agentd--make-conversation :root root))
         (opened (agentd--make-conversation :root root))
         (buffer (generate-new-buffer " *agentd-test-transcript*"))
         (agentd--conversations (make-hash-table :test #'equal))
         (agentd--transcripts nil))
    (unwind-protect
        (progn
          (puthash root registered agentd--conversations)
          (setf (agentd--conversation-buffer opened) buffer)
          (let ((agentd--buffer-conversation opened))
            (should (eq opened (agentd--conversation-for-command root))))
          (let ((agentd--buffer-conversation nil))
            (should (eq registered
                        (agentd--conversation-for-command root)))))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(provide 'agentd-test)
;;; agentd-test.el ends here
