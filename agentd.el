;;; agentd.el --- Emacs client for agentd  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: AGPL-3.0-or-later

;; Version: 0.1.0
;; Package-Requires: ((emacs "28.1"))
;; Keywords: convenience, tools, processes

;; This file is part of agentd.
;;
;; Agentd is free software: you can redistribute it and/or modify it
;; under the terms of the GNU Affero General Public License as published
;; by the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.
;;
;; Agentd is distributed in the hope that it will be useful, but WITHOUT
;; ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or
;; FITNESS FOR A PARTICULAR PURPOSE.  See the GNU Affero General Public
;; License for more details.
;;
;; You should have received a copy of the GNU Affero General Public
;; License along with agentd.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; One conversation and one editable prompt queue per agentd daemon root.
;; `agentd' opens a conversation for the current project, `agentd-prompt'
;; submits or queues a prompt, and `agentd-queue' edits pending prompts.
;; The client uses only `agentd-do --json' and `agentctl --json'; it does
;; not need a daemon-specific Emacs protocol.
;;
;; In a conversation buffer:
;;   C-c C-c  send the prompt at point, or edit the pending prompt at point
;;   C-c C-q  show the editable queue
;;   C-c C-p  choose a provider
;;   C-c C-m  choose a model
;;   C-c C-e  choose a reasoning effort
;;   C-c C-i  interrupt the running prompt
;;   C-c C-a  attach to a daemon run
;;   TAB      fold or unfold the entry at point
;;   C-c TAB  fold or unfold every entry
;; In a queue buffer, C-c C-c sends the entry at point and C-c C-k kills it.
;; `outline-move-subtree-up' and `outline-move-subtree-down' reorder entries.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'outline)
(require 'subr-x)

(defgroup agentd nil
  "Emacs client for the agentd daemon."
  :group 'tools
  :prefix "agentd-")

(defcustom agentd-do-program "agentd-do"
  "Executable used to submit prompts."
  :type 'string
  :group 'agentd)

(defcustom agentd-agentctl-program nil
  "Executable used for administration.
Nil means agentctl next to `agentd-do-program', or agentctl on `exec-path'."
  :type '(choice (const :tag "Find next to agentd-do" nil) string)
  :group 'agentd)

(defcustom agentd-prompt-history-limit 100
  "Maximum number of submitted prompts retained for completion."
  :type 'integer
  :group 'agentd)

(defcustom agentd-lock-file-buffers t
  "Temporarily make visited file buffers read-only while the agent edits them."
  :type 'boolean
  :group 'agentd)

(defvar agentd--conversations (make-hash-table :test #'equal))
(defvar agentd--history nil)
(defvar agentd--queue-counter 0)
(defvar-local agentd--buffer-conversation nil)

(defconst agentd--queue-heading-regexp "^\\*+ Queue entry \\([0-9]+\\)[ \t]*$")

(cl-defstruct (agentd--conversation (:constructor agentd--make-conversation))
  root buffer queue-buffer (session nil) (provider nil) (model nil) (effort nil)
  (selected-provider nil) (selected-model nil) (selected-effort nil)
  (process nil) (stderr-process nil) (run-id nil) (pending nil) (partial "")
  (stderr "") (locks nil))

(defun agentd--root (directory)
  "Return a stable local name for DIRECTORY."
  (let ((root (expand-file-name directory)))
    (if (and (> (length root) 1) (string-suffix-p "/" root))
        (substring root 0 -1)
      root)))

(defun agentd--buffer-name (root suffix)
  (format "*agentd%s: %s*" suffix (abbreviate-file-name root)))

(defun agentd--find-agentctl ()
  "Find agentctl beside agentd-do, then on `exec-path'."
  (or agentd-agentctl-program
      (let* ((program (expand-file-name agentd-do-program))
             (sibling (expand-file-name "agentctl" (file-name-directory program))))
        (if (file-executable-p sibling) sibling "agentctl"))))

(defun agentd--call (program arguments directory)
  "Run PROGRAM with ARGUMENTS in DIRECTORY and return (STATUS OUTPUT ERROR)."
  (let ((default-directory (file-name-as-directory directory))
        (output (generate-new-buffer " *agentd-command*"))
        (errors (make-temp-file "agentd-command-errors-")))
    (unwind-protect
        (let ((status (apply #'process-file program nil (list output errors) nil arguments)))
          (list status
                (with-current-buffer output (buffer-string))
                (with-temp-buffer
                  (insert-file-contents errors)
                  (buffer-string))))
      (kill-buffer output)
      (delete-file errors))))

(defun agentd--json-lines (text)
  "Parse newline-delimited JSON in TEXT, ignoring blank lines."
  (let (records)
    (dolist (line (split-string text "\n" t "[ \t\r]+"))
      (condition-case nil
          (push (json-parse-string line :object-type 'alist :array-type 'list
                                   :null-object nil :false-object nil)
                records)
        (json-parse-error nil)))
    (nreverse records)))

(defun agentd--json-call (program arguments directory)
  "Run a JSON administration command and return its records or signal an error."
  (pcase-let ((`(,status ,output ,error-text)
               (agentd--call program arguments directory)))
    (unless (and (integerp status) (zerop status))
      (error "%s" (string-trim (concat error-text output))))
    (agentd--json-lines output)))

(defun agentd--field (key record)
  (alist-get key record))

(defun agentd--nonempty (value)
  (and (stringp value) (not (string-empty-p value)) value))

(defun agentd--conversation (&optional root)
  "Return the conversation for ROOT, or for `default-directory'."
  (gethash (agentd--root (or root default-directory)) agentd--conversations))

(defun agentd--current-conversation ()
  (or (agentd--conversation)
      (and (buffer-live-p (bound-and-true-p agentd--buffer-conversation))
           agentd--buffer-conversation)
      (user-error "No agentd conversation for this directory")))

(defun agentd--mode-line (conversation)
  (let ((process (agentd--conversation-process conversation)))
    (format " agentd:%s%s%s%s"
            (if process " running" " idle")
            (if (agentd--conversation-session conversation) " resumed" "")
            (if (agentd--conversation-pending conversation)
                (format " queued:%d" (length (agentd--conversation-pending conversation)))
              "")
            (if (agentd--conversation-run-id conversation)
                (format " run:%s" (substring (agentd--conversation-run-id conversation) 0 8))
              ""))))

(defun agentd--refresh-mode-line (conversation)
  (when (buffer-live-p (agentd--conversation-buffer conversation))
    (with-current-buffer (agentd--conversation-buffer conversation)
      (setq mode-line-format
            (list (agentd--mode-line conversation) " " 'mode-line-buffer-identification))
      (force-mode-line-update))))

(defun agentd--ensure-conversation (root &optional create)
  "Return the conversation rooted at ROOT, creating its buffers when CREATE."
  (let ((root (agentd--root root)))
    (or (gethash root agentd--conversations)
        (and create
             (let ((conversation (agentd--make-conversation :root root)))
               (setf (agentd--conversation-buffer conversation)
                     (agentd--make-transcript-buffer conversation)
                     (agentd--conversation-queue-buffer conversation)
                     (agentd--make-queue-buffer conversation))
               (puthash root conversation agentd--conversations)
               conversation)))))

(defun agentd--make-transcript-buffer (conversation)
  (let ((buffer (get-buffer-create
                 (agentd--buffer-name (agentd--conversation-root conversation) ""))))
    (with-current-buffer buffer
      (agentd-mode)
      (setq agentd--buffer-conversation conversation
            default-directory (file-name-as-directory
                               (agentd--conversation-root conversation)))
      (agentd--refresh-mode-line conversation))
    buffer))

(defun agentd--make-queue-buffer (conversation)
  (let ((buffer (get-buffer-create
                 (agentd--buffer-name (agentd--conversation-root conversation) " queue"))))
    (with-current-buffer buffer
      (agentd-queue-mode)
      (setq agentd--buffer-conversation conversation
            default-directory (file-name-as-directory
                               (agentd--conversation-root conversation)))
      (insert "* Pending prompts\n"
              "Edit entries, reorder them with the outline commands, then C-c C-c to send.\n"
              "C-c C-k deletes an entry; C-c C-q returns to the conversation.\n"))
    buffer))

(defun agentd--with-transcript (conversation function)
  "Apply FUNCTION in CONVERSATION's transcript without changing read-only state."
  (when (buffer-live-p (agentd--conversation-buffer conversation))
    (with-current-buffer (agentd--conversation-buffer conversation)
      (let ((inhibit-read-only t)
            (window (get-buffer-window (current-buffer))))
        (save-excursion
          (goto-char (point-max))
          (funcall function)
          (when window (set-window-point window (point))))))))

(defun agentd--insert-block (conversation level title body face)
  "Insert an outline block in CONVERSATION and return its bounds."
  (agentd--with-transcript
   conversation
   (lambda ()
     (let ((start (point)) heading-end)
       (insert (make-string level ?*) " " title "\n")
       (setq heading-end (point))
       (add-text-properties start heading-end
                            (list 'face face 'agentd-entry-start start))
       (when (and body (not (string-empty-p body)))
         (insert body)
         (unless (string-suffix-p "\n" body) (insert "\n")))
       (insert "\n")
       (put-text-property start (point) 'agentd-entry-end (point))
       (list start (point))))))

(defun agentd--entry-bounds ()
  "Return the bounds of the outline entry at point."
  (save-excursion
    (unless (outline-on-heading-p)
      (outline-previous-heading))
    (when (outline-on-heading-p)
      (let ((start (point)))
        (outline-end-of-subtree)
        (list start (point))))))

(defun agentd--entry-text ()
  "Return the editable body of the queue entry at point."
  (pcase-let ((`(,start ,end) (agentd--entry-bounds)))
    (unless start (user-error "Point is not in a queue entry"))
    (save-excursion
      (goto-char start)
      (forward-line 1)
      (string-trim-right (buffer-substring-no-properties (point) end)
                         "[ \t\n]+"))))

(defun agentd--delete-entry ()
  "Delete the outline entry at point."
  (pcase-let ((`(,start ,end) (agentd--entry-bounds)))
    (unless start (user-error "Point is not in an outline entry"))
    (delete-region start end)))

(defun agentd--enqueue (conversation prompt)
  "Append PROMPT to CONVERSATION's editable queue."
  (cl-incf agentd--queue-counter)
  (let ((id agentd--queue-counter)
        (buffer (agentd--conversation-queue-buffer conversation)))
    (with-current-buffer buffer
      (save-excursion
        (goto-char (point-max))
        (insert (format "* Queue entry %d\n%s\n\n" id prompt))
        (outline-hide-subtree))
      (setq buffer-read-only nil))
    (setf (agentd--conversation-pending conversation)
          (append (agentd--conversation-pending conversation) (list id)))
    (agentd--refresh-mode-line conversation)
    id))

(defun agentd--queue-entry-id ()
  (save-excursion
    (unless (outline-on-heading-p) (outline-previous-heading))
    (when (looking-at agentd--queue-heading-regexp)
      (string-to-number (match-string 1)))))

(defun agentd--sync-queue (conversation)
  "Sync pending ids with the queue buffer, preserving its entry order."
  (let (present)
    (with-current-buffer (agentd--conversation-queue-buffer conversation)
      (save-excursion
        (goto-char (point-min))
        (while (re-search-forward agentd--queue-heading-regexp nil t)
          (push (string-to-number (match-string 1)) present))))
    (setq present (nreverse present))
    (setf (agentd--conversation-pending conversation)
          (seq-filter (lambda (id) (memq id present)) present))))

(defun agentd--take-next-queue-entry (conversation)
  "Remove and return the first remaining queue entry's text, or nil."
  (agentd--sync-queue conversation)
  (when (agentd--conversation-pending conversation)
    (let ((id (car (agentd--conversation-pending conversation)))
          text)
      (with-current-buffer (agentd--conversation-queue-buffer conversation)
        (save-excursion
          (goto-char (point-min))
          (when (re-search-forward
                 (format "^\\*+ Queue entry %d[ \t]*$" id) nil t)
            (goto-char (match-beginning 0))
            (setq text (agentd--entry-text))
            (agentd--delete-entry))))
      (setf (agentd--conversation-pending conversation)
            (cdr (agentd--conversation-pending conversation)))
      (agentd--refresh-mode-line conversation)
      (and (not (string-empty-p (string-trim text))) text))))

(defun agentd--start-next (conversation)
  "Start the first pending queue entry, if no process is running."
  (unless (process-live-p (agentd--conversation-process conversation))
    (let ((prompt (agentd--take-next-queue-entry conversation)))
      (when prompt (agentd--start-run conversation prompt)))))

(defun agentd--submit-or-edit (conversation prompt)
  "Start PROMPT, or append it to CONVERSATION's queue while busy."
  (when (string-empty-p (string-trim prompt))
    (user-error "Empty prompt"))
  (setq agentd--history
        (cons prompt (seq-take (delete prompt agentd--history)
                               (1- (max 1 agentd-prompt-history-limit)))))
  (if (process-live-p (agentd--conversation-process conversation))
      (agentd--enqueue conversation prompt)
    (agentd--start-run conversation prompt)))

(defun agentd--run-arguments (conversation prompt)
  "Build agentd-do arguments for PROMPT in CONVERSATION."
  (append
   (list "--json")
   (when (agentd--conversation-session conversation)
     (list "--resume" (agentd--conversation-session conversation)))
   (when (agentd--nonempty (agentd--conversation-selected-provider conversation))
     (list "--provider" (agentd--conversation-selected-provider conversation)))
   (when (agentd--nonempty (agentd--conversation-selected-model conversation))
     (list "--model" (agentd--conversation-selected-model conversation)))
   (when (agentd--nonempty (agentd--conversation-selected-effort conversation))
     (list "--effort" (agentd--conversation-selected-effort conversation)))
   (list "--" prompt)))

(defun agentd--start-run (conversation prompt)
  "Run PROMPT asynchronously in CONVERSATION."
  (when (process-live-p (agentd--conversation-process conversation))
    (user-error "An agentd prompt is already running"))
  (agentd--release-file-locks conversation)
  (setf (agentd--conversation-run-id conversation) nil
        (agentd--conversation-partial conversation) ""
        (agentd--conversation-stderr conversation) "")
  (agentd--insert-block conversation 1 "You" prompt 'agentd-user-face)
  (let (stderr-buffer)
    (condition-case err
        (let ((default-directory
                (file-name-as-directory (agentd--conversation-root conversation))))
          (setq stderr-buffer (generate-new-buffer " *agentd-stderr*"))
          (let ((process
                 (make-process
                  :name (format "agentd-do:%s" (agentd--conversation-root conversation))
                  :buffer nil
                  :command (cons agentd-do-program
                                 (agentd--run-arguments conversation prompt))
                  :connection-type 'pipe
                  :coding 'utf-8
                  :noquery t
                  :stderr stderr-buffer
                  :filter (lambda (proc text)
                            (agentd--process-output conversation proc text))
                  :sentinel (lambda (proc event)
                              (agentd--process-sentinel conversation proc event)))))
            (set-process-query-on-exit-flag process nil)
            ;; `agentd-do' reads piped standard input as prompt context.  Close
            ;; our end so it sees EOF instead of waiting for more input.
            (process-send-eof process)
            (setf (agentd--conversation-process conversation) process
                  (agentd--conversation-stderr-process conversation)
                  (get-buffer-process stderr-buffer))
            (when (get-buffer-process stderr-buffer)
              (set-process-filter
               (get-buffer-process stderr-buffer)
               (lambda (_proc text)
                 (setf (agentd--conversation-stderr conversation)
                       (concat (agentd--conversation-stderr conversation) text)))))))
      (error
       (agentd--insert-block conversation 2 "Error" (error-message-string err)
                             'agentd-error-face)
       (agentd--start-next conversation)))
    (when (buffer-live-p stderr-buffer)
      (unless (get-buffer-process stderr-buffer) (kill-buffer stderr-buffer))))
  (agentd--refresh-mode-line conversation))

(defun agentd--process-output (conversation process text)
  "Consume JSONL OUTPUT from PROCESS for CONVERSATION."
  (when (eq process (agentd--conversation-process conversation))
    (setf (agentd--conversation-partial conversation)
          (concat (agentd--conversation-partial conversation) text))
    (let ((partial (agentd--conversation-partial conversation))
          (start 0) newline)
      (while (setq newline (string-search "\n" partial start))
        (let ((line (substring partial start newline)))
          (unless (string-empty-p (string-trim line))
            (condition-case err
                (agentd--record conversation
                                (json-parse-string
                                 line :object-type 'alist :array-type 'list
                                 :null-object nil :false-object nil))
              (json-parse-error
               (agentd--insert-block conversation 2 "Protocol error"
                                     (error-message-string err) 'agentd-error-face)))))
        (setq start (1+ newline)))
      (setf (agentd--conversation-partial conversation)
            (substring partial start)))))

(defun agentd--process-sentinel (conversation process event)
  "Finish PROCESS for CONVERSATION after EVENT."
  (when (and (eq process (agentd--conversation-process conversation))
             (memq (process-status process) '(exit signal failed closed)))
    (let ((partial (agentd--conversation-partial conversation)))
      (unless (string-empty-p (string-trim partial))
        (condition-case nil
            (agentd--record conversation
                            (json-parse-string
                             partial :object-type 'alist :array-type 'list
                             :null-object nil :false-object nil))
          (json-parse-error nil))))
    (setf (agentd--conversation-process conversation) nil
          (agentd--conversation-stderr-process conversation) nil
          (agentd--conversation-partial conversation) "")
    (agentd--release-file-locks conversation)
    (agentd--refresh-mode-line conversation)
    (unless (string-empty-p (string-trim (agentd--conversation-stderr conversation)))
      (agentd--insert-block conversation 2 "Diagnostics"
                            (string-trim-right (agentd--conversation-stderr conversation))
                            'agentd-notice-face))
    (message "agentd: %s" (string-trim event))
    (agentd--start-next conversation)))

(defun agentd--record (conversation record)
  "Render one agentd JSON RECORD in CONVERSATION."
  (let ((type (agentd--field 'type record))
        (kind (agentd--field 'kind record)))
    (cond
     ((equal type "session")
      (setf (agentd--conversation-session conversation)
            (agentd--nonempty (agentd--field 'id record))
            (agentd--conversation-provider conversation)
            (agentd--field 'provider record)
            (agentd--conversation-model conversation)
            (agentd--field 'model record)
            (agentd--conversation-effort conversation)
            (agentd--field 'effort record)))
     ((equal type "result")
      (setf (agentd--conversation-run-id conversation)
            (agentd--field 'run_id record)
            (agentd--conversation-session conversation)
            (or (agentd--nonempty (agentd--field 'session_id record))
                (agentd--conversation-session conversation)))
      (let ((outcome (or (agentd--field 'outcome record) "error")))
        (unless (member outcome '("complete" "interrupted"))
          (agentd--insert-block conversation 2 outcome
                                (or (agentd--field 'error record) "Run failed")
                                'agentd-error-face))))
     ((equal type "queued")
      (agentd--insert-block conversation 2 "Queued"
                            (format "%s run(s) ahead"
                                    (or (agentd--field 'ahead record) 1))
                            'agentd-notice-face))
     ((equal type "retry")
      (agentd--insert-block conversation 2 "Retry"
                            (or (agentd--field 'message record) "Retrying")
                            'agentd-notice-face))
     ((equal kind "user")
      (pcase (agentd--field 'origin record)
        ("task_note" (agentd--insert-block conversation 2 "Task"
                                            (agentd--field 'text record)
                                            'agentd-tool-face))
        ("compact_seed" (agentd--insert-block conversation 2 "Compacted" nil
                                              'agentd-notice-face))))
     ((equal kind "assistant")
      (let ((text (or (agentd--field 'text record) "")))
        (unless (string-empty-p text)
          (agentd--insert-block conversation 2 "Agent" text 'agentd-assistant-face))))
     ((equal kind "tool_call")
      (agentd--tool-call conversation record))
     ((equal kind "tool_result")
      (let ((output (or (agentd--field 'output record) "")))
        (unless (string-empty-p output)
          (agentd--insert-block conversation 3 "Result" output 'agentd-tool-face)))))))

(defun agentd--tool-arguments (record)
  (condition-case nil
      (json-parse-string (or (agentd--field 'arguments record) "")
                         :object-type 'alist :array-type 'list
                         :null-object nil :false-object nil)
    (json-parse-error nil)))

(defun agentd--tool-call (conversation record)
  "Render and, for file writes, lock the target of tool call RECORD."
  (let* ((name (or (agentd--field 'tool_name record) "tool"))
         (arguments (agentd--tool-arguments record))
         (detail (or (agentd--field 'command arguments)
                     (agentd--field 'path arguments)
                     (agentd--field 'id arguments)
                     (agentd--field 'arguments record))))
    (agentd--insert-block conversation 2 name (format "%s" (or detail ""))
                          'agentd-tool-face)
    (when (and agentd-lock-file-buffers (member name '("write" "edit"))
               (agentd--nonempty (agentd--field 'path arguments)))
      (agentd--lock-file conversation (agentd--field 'path arguments)))))

(defun agentd--lock-file (conversation path)
  "Read-only lock the buffer visiting PATH for the duration of CONVERSATION."
  (let* ((root (agentd--conversation-root conversation))
         (file (expand-file-name path root))
         (buffer (find-buffer-visiting file)))
    (when (and buffer (not (assoc buffer (agentd--conversation-locks conversation))))
      (with-current-buffer buffer
        (push (list buffer buffer-read-only (buffer-modified-p)
                    (verify-visited-file-modtime buffer))
              (agentd--conversation-locks conversation))
        (setq buffer-read-only t)
        (message "agentd: locked %s while the agent edits it" (buffer-name))))))

(defun agentd--release-file-locks (conversation)
  "Restore buffers locked by CONVERSATION, reverting clean external changes."
  (dolist (lock (agentd--conversation-locks conversation))
    (pcase-let ((`(,buffer ,read-only ,modified ,_unchanged) lock))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (let ((now-modified (buffer-modified-p)))
            (setq buffer-read-only nil)
            (when (and (not now-modified) (not modified)
                       (not (verify-visited-file-modtime buffer)))
              (revert-buffer :ignore-auto :no-confirm t))
            (setq buffer-read-only read-only)
            (set-buffer-modified-p now-modified))))))
  (setf (agentd--conversation-locks conversation) nil))

(defun agentd--completing-provider (conversation)
  (let ((records (agentd--json-call (agentd--find-agentctl)
                                    '("providers" "--json")
                                    (agentd--conversation-root conversation))))
    (mapcar (lambda (record)
              (let ((id (agentd--field 'id record)))
                (propertize id 'agentd-provider record
                            'display
                            (format "%s%s" id
                                    (if (eq (agentd--field 'available record) t)
                                        ""
                                      (format " (%s)"
                                              (or (agentd--field 'reason record)
                                                  "unavailable")))))))
            records)))

(defun agentd--choose-provider (conversation)
  "Choose the provider used by CONVERSATION's next prompt."
  (let* ((choices (agentd--completing-provider conversation))
         (default (or (agentd--conversation-selected-provider conversation)
                      (agentd--conversation-provider conversation)))
         (choice (completing-read "Provider (empty for automatic): " choices
                                  nil nil nil nil default)))
    (setf (agentd--conversation-selected-provider conversation)
          (agentd--nonempty choice)
          (agentd--conversation-selected-model conversation) nil)
    (message "agentd: provider %s; model reset to automatic"
             (if (string-empty-p choice) "automatic" choice))))

(defun agentd--choose-model (conversation)
  "Choose the model used by CONVERSATION's next prompt."
  (let* ((provider (or (agentd--conversation-selected-provider conversation)
                       (agentd--conversation-provider conversation)))
         (arguments (append '("models" "--json") (and provider (list provider))))
         (records (agentd--json-call (agentd--find-agentctl) arguments
                                     (agentd--conversation-root conversation)))
         (models (cons "auto" (mapcar (lambda (record)
                                       (or (agentd--field 'model record) ""))
                                     records)))
         (choice (completing-read "Model: " models nil nil nil nil
                                  (or (agentd--conversation-selected-model conversation)
                                      "auto"))))
    (setf (agentd--conversation-selected-model conversation)
          (if (member choice '("" "auto")) nil choice))))

(defun agentd--choose-effort (conversation)
  "Choose reasoning effort for CONVERSATION's next prompt."
  (let ((choice (completing-read "Effort (empty for session/config): "
                                 '("low" "medium" "high" "max") nil nil nil nil
                                 (agentd--conversation-selected-effort conversation))))
    (setf (agentd--conversation-selected-effort conversation)
          (agentd--nonempty choice))))

(defun agentd--interrupt (conversation)
  "Interrupt CONVERSATION's running prompt without killing its daemon run."
  (interactive (list (agentd--current-conversation)))
  (let ((process (agentd--conversation-process conversation)))
    (if (process-live-p process)
        (progn (interrupt-process process)
               (message "agentd: interruption requested"))
      (user-error "No agentd prompt is running"))))

(defun agentd--attach (conversation run-id)
  "Attach CONVERSATION to the journal of RUN-ID."
  (when (process-live-p (agentd--conversation-process conversation))
    (user-error "Cannot attach a second stream while a prompt is running"))
  (let* ((default-directory
           (file-name-as-directory (agentd--conversation-root conversation)))
         (process (make-process
                   :name (format "agentctl-attach:%s" run-id)
                   :buffer nil
                   :command (list (agentd--find-agentctl) "attach" "--json" run-id)
                   :connection-type 'pipe :coding 'utf-8 :noquery t
                   :filter (lambda (_proc text)
                             (dolist (record (agentd--json-lines text))
                               (agentd--record conversation record))))))
    (set-process-sentinel
     process (lambda (proc event)
               (when (memq (process-status proc) '(exit signal failed closed))
                 (message "agentd attach: %s" (string-trim event)))))
    process))

(defun agentd--select-run (conversation)
  "Select a run known to CONVERSATION's daemon."
  (let* ((records (agentd--json-call (agentd--find-agentctl)
                                    '("queue" "--json")
                                    (agentd--conversation-root conversation)))
         (choices (mapcar (lambda (record)
                            (let ((id (agentd--field 'run_id record)))
                              (propertize id 'agentd-run record
                                          'display
                                          (format "%s %s %s/%s" id
                                                  (or (agentd--field 'state record) "?")
                                                  (or (agentd--field 'provider record) "?")
                                                  (or (agentd--field 'model record) "?")))))
                          records)))
    (unless choices (user-error "No runs for this directory"))
    (completing-read "Attach to run: " choices nil t)))

(defun agentd--daemon-root ()
  "Return the closest running daemon root for `default-directory'."
  (let ((records (agentd--json-call (agentd--find-agentctl) '("list" "--json")
                                    default-directory))
        (directory (agentd--root default-directory))
        best)
    (dolist (record records)
      (let ((root (agentd--field 'root record)))
        (when (and root
                   (or (equal root directory)
                       (string-prefix-p (file-name-as-directory root) directory))
                   (or (null best) (> (length root) (length best))))
          (setq best root))))
    best))

;;;###autoload
(defun agentd (&optional directory)
  "Open an agentd conversation for DIRECTORY or the current project."
  (interactive
   (list (if current-prefix-arg
             (read-directory-name "Agentd directory: " nil nil t)
           (or (agentd--daemon-root) default-directory))))
  (let* ((root (agentd--root (or directory default-directory)))
         (conversation (agentd--ensure-conversation root t)))
    (pop-to-buffer (agentd--conversation-buffer conversation))
    conversation))

;;;###autoload
(defun agentd-prompt (prompt)
  "Submit PROMPT, or queue it when this directory's agent is busy.
With a prefix argument, read the prompt in the minibuffer with history
completion; otherwise use the region, or read a multiline prompt."
  (interactive
   (list (if (use-region-p)
             (buffer-substring-no-properties (region-beginning) (region-end))
           (read-from-minibuffer "Agentd prompt (C-q C-j for newline): " nil nil nil
                                 'agentd--history))))
  (let ((conversation (agentd--ensure-conversation
                       (or (agentd--daemon-root) default-directory) t)))
    (agentd--submit-or-edit conversation prompt)
    (pop-to-buffer (agentd--conversation-buffer conversation))))

(defun agentd-queue (&optional directory)
  "Edit the pending prompt queue for DIRECTORY."
  (interactive (list (if current-prefix-arg
                         (read-directory-name "Agentd directory: " nil nil t)
                       default-directory)))
  (let ((conversation (agentd--ensure-conversation
                       (or directory default-directory) t)))
    (pop-to-buffer (agentd--conversation-queue-buffer conversation))))

(defun agentd-send-entry ()
  "Send or edit the prompt at point.
In a transcript, send the body of the entry at point.  In a queue, start
that entry immediately when idle, or leave it queued while busy."
  (interactive)
  (let ((conversation (agentd--current-conversation)))
    (if (derived-mode-p 'agentd-queue-mode)
        (let ((text (agentd--entry-text)))
          (if (process-live-p (agentd--conversation-process conversation))
              (message "agentd: entry remains queued while a prompt is running")
            (agentd--delete-entry)
            (agentd--sync-queue conversation)
            (agentd--start-run conversation text)))
      (agentd--submit-or-edit conversation (agentd--entry-text)))))

(defun agentd-kill-entry ()
  "Delete the queue entry at point without submitting it."
  (interactive)
  (unless (derived-mode-p 'agentd-queue-mode)
    (user-error "Queue entries can only be killed in the queue buffer"))
  (agentd--delete-entry)
  (agentd--sync-queue (agentd--current-conversation)))

(defun agentd-select-provider ()
  (interactive)
  (agentd--choose-provider (agentd--current-conversation)))

(defun agentd-select-model ()
  (interactive)
  (agentd--choose-model (agentd--current-conversation)))

(defun agentd-select-effort ()
  (interactive)
  (agentd--choose-effort (agentd--current-conversation)))

(defun agentd-attach ()
  "Attach this conversation to a selected daemon run."
  (interactive)
  (let ((conversation (agentd--current-conversation)))
    (agentd--attach conversation (agentd--select-run conversation))))

(defun agentd-cycle-entry ()
  "Fold or unfold the outline entry at point."
  (interactive)
  (if (get-char-property (point) 'invisible)
      (outline-show-subtree)
    (outline-hide-subtree)))

(defun agentd-cycle-all ()
  "Fold or unfold all conversation entries."
  (interactive)
  (if (save-excursion
        (goto-char (point-min))
        (catch 'visible
          (while (outline-next-heading)
            (unless (get-char-property (point) 'invisible)
              (throw 'visible t)))
          nil))
      (outline-hide-sublevels 1)
    (outline-show-all)))

(defface agentd-user-face '((t :inherit font-lock-keyword-face :weight bold))
  "Face for prompts in an agentd conversation.")
(defface agentd-assistant-face '((t :inherit default))
  "Face for assistant messages in an agentd conversation.")
(defface agentd-tool-face '((t :inherit font-lock-comment-face))
  "Face for tool calls and results in an agentd conversation.")
(defface agentd-notice-face '((t :inherit shadow))
  "Face for agentd progress notices.")
(defface agentd-error-face '((t :inherit error))
  "Face for agentd errors.")

(defvar agentd-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c C-c") #'agentd-send-entry)
    (define-key map (kbd "C-c C-q") #'agentd-queue)
    (define-key map (kbd "C-c C-p") #'agentd-select-provider)
    (define-key map (kbd "C-c C-m") #'agentd-select-model)
    (define-key map (kbd "C-c C-e") #'agentd-select-effort)
    (define-key map (kbd "C-c C-i") #'agentd--interrupt)
    (define-key map (kbd "C-c C-a") #'agentd-attach)
    (define-key map (kbd "TAB") #'agentd-cycle-entry)
    (define-key map (kbd "C-c TAB") #'agentd-cycle-all)
    map)
  "Keymap for `agentd-mode'.")

(define-derived-mode agentd-mode outline-mode "Agentd"
  "Read-only, outline-foldable conversation with an agentd daemon.
\\{agentd-mode-map}"
  (setq buffer-read-only t
        outline-level (lambda () (1- (length (match-string 0))))
        outline-regexp "^\\*+ ")
  (outline-minor-mode 1))

(defvar agentd-queue-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map agentd-mode-map)
    (define-key map (kbd "C-c C-k") #'agentd-kill-entry)
    map)
  "Keymap for `agentd-queue-mode'.")

(define-derived-mode agentd-queue-mode outline-mode "Agentd-Queue"
  "Editable outline of prompts waiting for an agentd daemon.
\\{agentd-queue-mode-map}"
  (setq buffer-read-only nil
        outline-level (lambda () (1- (length (match-string 0))))
        outline-regexp "^\\*+ ")
  (outline-minor-mode 1))

(defun agentd-shutdown ()
  "Interrupt client processes and restore all file buffers locked by agentd."
  (interactive)
  (maphash (lambda (_root conversation)
             (agentd--release-file-locks conversation)
             (when (process-live-p (agentd--conversation-process conversation))
               (interrupt-process (agentd--conversation-process conversation))))
           agentd--conversations))

(provide 'agentd)
;;; agentd.el ends here
