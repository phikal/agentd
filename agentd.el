;;; agentd.el --- Emacs client for agentd  -*- lexical-binding: t; -*-

;; Version: 0
;; Package-Requires: ((emacs "28.1") (project "0.9"))
;; Keywords: convenience, tools, processes
;; SPDX-License-Identifier: AGPL-3.0-or-later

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

;; This is the Emacs integration for the agentd coding assistant
;; (https://phikal.github.io/agentd/).
;;
;; `agentd-do' submits or queues a prompt through `agentctl do' and
;; `agentd-queue' shows the pending prompts.  When the region is active,
;; `agentd-do' sends the selected text along with a reference to the
;; visited file or buffer as prompt context.  `agentd-lock-file-buffers'
;; makes visited file buffers read-only while the agent edits them.
;;
;; `agentd-mode' is a global minor mode whose mode-line lighter shows the
;; status of the project's agentd conversation.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'project)
(require 'seq)
(require 'subr-x)
(require 'tabulated-list)

(defgroup agentd nil
  "Emacs client for the agentd daemon."
  :group 'tools
  :prefix "agentd-")

(defcustom agentd-do-program "agentctl"
  "Executable used to submit prompts; it is invoked with the `do' subcommand."
  :type 'string)

(defcustom agentd-lock-file-buffers t
  "Temporarily make visited file buffers read-only while the agent edits them."
  :type 'boolean)


;;;; Directories

(defun agentd--canonical (directory)
  "Return DIRECTORY as an absolute local directory name with trailing slash.
Local symlinks are resolved with `file-truename' so names match the daemon's
canonical roots.  Remote directories are not supported."
  (file-name-as-directory (file-truename (expand-file-name directory))))

(defun agentd--project-root (&optional directory)
  "Return the root of the project containing DIRECTORY, or nil."
  (let* ((directory (agentd--canonical (or directory default-directory)))
         (project (ignore-errors (project-current nil directory))))
    (and project (agentd--canonical (project-root project)))))

(defun agentd--read-project (&optional _directory)
  "Prompt for a project directory with `project.el'."
  (let ((directory (project-prompt-project-dir)))
    (let ((project (ignore-errors (project-current nil directory))))
      (agentd--canonical (or (and project (project-root project)) directory)))))

(defun agentd--default-root (&optional directory prefix)
  "Return the directory for an agentd command in DIRECTORY.
With PREFIX non-nil, prompt for a project instead of resolving one.
Otherwise prefer the current project's root, then DIRECTORY itself."
  (if prefix
      (agentd--read-project)
    (let ((directory (agentd--canonical (or directory default-directory))))
      (or (agentd--project-root directory)
          directory))))


;;;; Conversations

(cl-defstruct (agentd--conversation (:constructor agentd--make-conversation))
  "An agentd conversation rooted at ROOT.
ROOT is a canonical directory name with a trailing slash.  QUEUE-BUFFER
is the tabulated prompt queue.  SESSION, PROVIDER, and MODEL hold the
values from the last agentd record.  PROCESS is the running client
process, QUEUED is non-nil while the daemon has queued that process
behind another run, PENDING is an ordered list of (ID . PROMPT) queue
entries, PENDING-CONTEXTS an alist of (ID . CONTEXT) for queued prompts
that carry context, NEXT-QUEUE-ID the next hidden queue id, STDERR
accumulates diagnostics, OUTCOME and ERROR hold the last result, and
LOCKS records the file buffers locked while the agent edits them."
  root
  (queue-buffer nil)
  (session nil)
  (provider nil)
  (model nil)
  (process nil)
  (queued nil)
  (pending nil)
  (pending-contexts nil)
  (next-queue-id 0)
  (stderr "")
  (outcome nil)
  (error nil)
  (locks nil))

(defvar agentd--conversations (make-hash-table :test #'equal)
  "Map canonical project roots to their `agentd--conversation' structs.")

(defvar-local agentd--buffer-conversation nil
  "Conversation whose queue is shown by this buffer.
Set in agentd queue buffers so commands work even when the buffer's
`default-directory' is not the conversation root.")

(defvar agentd--history nil
  "Prompt history for `agentctl do', newest first.")

(defconst agentd--prompt-history-limit 100
  "Maximum number of submitted prompts retained for completion.")

(defun agentd--buffer-name (root suffix)
  "Return the buffer name for ROOT with SUFFIX."
  (format "*agentd%s: %s*" suffix (abbreviate-file-name root)))

(defun agentd--conversation (&optional root)
  "Return the conversation for ROOT, or for `default-directory'."
  (gethash (agentd--canonical (or root default-directory))
           agentd--conversations))

(defun agentd--ensure-conversation (root &optional create)
  "Return the conversation rooted at ROOT, creating it when CREATE."
  (let ((root (agentd--canonical root)))
    (or (gethash root agentd--conversations)
        (and create
             (let ((conversation (agentd--make-conversation :root root)))
               (puthash root conversation agentd--conversations)
               (agentd--update-mode-lines)
               conversation)))))

(defun agentd--conversation-for-command (root)
  "Return the conversation a command for ROOT should use.
Prefer the conversation of the current queue buffer when it belongs to
ROOT, so commands issued from a queue buffer apply to it."
  (let ((root (agentd--canonical root)))
    (if (and agentd--buffer-conversation
             (equal (agentd--conversation-root agentd--buffer-conversation)
                    root))
        agentd--buffer-conversation
      (agentd--ensure-conversation root t))))

(defun agentd--current-conversation ()
  "Return the conversation of this buffer or of `default-directory'."
  (or agentd--buffer-conversation
      (agentd--conversation)
      (error "No agentd conversation for this directory")))

(defun agentd--conversation-status (conversation)
  "Return the status string for CONVERSATION."
  (when conversation
    (cond
     ((agentd--conversation-queued conversation) "queued")
     ((process-live-p (agentd--conversation-process conversation)) "running")
     ((agentd--conversation-pending conversation) "queued")
     (t "idle"))))

(defun agentd--update-mode-lines ()
  "Refresh mode lines that display agentd status."
  (force-mode-line-update t))

(defun agentd--directory-root (directory)
  "Return the root of the agentd conversation containing DIRECTORY, or nil."
  (let ((directory (agentd--canonical directory))
        best best-length)
    (maphash (lambda (root _conversation)
               (when (and (string-prefix-p root directory)
                          (or (null best) (> (length root) best-length)))
                 (setq best root
                       best-length (length root))))
             agentd--conversations)
    best))


;;;; File locking

(defvar-local agentd--locked nil
  "Non-nil while this buffer is temporarily locked read-only by agentd.")

(defun agentd--find-lock (conversation buffer)
  "Return CONVERSATION's lock record for BUFFER, or nil."
  (assoc buffer (agentd--conversation-locks conversation)))

(defun agentd--lock-file (conversation path)
  "Temporarily lock the buffer visiting PATH for CONVERSATION.
PATH is relative to the conversation root unless absolute.  The buffer's
contents are never changed: it is made read-only and marked with an overlay.
A buffer with unsaved user edits is left unlocked so the user can keep
editing it."
  (let* ((root (agentd--conversation-root conversation))
         (file (expand-file-name path root))
         (buffer (find-buffer-visiting file)))
    (when (and agentd-lock-file-buffers buffer)
      (cond
       ((agentd--find-lock conversation buffer) nil)
       ((buffer-local-value 'agentd--locked buffer)
        (error "%s is already locked by another agentd conversation"
               (buffer-name buffer)))
       ((buffer-modified-p buffer)
        (message "agentd: %s has unsaved changes; leaving it unlocked"
                 (buffer-name buffer)))
       (t
        (with-current-buffer buffer
          (let ((read-only buffer-read-only)
                (modified (buffer-modified-p))
                (overlay (make-overlay (point-min) (point-min))))
            (overlay-put overlay 'agentd-lock t)
            (overlay-put overlay 'help-echo "locked by agentd")
            (overlay-put overlay 'face 'shadow)
            (setq buffer-read-only t
                  agentd--locked t)
            (push (list buffer read-only modified overlay)
                  (agentd--conversation-locks conversation))
            (agentd--update-mode-lines)
            (message "agentd: locked %s while the agent edits it"
                     (buffer-name buffer)))))))))

(defun agentd--release-file-locks (conversation)
  "Restore buffers locked by CONVERSATION and revert clean external changes."
  (dolist (lock (agentd--conversation-locks conversation))
    (pcase-let ((`(,buffer ,read-only ,modified ,overlay) lock))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (when (and overlay (overlay-buffer overlay))
            (delete-overlay overlay))
          (let ((now-modified (buffer-modified-p)))
            (setq buffer-read-only nil)
            (when (and (not now-modified)
                       (not modified)
                       (not (verify-visited-file-modtime buffer)))
              (revert-buffer :ignore-auto :no-confirm t))
            (setq buffer-read-only read-only
                  agentd--locked nil)
            (set-buffer-modified-p now-modified)
            (force-mode-line-update))))))
  (setf (agentd--conversation-locks conversation) nil))


;;;; Processes and records

(defun agentd--read-json ()
  "Read and return the JSON value at point as an alist."
  (json-parse-buffer :object-type 'alist
                     :array-type 'list
                     :null-object nil
                     :false-object nil))

(defun agentd--tool-arguments (json)
  "Parse tool call arguments JSON into a hash table, or nil if it is not an object."
  (condition-case nil
      (let ((arguments (json-parse-string json
                                          :object-type 'hash-table
                                          :array-type 'list
                                          :null-object nil
                                          :false-object nil)))
        (and (hash-table-p arguments) arguments))
    (json-parse-error nil)))

(defun agentd--record (conversation record)
  "Process one agentd JSON RECORD for CONVERSATION.
Track the session selection and the result for the mode line, note when
the daemon queues the prompt, and lock visited file buffers before the
agent edits them."
  (pcase (alist-get 'type record)
    ("session"
     (let ((id (alist-get 'id record))
           (provider (alist-get 'provider record))
           (model (alist-get 'model record)))
       (setf (agentd--conversation-session conversation)
             (and id (not (string-empty-p id)) id)
             (agentd--conversation-provider conversation)
             (and provider (not (string-empty-p provider)) provider)
             (agentd--conversation-model conversation)
             (and model (not (string-empty-p model)) model)
             (agentd--conversation-queued conversation) nil)
       (agentd--update-mode-lines)))
    ("result"
     (let ((outcome (or (alist-get 'outcome record) "error"))
           (error-text (alist-get 'error record))
           (session-id (alist-get 'session_id record))
           (provider (alist-get 'provider record))
           (model (alist-get 'model record)))
       (setf (agentd--conversation-session conversation)
             (or (and session-id (not (string-empty-p session-id)) session-id)
                 (agentd--conversation-session conversation))
             (agentd--conversation-provider conversation)
             (or (and provider (not (string-empty-p provider)) provider)
                 (agentd--conversation-provider conversation))
             (agentd--conversation-model conversation)
             (or (and model (not (string-empty-p model)) model)
                 (agentd--conversation-model conversation))
             (agentd--conversation-outcome conversation) outcome
             (agentd--conversation-error conversation) error-text
             (agentd--conversation-queued conversation) nil)
       (agentd--update-mode-lines)))
    ("queued"
     (let ((ahead (or (alist-get 'ahead record) 1)))
       (setf (agentd--conversation-queued conversation) t)
       (message "agentd: queued (%d %s ahead)" ahead
                (if (= ahead 1) "run" "runs"))
       (agentd--update-mode-lines)))
    ("retry"
     (message "agentd: retrying (attempt %s/%s in %sms): %s"
              (or (alist-get 'attempt record) 0)
              (or (alist-get 'max_attempts record) 0)
              (or (alist-get 'delay_ms record) 0)
              (or (alist-get 'message record) "")))
    (_
     (pcase (alist-get 'kind record)
       ("tool_call"
        (let* ((name (or (alist-get 'tool_name record) "tool"))
               (arguments-json (or (alist-get 'arguments record) ""))
               (arguments (agentd--tool-arguments arguments-json)))
          (when (and agentd-lock-file-buffers
                     (member name '("write" "edit"))
                     arguments)
            (let ((path (gethash "path" arguments)))
              (when (and (stringp path) (not (string-empty-p path)))
                (agentd--lock-file conversation path))))))
       (_ nil)))))

(defun agentd--process-filter (process text)
  "Consume JSONL TEXT from PROCESS and process its records.
Incomplete JSON stays in PROCESS's work buffer until more output arrives."
  (let ((conversation (process-get process 'agentd-conversation))
        (buffer (process-get process 'agentd-buffer)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (goto-char (point-max))
        (insert text)
        (goto-char (point-min))
        (let ((done nil)
              (last (point-min)))
          (while (not done)
            (goto-char last)
            (skip-chars-forward " \t\r\n")
            (setq last (point))
            (if (eobp)
                (setq done t)
              (let ((start (point)))
                (condition-case nil
                    (progn
                      (agentd--record conversation (agentd--read-json))
                      (setq last (point)))
                  (json-end-of-file
                   (goto-char start)
                   (setq done t))))))
          (delete-region (point-min) last))))))

(defun agentd--flush-partial (process)
  "Parse any JSON left in PROCESS's work buffer before discarding it."
  (let ((conversation (process-get process 'agentd-conversation))
        (buffer (process-get process 'agentd-buffer)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (goto-char (point-min))
        (skip-chars-forward " \t\r\n")
        (unless (eobp)
          (condition-case err
              (agentd--record conversation (agentd--read-json))
            (error
             (message "agentd: protocol error: %s"
                      (error-message-string err)))))))))

(defun agentd--process-sentinel (process _event)
  "Finish PROCESS and update its conversation."
  (let ((conversation (process-get process 'agentd-conversation))
        (buffer (process-get process 'agentd-buffer))
        (stderr-buffer (process-get process 'agentd-stderr-buffer)))
    (when (and conversation
               (eq process (agentd--conversation-process conversation))
               (memq (process-status process)
                     '(exit signal failed closed)))
      (agentd--flush-partial process)
      (let ((outcome (agentd--conversation-outcome conversation))
            (error-text (agentd--conversation-error conversation))
            (stderr (string-trim
                     (agentd--conversation-stderr conversation))))
        (setf (agentd--conversation-process conversation) nil
              (agentd--conversation-queued conversation) nil
              (agentd--conversation-outcome conversation) nil
              (agentd--conversation-error conversation) nil)
        (when (buffer-live-p buffer) (kill-buffer buffer))
        (when (buffer-live-p stderr-buffer)
          (kill-buffer stderr-buffer))
        (agentd--release-file-locks conversation)
        (agentd--update-mode-lines)
        (message "agentd: %s"
                 (cond
                  ((and outcome (not (member outcome '("complete" "running"))))
                   (if (and error-text (not (string-empty-p error-text)))
                       (format "prompt failed: %s" error-text)
                     (format "prompt %s" outcome)))
                  ((not (string-empty-p stderr)) stderr)
                  (t "prompt finished")))
        (agentd--start-next conversation)))))

(defun agentd--start-process (conversation command &optional context)
  "Start COMMAND as a JSONL process for CONVERSATION.
When CONTEXT is non-nil, write it to standard input as prompt context
before closing the input."
  (let* ((root (agentd--conversation-root conversation))
         (default-directory root)
         (stderr-buffer (generate-new-buffer " *agentd-stderr*"))
         (work-buffer (generate-new-buffer " *agentd-json*"))
         process)
    (condition-case err
        (progn
          (setf (agentd--conversation-stderr conversation) "")
          (setq process
                (make-process
                 :name (format "agentd:%s" root)
                 :buffer nil
                 :command command
                 :connection-type 'pipe
                 :coding 'utf-8
                 :noquery t
                 :stderr stderr-buffer
                 :filter #'agentd--process-filter
                 :sentinel #'agentd--process-sentinel))
          (process-put process 'agentd-conversation conversation)
          (process-put process 'agentd-buffer work-buffer)
          (process-put process 'agentd-stderr-buffer stderr-buffer)
          (set-process-query-on-exit-flag process nil)
          ;; `agentctl do' reads piped standard input as prompt context.  Send
          ;; it, then close our end so it sees EOF instead of waiting for more
          ;; input.
          (when context
            (process-send-string process context))
          (process-send-eof process)
          ;; Emacs creates a separate pipe process for `:stderr' whose buffer
          ;; is `stderr-buffer'.  It is alive while the command runs, so
          ;; `get-buffer-process' is non-nil here; attach a filter that
          ;; accumulates diagnostics on the conversation.  It becomes nil once
          ;; the command exits and the sentinel cleans up the buffer.
          (let ((stderr-process (get-buffer-process stderr-buffer)))
            (when stderr-process
              (process-put stderr-process 'agentd-conversation conversation)
              (set-process-filter
               stderr-process
               (lambda (proc text)
                 (let ((conv (process-get proc 'agentd-conversation)))
                   (setf (agentd--conversation-stderr conv)
                         (concat (agentd--conversation-stderr conv)
                                 text)))))))
          process)
      (error
       (when (buffer-live-p work-buffer) (kill-buffer work-buffer))
       (when (buffer-live-p stderr-buffer) (kill-buffer stderr-buffer))
       (when (process-live-p process) (delete-process process))
       (error "%s" (error-message-string err))))))

(defun agentd--run-arguments (conversation prompt)
  "Build `agentctl' arguments for PROMPT in CONVERSATION.
The first prompt of a conversation runs `do' to start a session; once a
session is known, later prompts run `do --continue' in the same directory."
  (let ((session (agentd--conversation-session conversation)))
    (append
     (list "do" "--json")
     (and session (not (string-empty-p session)) (list "--continue"))
     (list "--" prompt))))

(defun agentd--start-run (conversation prompt &optional context)
  "Run PROMPT asynchronously in CONVERSATION.
When CONTEXT is non-nil, pass it to the model as prompt context."
  (when (process-live-p (agentd--conversation-process conversation))
    (error "An agentd prompt is already running"))
  (agentd--release-file-locks conversation)
  (let ((context (and context
                      (not (string-empty-p (string-trim context)))
                      context)))
    (setf (agentd--conversation-outcome conversation) nil
          (agentd--conversation-error conversation) nil
          (agentd--conversation-queued conversation) nil)
    (condition-case err
        (let ((process
               (agentd--start-process
                conversation
                (cons agentd-do-program
                      (agentd--run-arguments conversation prompt))
                context)))
          (setf (agentd--conversation-process conversation) process)
          (agentd--update-mode-lines))
      (error
       (message "agentd: %s" (error-message-string err))
       (agentd--start-next conversation)))))


;;;; Queue

(defun agentd--queue-id-string (id)
  "Return queue entry ID as the short string shown in the UI."
  (if (stringp id) id (number-to-string id)))

(defun agentd--queue-entries ()
  "Return `tabulated-list-entries' for the current queue buffer.
A multi-line prompt is shown on one line so it stays in its table row."
  (mapcar (lambda (entry)
            (list (car entry)
                  (vector (agentd--queue-id-string (car entry))
                          (replace-regexp-in-string
                           "[ \t]*\n[ \t]*" " " (cdr entry)))))
          (agentd--conversation-pending agentd--buffer-conversation)))

(defun agentd--queue-refresh (conversation)
  "Redraw CONVERSATION's pending queue in its queue buffer."
  (let ((buffer (agentd--conversation-queue-buffer conversation)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (tabulated-list-print t))))
  (agentd--update-mode-lines))

(defun agentd--queue-entry-context (conversation id)
  "Return the context attached to queue entry ID in CONVERSATION."
  (cdr (assq id (agentd--conversation-pending-contexts conversation))))

(defun agentd--clear-queue-context (conversation id)
  "Forget the context attached to queue entry ID in CONVERSATION."
  (setf (agentd--conversation-pending-contexts conversation)
        (assq-delete-all id (agentd--conversation-pending-contexts conversation))))

(defun agentd--enqueue (conversation prompt &optional context)
  "Append PROMPT to CONVERSATION's queue and return its hidden id.
When CONTEXT is non-nil, keep it with PROMPT and send it to the model
when the prompt starts."
  (let ((id (1+ (agentd--conversation-next-queue-id conversation))))
    (setf (agentd--conversation-next-queue-id conversation) id
          (agentd--conversation-pending conversation)
          (append (agentd--conversation-pending conversation)
                  (list (cons id prompt))))
    (when (and context (not (string-empty-p (string-trim context))))
      (setf (agentd--conversation-pending-contexts conversation)
            (cons (cons id context)
                  (agentd--conversation-pending-contexts conversation))))
    (agentd--queue-refresh conversation)
    (message "agentd: prompt queued")
    id))

(defun agentd--start-next (conversation)
  "Start the first pending queue entry of CONVERSATION when idle."
  (unless (process-live-p (agentd--conversation-process conversation))
    (when (agentd--conversation-pending conversation)
      (let* ((old (agentd--conversation-pending conversation))
             (pending (cl-remove-if
                       (lambda (entry)
                         (string-empty-p (string-trim (cdr entry))))
                       old))
             (kept-ids (mapcar #'car pending)))
        ;; Drop blank entries together with the context attached to them.
        (dolist (entry old)
          (unless (memq (car entry) kept-ids)
            (agentd--clear-queue-context conversation (car entry))))
        (setf (agentd--conversation-pending conversation) pending)
        (let* ((entry (car pending))
               (prompt nil)
               (context nil))
          (when entry
            (let ((id (car entry)))
              (setq prompt (cdr entry)
                    context (agentd--queue-entry-context conversation id))
              (setf (agentd--conversation-pending conversation)
                    (delq entry pending))
              (agentd--clear-queue-context conversation id)))
          (agentd--queue-refresh conversation)
          (when prompt
            (agentd--start-run conversation prompt context)))))))

(defun agentd--submit-or-edit (conversation prompt &optional context)
  "Start PROMPT, or append it to CONVERSATION's queue while busy.
When CONTEXT is non-nil, send it to the model alongside the prompt."
  (when (string-empty-p (string-trim prompt))
    (user-error "Empty prompt"))
  (setq agentd--history
        (cons prompt (seq-take (delete prompt agentd--history)
                               (1- (max 1 agentd--prompt-history-limit)))))
  (if (process-live-p (agentd--conversation-process conversation))
      (agentd--enqueue conversation prompt context)
    (agentd--start-run conversation prompt context)))

(defvar agentd-queue-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "k") #'agentd-kill-entry)
    map)
  "Keymap for `agentd-queue-mode'.")

(define-derived-mode agentd-queue-mode tabulated-list-mode "Agentd-Queue"
  "Prompt queue of an agentd conversation.
Entries are stored in the conversation and displayed with `tabulated-list-mode'.
The ID column names an entry; `agentd-kill-entry' deletes the entry at point.
\\{agentd-queue-mode-map}"
  :interactive nil
  (setq tabulated-list-format [("ID" 4 t) ("Prompt" 0 nil)]
        tabulated-list-entries #'agentd--queue-entries
        tabulated-list-padding 0)
  (tabulated-list-init-header))

(defun agentd-kill-entry ()
  "Delete the queued prompt on the current line without submitting it."
  (declare (modes agentd-queue-mode))
  (interactive)
  (let* ((conversation (agentd--current-conversation))
         (id (tabulated-list-get-id))
         (entry (and id (assoc id (agentd--conversation-pending
                                   conversation)))))
    (unless entry (user-error "No queue entry at point"))
    (agentd--clear-queue-context conversation id)
    (setf (agentd--conversation-pending conversation)
          (delq entry (agentd--conversation-pending conversation)))
    (agentd--queue-refresh conversation)))

(defun agentd--make-queue-buffer (conversation)
  "Create and initialize CONVERSATION's queue buffer."
  (let ((buffer (get-buffer-create
                 (generate-new-buffer-name
                  (agentd--buffer-name
                   (agentd--conversation-root conversation) " queue")))))
    (with-current-buffer buffer
      (agentd-queue-mode)
      (setq agentd--buffer-conversation conversation
            default-directory (agentd--conversation-root conversation))
      (tabulated-list-print t))
    buffer))

(defun agentd--ensure-queue-buffer (conversation)
  "Return CONVERSATION's live queue buffer, creating it if needed."
  (unless (buffer-live-p (agentd--conversation-queue-buffer conversation))
    (setf (agentd--conversation-queue-buffer conversation)
          (agentd--make-queue-buffer conversation)))
  (agentd--conversation-queue-buffer conversation))


;;;; Mode line indication

(defvar agentd-mode)

(defun agentd--lighter ()
  "Return the mode-line lighter for `agentd-mode'."
  (when agentd-mode
    (let* ((root (agentd--directory-root default-directory))
           (conversation (and root (gethash root agentd--conversations))))
      (when conversation
        (let* ((status (agentd--conversation-status conversation))
               (locked agentd--locked)
               (text (concat " agentd:" status
                             (if locked ":locked" ""))))
          (propertize
           text
           'face (and locked 'warning)
           'help-echo
           (let ((model (agentd--conversation-model conversation))
                 (pending (length (agentd--conversation-pending conversation))))
             (concat (format "agentd conversation in %s: %s" root status)
                     (if model (format " (%s)" model) "")
                     (if (> pending 0)
                         (format "; %d queued" pending)
                       "")
                     (if locked
                         "\nThis buffer is read-only while the agent edits it."
                       "")))))))))

;;;###autoload
(define-minor-mode agentd-mode
  "Global minor mode showing agentd activity in the mode line.
In buffers whose project has an agentd conversation, the mode-line lighter
shows the conversation status: `running', `queued', or `idle', followed by
`:locked' while the buffer is locked read-only because the agent edits its
file."
  :global t
  :lighter (:eval (agentd--lighter))
  (force-mode-line-update t))


;;;; Commands

(defun agentd--region-context (start end root)
  "Return a context block for the current buffer's region START..END.
ROOT is the conversation root.  The block names the visited file or
buffer, the line range, the major mode, and whether the buffer has
unsaved modifications, followed by the selected text.  Return nil when
the region contains only whitespace."
  (let ((text (buffer-substring-no-properties start end)))
    (unless (string-empty-p (string-trim text))
      (let* ((file buffer-file-name)
             (source (if file
                         (if (and root (file-in-directory-p file root))
                             (file-relative-name file root)
                           (expand-file-name file))
                       (format "buffer %s" (buffer-name))))
             (start-line (save-restriction
                           (widen)
                           (line-number-at-pos start)))
             (end-line (save-restriction
                         (widen)
                         (line-number-at-pos
                          (if (> end start) (1- end) start))))
             (range (if (= start-line end-line)
                        (format "line %d" start-line)
                      (format "lines %d-%d" start-line end-line)))
             (attributes
              (string-join
               (delq nil
                     (list range
                           (and major-mode (symbol-name major-mode))
                           (and (buffer-modified-p) "unsaved changes")))
               ", ")))
        (format "Region from %s (%s), provided as context:\n\n%s"
                source attributes text)))))

;;;###autoload
(defun agentd-do (prompt &optional directory context)
  "Submit PROMPT to the agentd daemon for DIRECTORY, or queue it when busy.
When CONTEXT is non-nil, pass it to the model alongside the prompt.
Interactively, read PROMPT from the minibuffer and, when the region is
active, send the contents of the region as context naming its visited
file or buffer, line range, major mode, and whether it has unsaved
changes.  Without a prefix argument use the current project's root, else
`default-directory'.  With a prefix argument, prompt for a project."
  (interactive
   (let* ((source (current-buffer))
          (region (and (use-region-p)
                       (cons (region-beginning) (region-end))))
          (directory (agentd--default-root nil current-prefix-arg))
          (context (and region
                        (with-current-buffer source
                          (agentd--region-context
                           (car region) (cdr region) directory))))
          (prompt (read-from-minibuffer
                   "Agentd prompt (C-q C-j for newline): "
                   nil nil nil 'agentd--history)))
     (list prompt directory context)))
  (let* ((root (agentd--canonical (or directory (agentd--default-root))))
         (conversation (agentd--conversation-for-command root)))
    (agentd--submit-or-edit conversation prompt context)))

;;;###autoload
(defun agentd-queue (&optional directory)
  "Show the pending prompt queue for DIRECTORY.
Interactively, use the current project's root, else `default-directory'.
With a prefix argument, prompt for a project."
  (interactive (list (agentd--default-root nil current-prefix-arg)))
  (let* ((root (agentd--canonical (or directory (agentd--default-root))))
         (conversation (agentd--conversation-for-command root)))
    (agentd--ensure-queue-buffer conversation)
    (agentd--queue-refresh conversation)
    (display-buffer (agentd--conversation-queue-buffer conversation))
    conversation))

(provide 'agentd)
;;; agentd.el ends here
