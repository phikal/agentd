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

(defun agentd--default-root (&optional directory prefix)
  "Return the directory for an agentd command in DIRECTORY.
With PREFIX non-nil, prompt for a project instead of resolving one.
Otherwise prefer the current project's root, then DIRECTORY itself."
  (if prefix
      (agentd--canonical (project-prompt-project-dir))
    (let ((directory (agentd--canonical (or directory default-directory))))
      (or (agentd--project-root directory)
          directory))))


;;;; Conversations

(cl-defstruct (agentd--entry (:constructor agentd--make-entry))
  "A prompt waiting in a conversation's queue.
ID names the entry in the queue buffer, PROMPT is the text to submit, and
CONTEXT is the optional prompt context sent alongside it."
  id
  prompt
  context)

(cl-defstruct (agentd--conversation (:constructor agentd--make-conversation))
  "An agentd conversation rooted at ROOT.
ROOT is a canonical directory name with a trailing slash.  QUEUE-BUFFER
is the tabulated prompt queue.  SESSION holds the session id from the
last agentd record.  PROCESS is the running client process, QUEUED is
non-nil while the daemon has queued that process behind another run,
PENDING is an ordered list of `agentd--entry' queue entries,
NEXT-QUEUE-ID the next queue id, STDERR accumulates diagnostics, OUTCOME
and ERROR hold the last result, and LOCKS records the file buffers locked
while the agent edits them."
  root
  (queue-buffer nil)
  (session nil)
  (process nil)
  (queued nil)
  (pending nil)
  (next-queue-id 0)
  (stderr "")
  (outcome nil)
  (error nil)
  (locks nil))

(defvar agentd--conversations (make-hash-table :test #'equal)
  "Map canonical project roots to their `agentd--conversation' structs.")

(defvar agentd--history nil
  "Prompt history for `agentctl do', newest first.")

(defun agentd--buffer-name (root suffix)
  "Return the buffer name for ROOT with SUFFIX."
  (format "*agentd%s: %s*" suffix (abbreviate-file-name root)))

(defun agentd--conversation (&optional root create)
  "Return the conversation for ROOT, or for `default-directory'.
With CREATE non-nil, create the conversation when it does not exist yet."
  (let ((root (agentd--canonical (or root default-directory))))
    (or (gethash root agentd--conversations)
        (and create
             (puthash root (agentd--make-conversation :root root)
                      agentd--conversations)))))

(defun agentd--conversation-status (conversation)
  "Return the status string for CONVERSATION."
  (when conversation
    (cond
     ((agentd--conversation-queued conversation) "queued")
     ((process-live-p (agentd--conversation-process conversation)) "running")
     ((agentd--conversation-pending conversation) "queued")
     (t "idle"))))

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
contents are never changed: it is made read-only.  A buffer with unsaved
user edits is left unlocked so the user can keep editing it."
  (let* ((file (expand-file-name path (agentd--conversation-root conversation)))
         (buffer (find-buffer-visiting file)))
    (when (and agentd-lock-file-buffers buffer
               (not (agentd--find-lock conversation buffer))
               (not (buffer-local-value 'agentd--locked buffer)))
      (if (buffer-modified-p buffer)
          (message "agentd: %s has unsaved changes; leaving it unlocked"
                   (buffer-name buffer))
        (with-current-buffer buffer
          (push (cons buffer buffer-read-only)
                (agentd--conversation-locks conversation))
          (setq buffer-read-only t
                agentd--locked t)
          (force-mode-line-update t)
          (message "agentd: locked %s while the agent edits it"
                   (buffer-name buffer)))))))

(defun agentd--release-file-locks (conversation)
  "Restore buffers locked by CONVERSATION and revert clean external changes."
  (dolist (lock (agentd--conversation-locks conversation))
    (let ((buffer (car lock))
          (read-only (cdr lock)))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (let ((modified (buffer-modified-p)))
            (setq buffer-read-only nil)
            (when (and (not modified)
                       (not (verify-visited-file-modtime buffer)))
              (revert-buffer :ignore-auto :no-confirm t))
            (setq buffer-read-only read-only
                  agentd--locked nil)
            (force-mode-line-update))))))
  (setf (agentd--conversation-locks conversation) nil))


;;;; Processes and records

(defun agentd--read-json (line)
  "Parse JSONL LINE as an alist."
  (json-parse-string line
                     :object-type 'alist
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
Track the session and the result for the mode line, note when the daemon
queues the prompt, and lock visited file buffers before the agent edits
them."
  (pcase (alist-get 'type record)
    ("session"
     (let ((id (alist-get 'id record)))
       (when (and id (not (string-empty-p id)))
         (setf (agentd--conversation-session conversation) id))
       (setf (agentd--conversation-queued conversation) nil)
       (force-mode-line-update t)))
    ("result"
     (let ((outcome (or (alist-get 'outcome record) "error"))
           (error-text (alist-get 'error record))
           (session-id (alist-get 'session_id record)))
       (when (and session-id (not (string-empty-p session-id)))
         (setf (agentd--conversation-session conversation) session-id))
       (setf (agentd--conversation-outcome conversation) outcome
             (agentd--conversation-error conversation) error-text
             (agentd--conversation-queued conversation) nil)
       (force-mode-line-update t)))
    ("queued"
     (let ((ahead (or (alist-get 'ahead record) 1)))
       (setf (agentd--conversation-queued conversation) t)
       (message "agentd: queued (%d %s ahead)" ahead
                (if (= ahead 1) "run" "runs"))
       (force-mode-line-update t)))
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

(defun agentd--record-line (conversation line)
  "Process the JSONL LINE for CONVERSATION."
  (unless (string-empty-p (string-trim line))
    (condition-case err
        (agentd--record conversation (agentd--read-json line))
      (error
       (message "agentd: protocol error: %s" (error-message-string err))))))

(defun agentd--process-filter (process text)
  "Consume JSONL TEXT from PROCESS and process its records.
An incomplete final line stays in PROCESS until more output arrives."
  (let* ((conversation (process-get process 'agentd-conversation))
         (lines (split-string
                 (concat (process-get process 'agentd-partial) text)
                 "\n"))
         (partial (car (last lines))))
    (process-put process 'agentd-partial partial)
    (dolist (line (butlast lines))
      (agentd--record-line conversation line))))

(defun agentd--stderr-filter (process text)
  "Accumulate TEXT from PROCESS's standard error on its conversation."
  (let ((conversation (process-get process 'agentd-conversation)))
    (setf (agentd--conversation-stderr conversation)
          (concat (agentd--conversation-stderr conversation) text))))

(defun agentd--process-sentinel (process _event)
  "Finish PROCESS and update its conversation."
  (let ((conversation (process-get process 'agentd-conversation))
        (stderr-buffer (process-get process 'agentd-stderr-buffer)))
    (when (and conversation
               (eq process (agentd--conversation-process conversation))
               (memq (process-status process) '(exit signal failed closed)))
      (let ((outcome (agentd--conversation-outcome conversation))
            (error-text (agentd--conversation-error conversation))
            (stderr (string-trim
                     (agentd--conversation-stderr conversation))))
        (setf (agentd--conversation-process conversation) nil
              (agentd--conversation-queued conversation) nil
              (agentd--conversation-outcome conversation) nil
              (agentd--conversation-error conversation) nil)
        (when (buffer-live-p stderr-buffer)
          (kill-buffer stderr-buffer))
        (agentd--release-file-locks conversation)
        (force-mode-line-update t)
        (message "agentd: %s"
                 (cond
                  ((and outcome (not (equal outcome "complete")))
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
          (process-put process 'agentd-partial "")
          (process-put process 'agentd-stderr-buffer stderr-buffer)
          (set-process-query-on-exit-flag process nil)
          ;; `agentctl do' reads piped standard input as prompt context.  Send
          ;; it, then close our end so it sees EOF instead of waiting for more
          ;; input.
          (when context
            (process-send-string process context))
          (process-send-eof process)
          ;; Emacs creates a separate pipe process for `:stderr' whose buffer
          ;; is `stderr-buffer'.  Attach a filter that accumulates diagnostics
          ;; on the conversation; the buffer becomes process-free once the
          ;; command exits and the sentinel cleans it up.
          (let ((stderr-process (get-buffer-process stderr-buffer)))
            (when stderr-process
              (process-put stderr-process 'agentd-conversation conversation)
              (set-process-filter stderr-process #'agentd--stderr-filter)))
          process)
      (error
       (when (buffer-live-p stderr-buffer) (kill-buffer stderr-buffer))
       (when (process-live-p process) (delete-process process))
       (error "%s" (error-message-string err))))))

(defun agentd--run-arguments (conversation prompt)
  "Build `agentctl' arguments for PROMPT in CONVERSATION.
The first prompt of a conversation runs `do' to start a session; once a
session is known, later prompts run `do --continue' in the same directory."
  (append (list "do" "--json")
          (and (agentd--conversation-session conversation) (list "--continue"))
          (list "--" prompt)))

(defun agentd--start-run (conversation prompt &optional context)
  "Run PROMPT asynchronously in CONVERSATION.
When CONTEXT is non-nil, pass it to the model as prompt context."
  (agentd--release-file-locks conversation)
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
        (force-mode-line-update t))
    (error
     (message "agentd: %s" (error-message-string err))
     (agentd--start-next conversation))))


;;;; Queue

(defun agentd--queue-entries ()
  "Return `tabulated-list-entries' for the current queue buffer.
A multi-line prompt is shown on one line so it stays in its table row."
  (mapcar (lambda (entry)
            (list (agentd--entry-id entry)
                  (vector (number-to-string (agentd--entry-id entry))
                          (replace-regexp-in-string
                           "[ \t]*\n[ \t]*" " " (agentd--entry-prompt entry)))))
          (agentd--conversation-pending (agentd--conversation))))

(defun agentd--queue-refresh (conversation)
  "Redraw CONVERSATION's pending queue in its queue buffer."
  (let ((buffer (agentd--conversation-queue-buffer conversation)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (tabulated-list-print t))))
  (force-mode-line-update t))

(defun agentd--enqueue (conversation prompt &optional context)
  "Append PROMPT to CONVERSATION's queue and return its id.
When CONTEXT is non-nil, keep it with PROMPT and send it to the model
when the prompt starts."
  (let ((id (1+ (agentd--conversation-next-queue-id conversation))))
    (setf (agentd--conversation-next-queue-id conversation) id
          (agentd--conversation-pending conversation)
          (append (agentd--conversation-pending conversation)
                  (list (agentd--make-entry :id id :prompt prompt
                                            :context context))))
    (agentd--queue-refresh conversation)
    (message "agentd: prompt queued")
    id))

(defun agentd--start-next (conversation)
  "Start the first pending queue entry of CONVERSATION when idle."
  (when (and (agentd--conversation-pending conversation)
             (not (process-live-p (agentd--conversation-process conversation))))
    (let* ((pending (cl-remove-if
                     (lambda (entry)
                       (string-empty-p
                        (string-trim (agentd--entry-prompt entry))))
                     (agentd--conversation-pending conversation)))
           (entry (car pending)))
      (setf (agentd--conversation-pending conversation) (cdr pending))
      (agentd--queue-refresh conversation)
      (when entry
        (agentd--start-run conversation
                           (agentd--entry-prompt entry)
                           (agentd--entry-context entry))))))

(defun agentd--submit (conversation prompt &optional context)
  "Start PROMPT, or append it to CONVERSATION's queue while busy.
When CONTEXT is non-nil, send it to the model alongside the prompt."
  (when (string-empty-p (string-trim prompt))
    (user-error "Empty prompt"))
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
  (let* ((conversation (agentd--conversation))
         (id (tabulated-list-get-id))
         (pending (and conversation
                       (agentd--conversation-pending conversation)))
         (entry (and id pending
                     (cl-find-if (lambda (entry)
                                   (eql id (agentd--entry-id entry)))
                                 pending))))
    (unless entry (user-error "No queue entry at point"))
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
      (setq default-directory (agentd--conversation-root conversation)))
    buffer))


;;;; Mode line indication

(defvar agentd-mode)

(defun agentd--lighter ()
  "Return the mode-line lighter for `agentd-mode'."
  (when agentd-mode
    (let* ((root (agentd--directory-root default-directory))
           (conversation (and root (agentd--conversation root))))
      (when conversation
        (let* ((status (agentd--conversation-status conversation))
               (locked agentd--locked)
               (text (concat " agentd:" status
                             (if locked ":locked" ""))))
          (propertize
           text
           'face (and locked 'warning)
           'help-echo
           (format "agentd: %s in %s%s" status root
                   (if locked
                       "; this buffer is read-only while the agent edits it"
                     ""))))))))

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
         (conversation (agentd--conversation root t)))
    (agentd--submit conversation prompt context)))

;;;###autoload
(defun agentd-queue (&optional directory)
  "Show the pending prompt queue for DIRECTORY.
Interactively, use the current project's root, else `default-directory'.
With a prefix argument, prompt for a project."
  (interactive (list (agentd--default-root nil current-prefix-arg)))
  (let* ((root (agentd--canonical (or directory (agentd--default-root))))
         (conversation (agentd--conversation root t)))
    (unless (buffer-live-p (agentd--conversation-queue-buffer conversation))
      (setf (agentd--conversation-queue-buffer conversation)
            (agentd--make-queue-buffer conversation)))
    (agentd--queue-refresh conversation)
    (display-buffer (agentd--conversation-queue-buffer conversation))))

(provide 'agentd)
;;; agentd.el ends here
