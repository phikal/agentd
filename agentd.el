;;; agentd.el --- Emacs client for agentd  -*- lexical-binding: t; -*-

;; Version: 0
;; Package-Requires: ((emacs "28.1") (compat "31") (project "0.9"))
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
;; `agentd-new' opens a conversation for the current project, `agentd-do'
;; submits or queues a prompt, `agentd-queue' edits pending prompts, and
;; `agentd-attach' opens a transcript attached to a daemon run.
;; `agentd-mode' is a global minor mode whose mode-line lighter shows when
;; a running daemon owns the current directory and which models it has
;; recently run.  It also binds `agentd-command-map' under
;; `agentd-keymap-prefix' (default `C-c C-a').
;;
;; Without a prefix argument, `agentd-new', `agentd-do', and `agentd-queue'
;; use the running daemon owning `default-directory', else the current
;; project's root, else `default-directory'.  With a prefix argument,
;; `agentd-do' prompts for the exact daemon, while the other commands prompt
;; for a project.
;;
;; The client is local: it talks to daemons running on the same machine and
;; does not support Tramp directories.

;;; Code:

(require 'cl-lib)
(require 'compat)
(require 'json)
(require 'project)
(require 'seq)
(require 'subr-x)
(require 'tabulated-list)

(defgroup agentd nil
  "Emacs client for the agentd daemon."
  :group 'tools
  :prefix "agentd-")

(defcustom agentd-do-program "agentd-do"
  "Executable used to submit prompts."
  :type 'string)

(defcustom agentd-agentctl-program "agentctl"
  "Executable used for administration.
Assume it is on PATH alongside `agentd-do-program'."
  :type 'string)

(defcustom agentd-lock-file-buffers t
  "Temporarily make visited file buffers read-only while the agent edits them."
  :type 'boolean)

(defcustom agentd-keymap-prefix "C-c C-a"
  "Prefix key for `agentd-command-map' in `agentd-mode'.
The value is a key sequence string as accepted by `kbd'."
  :type 'string)

(defconst agentd--prompt-history-limit 100
  "Maximum number of submitted prompts retained for completion.")

(defvar agentd-mode)

(defvar agentd--conversations (make-hash-table :test #'equal)
  "Map canonical project roots to their `agentd--conversation' structs.")

(defvar agentd--attachments nil
  "List of conversations created by `agentd-attach' for daemon runs.")

(defvar agentd--daemons (make-hash-table :test #'equal)
  "Map canonical daemon roots to recently run model names.
Each value is a list of model or provider strings, newest first.  The
table is rebuilt by `agentd--refresh'.")

(defvar agentd--history nil
  "Prompt history for `agentd-do', newest first.")

(defvar-local agentd--buffer-conversation nil
  "Conversation whose transcript or queue is shown by this buffer.
Set in agentd transcript and queue buffers so commands work even when the
buffer's `default-directory' is not the conversation root, and for attached
conversations that are not in `agentd--conversations'.")

(defvar-local agentd--locked nil
  "Non-nil while this buffer is temporarily locked read-only by agentd.")

(defvar agentd--bound-prefix nil
  "Prefix key currently installed in `agentd-mode-map', or nil.")

(cl-defstruct (agentd--conversation (:constructor agentd--make-conversation))
  "An agentd conversation rooted at ROOT.
ROOT is a canonical directory name with a trailing slash.  BUFFER is the
transcript buffer and QUEUE-BUFFER the tabulated prompt queue.  SESSION,
PROVIDER, MODEL, and EFFORT hold the session values from the last agentd
record; SELECTED-PROVIDER, -MODEL, and -EFFORT hold explicit choices for the
next prompt.  PROCESS is the running client process, RUN-ID the last run
id, PENDING an ordered list of (ID . PROMPT) queue entries, NEXT-QUEUE-ID
the next hidden queue id, STDERR accumulated diagnostics, and LOCKS the
file buffers temporarily locked while the agent edits them."
  root buffer queue-buffer
  (session nil)
  (provider nil)
  (model nil)
  (effort nil)
  (selected-provider nil)
  (selected-model nil)
  (selected-effort nil)
  (process nil)
  (run-id nil)
  (pending nil)
  (next-queue-id 0)
  (stderr "")
  (locks nil))

;;;; directories and daemon discovery

(defun agentd--buffer-name (root suffix)
  "Return the buffer name for ROOT with SUFFIX."
  (format "*agentd%s: %s*" suffix (abbreviate-file-name root)))

(defun agentd--canonical (directory)
  "Return DIRECTORY as an absolute local directory name with trailing slash.
Local symlinks are resolved with `file-truename' so names match the daemon's
canonical roots.  Remote directories are not supported."
  (file-name-as-directory (file-truename (expand-file-name directory))))

(defun agentd--agentctl (arguments directory function)
  "Run agentctl with ARGUMENTS in DIRECTORY and call FUNCTION on each record.
ARGS is a list whose first element is the agentctl subcommand.  `--json'
is inserted after the subcommand.  Signal an error with agentctl's
diagnostics when it exits unsuccessfully."
  (let* ((default-directory (agentd--canonical directory))
         (output (generate-new-buffer " *agentd-agentctl-output*"))
         (errors (make-temp-file "agentd-agentctl-errors-"))
         (status nil))
    (unwind-protect
        (progn
          (setq status
                (apply #'process-file
                       agentd-agentctl-program nil (list output errors) nil
                       (append (list (car arguments) "--json")
                               (cdr arguments))))
          (unless (and (integerp status) (zerop status))
            (let ((text (string-trim
                         (concat
                          (with-temp-buffer
                            (insert-file-contents errors)
                            (buffer-string))
                          (with-current-buffer output
                            (buffer-string))))))
              (error "agentctl %s: %s"
                     (string-join arguments " ")
                     (if (string-empty-p text)
                         (format "exit status %s" status)
                       text))))
          (with-current-buffer output
            (goto-char (point-min))
            (let ((done nil))
              (while (not done)
                (skip-chars-forward " \t\r\n")
                (if (eobp)
                    (setq done t)
                  (funcall function
                           (json-parse-buffer :object-type 'alist
                                              :array-type 'list
                                              :null-object nil
                                              :false-object nil)))))))
      (when (buffer-live-p output) (kill-buffer output))
      (when (file-exists-p errors) (delete-file errors)))))

(defun agentd--running-daemons ()
  "Return the canonical roots of the running agentd daemons."
  (let (roots)
    (agentd--agentctl '("list") default-directory
      (lambda (record)
        (let ((root (alist-get 'root record)))
          (when root (push (agentd--canonical root) roots)))))
    (nreverse roots)))

(defun agentd--recent-models (root)
  "Return the models recently run by the agentd daemon rooted at ROOT."
  (let (models)
    (agentd--agentctl '("queue") root
      (lambda (record)
        (let ((name (or (alist-get 'model record)
                        (alist-get 'provider record))))
          (when (and name (not (string-empty-p name)))
            (push name models)))))
    (cl-remove-duplicates (nreverse models) :test #'equal :from-end t)))

(defun agentd--refresh ()
  "Refresh `agentd--daemons' from agentctl and redraw mode lines."
  (clrhash agentd--daemons)
  (dolist (root (ignore-errors (agentd--running-daemons)))
    (puthash root (ignore-errors (agentd--recent-models root)) agentd--daemons))
  (force-mode-line-update t))

(defun agentd--daemon-root (&optional directory)
  "Return the canonical root of the closest cached daemon owning DIRECTORY.
Refresh `agentd--daemons' with `agentd--refresh' before relying on this."
  (let* ((directory (agentd--canonical (or directory default-directory)))
         (found (locate-dominating-file
                 directory
                 (lambda (dir)
                   (not (eq 'missing
                            (gethash (agentd--canonical dir)
                                     agentd--daemons 'missing)))))))
    (and found (agentd--canonical found))))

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

(defun agentd--read-daemon (&optional directory)
  "Prompt for the agentd daemon directory to use.
DIRECTORY is the default when no daemon choices are available."
  (let* ((default (or directory (agentd--default-root)))
         (roots (ignore-errors (agentd--running-daemons)))
         (choices (mapcar #'abbreviate-file-name roots))
         (abbrev (abbreviate-file-name default)))
    (if choices
        (agentd--canonical
         (completing-read (format-prompt "Agentd daemon" abbrev)
                          choices nil nil nil nil abbrev))
      (read-directory-name "Agentd daemon: " default default t))))

(defun agentd--default-root (&optional directory prefix prompt)
  "Return the directory for an agentd command in DIRECTORY.
With PREFIX non-nil, call PROMPT (default `agentd--read-project') instead of
resolving a daemon or project root.  Otherwise prefer the cached daemon
owning DIRECTORY, then the current project's root, then DIRECTORY itself."
  (if prefix
      (funcall (or prompt #'agentd--read-project) directory)
    (let ((directory (agentd--canonical (or directory default-directory))))
      (ignore-errors (agentd--refresh))
      (or (agentd--daemon-root directory)
          (agentd--project-root directory)
          directory))))

;;;; mode line and global command map

(defun agentd--lighter ()
  "Return the mode-line lighter for `agentd-mode'."
  (when agentd-mode
    (let* ((root (agentd--daemon-root))
           (models (and root (gethash root agentd--daemons))))
      (when (or root agentd--locked)
        (let ((text (concat " agentd"
                            (when models
                              (format ":%s%s"
                                      (mapconcat #'identity
                                                 (seq-take models 2) ",")
                                      (if (> (length models) 2)
                                          (format "+%d" (- (length models) 2))
                                        "")))
                            (when agentd--locked ":locked"))))
          (propertize text
                      'help-echo
                      (concat (if root
                                  (format "agentd daemon %s" root)
                                "agentd")
                              (when models
                                (concat "\nmodels: "
                                        (string-join models ", "))))
                      'face (and agentd--locked 'warning)))))))

(defvar-keymap agentd-command-map
  :doc "Global agentd command map, bound under `agentd-keymap-prefix'."
  :prefix 'agentd-command-map
  "n" #'agentd-new
  "d" #'agentd-do
  "q" #'agentd-queue
  "a" #'agentd-attach
  "p" #'agentd-select-provider
  "m" #'agentd-select-model
  "e" #'agentd-select-effort
  "i" #'agentd-interrupt
  "r" #'agentd-refresh
  "s" #'agentd-shutdown)

(defvar agentd-mode-map (make-sparse-keymap)
  "Keymap for `agentd-mode'.")

;;;###autoload
(define-minor-mode agentd-mode
  "Track agentd daemons for the directories Emacs visits.
The mode line indicates the owning daemon and its recently run models, and
`agentd-command-map' is bound under `agentd-keymap-prefix'.  No polling is
performed; the cache is refreshed when the mode is enabled and after runs
or commands complete."
  :global t
  :keymap agentd-mode-map
  :lighter (:eval (agentd--lighter))
  (if agentd-mode
      (progn
        (unless (equal agentd--bound-prefix agentd-keymap-prefix)
          (when agentd--bound-prefix
            (define-key agentd-mode-map (kbd agentd--bound-prefix) nil))
          (keymap-set agentd-mode-map (kbd agentd-keymap-prefix)
                      'agentd-command-map)
          (setq agentd--bound-prefix agentd-keymap-prefix))
        (agentd--refresh))
    (clrhash agentd--daemons)))

;;;; conversations and transcripts

(defun agentd--conversation (&optional root)
  "Return the conversation for ROOT, or for `default-directory'."
  (gethash (agentd--canonical (or root default-directory))
           agentd--conversations))

(defun agentd--current-conversation ()
  "Return the conversation of this buffer or of `default-directory'."
  (or (and agentd--buffer-conversation
           (buffer-live-p
            (agentd--conversation-buffer agentd--buffer-conversation))
           agentd--buffer-conversation)
      (agentd--conversation)
      (error "No agentd conversation for this directory")))

(defun agentd--conversation-status (conversation)
  "Return the mode-line status string for CONVERSATION."
  (if (not conversation)
      ""
    (let ((pending (length (agentd--conversation-pending conversation)))
          (run-id (agentd--conversation-run-id conversation)))
      (concat (if (process-live-p (agentd--conversation-process conversation))
                  ":running"
                ":idle")
              (if (agentd--conversation-session conversation) " resumed" "")
              (if (> pending 0) (format " queued:%d" pending) "")
              (if run-id
                  (format " run:%s"
                          (substring run-id 0 (min 8 (length run-id))))
                "")))))

(defun agentd--update-mode-lines (conversation)
  "Refresh the mode lines of CONVERSATION's transcript and queue buffers."
  (dolist (buffer (list (agentd--conversation-buffer conversation)
                        (agentd--conversation-queue-buffer conversation)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (force-mode-line-update)))))

(defface agentd-user
  '((t :weight bold))
  "Face for user prompts in agentd transcripts."
  :group 'agentd)

(defface agentd-assistant
  '((t :weight bold :foreground "cyan"))
  "Face for assistant text in agentd transcripts."
  :group 'agentd)

(defface agentd-tool-call
  '((t :inherit font-lock-function-name-face))
  "Face for tool call summaries in agentd transcripts."
  :group 'agentd)

(defface agentd-tool-output
  '((t :inherit shadow))
  "Face for tool output in agentd transcripts."
  :group 'agentd)

(defface agentd-notice
  '((t :inherit shadow))
  "Face for status notices in agentd transcripts."
  :group 'agentd)

(defvar-local agentd--transcript-calls nil
  "Map tool call ids to markers at their summary lines in this transcript.")

(defun agentd--one-line (text)
  "Return TEXT with its line breaks replaced by spaces."
  (replace-regexp-in-string "[\n\r]" " " text))

(defun agentd--gutter-lines (output)
  "Return OUTPUT with a tab prefixed to every line, like agentd-shell.
A single trailing newline in OUTPUT is not turned into an empty row."
  (let ((lines (split-string output "\n")))
    (when (and lines (string-empty-p (car (last lines))))
      (setq lines (butlast lines)))
    (mapconcat (lambda (line) (concat "\t" line)) lines "\n")))

(defun agentd--insert (conversation text &optional face)
  "Append TEXT to CONVERSATION's transcript with FACE and return its bounds.
Return (START END) when TEXT was inserted, otherwise nil.  When FACE is
non-nil it is applied to all of TEXT."
  (let ((buffer (agentd--conversation-buffer conversation))
        bounds)
    (when (and (buffer-live-p buffer) (not (string-empty-p text)))
      (with-current-buffer buffer
        (let ((inhibit-read-only t)
              (window (get-buffer-window buffer)))
          (save-excursion
            (goto-char (point-max))
            (let ((start (point)))
              (insert text)
              (when face
                (put-text-property start (point) 'face face))
              (setq bounds (list start (point)))))
          (when window
            (set-window-point window (point-max)))))
      bounds)))

(defun agentd--line (conversation text &optional face)
  "Append TEXT to CONVERSATION's transcript as a complete line with FACE."
  (agentd--insert conversation
                   (if (string-suffix-p "\n" text) text (concat text "\n"))
                   face))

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

(defun agentd--tool-detail (name arguments arguments-json)
  "Summarize ARGUMENTS or ARGUMENTS-JSON for a tool called NAME.
Like agentd-shell, prefer the command of bash, the path of the file tools,
and the id of wait, falling back to the raw JSON text on one line."
  (let ((value (and arguments
                    (pcase name
                      ("bash" (gethash "command" arguments))
                      ((or "read" "write" "edit") (gethash "path" arguments))
                      ("wait" (gethash "id" arguments))))))
    (agentd--one-line (if (stringp value) value arguments-json))))

(defun agentd--insert-tool-call (conversation line call-id)
  "Append tool call LINE to CONVERSATION and remember CALL-ID's position.
The call line is remembered so its output can be linked to the foldable
region when the tool result arrives."
  (let ((bounds (agentd--insert conversation (concat line "\n")
                                 'agentd-tool-call)))
    (when (and bounds call-id (not (string-empty-p call-id)))
      (with-current-buffer (agentd--conversation-buffer conversation)
        (unless (hash-table-p agentd--transcript-calls)
          (setq-local agentd--transcript-calls (make-hash-table :test #'equal)))
        (puthash call-id (copy-marker (car bounds))
                 agentd--transcript-calls)))
    bounds))

(defun agentd--insert-tool-output (conversation call-id output)
  "Append tool OUTPUT for CALL-ID to CONVERSATION as foldable text.
The output is tab-indented like agentd-shell and starts unfolded; the
overlay covering it is linked from the call line when CALL-ID is known."
  (let ((buffer (agentd--conversation-buffer conversation)))
    (when (buffer-live-p buffer)
      (let ((bounds (agentd--insert conversation
                                    (concat (agentd--gutter-lines output) "\n")
                                    'agentd-tool-output)))
        (when bounds
          (with-current-buffer buffer
            (let ((overlay (make-overlay (car bounds) (cadr bounds))))
              (overlay-put overlay 'agentd-fold t)
              (overlay-put overlay 'help-echo "TAB folds or unfolds this output")
              (when (and call-id (not (string-empty-p call-id))
                         (hash-table-p agentd--transcript-calls))
                (let ((marker (gethash call-id agentd--transcript-calls)))
                  (when (and (markerp marker)
                             (eq (marker-buffer marker) buffer))
                    (let ((inhibit-read-only t))
                      (save-excursion
                        (goto-char marker)
                        (add-text-properties
                         (line-beginning-position) (line-end-position)
                         (list 'agentd-fold overlay
                               'help-echo "TAB folds or unfolds this output"))))))))))))))

(defun agentd--fold-overlay-at-point ()
  "Return the tool output fold overlay at point, or nil."
  (or (cl-some (lambda (overlay)
                 (and (overlay-get overlay 'agentd-fold) overlay))
               (overlays-at (point)))
      (get-text-property (point) 'agentd-fold)
      (and (> (point) (point-min))
           (get-text-property (1- (point)) 'agentd-fold))))

(defun agentd-fold-toggle ()
  "Fold or unfold the tool output at point."
  (declare (modes agentd-transcript-mode))
  (interactive)
  (let ((overlay (agentd--fold-overlay-at-point)))
    (unless (overlayp overlay)
      (user-error "No tool output to fold here"))
    (if (overlay-get overlay 'invisible)
        (progn
          (overlay-put overlay 'invisible nil)
          (overlay-put overlay 'after-string nil))
      (let* ((lines (count-lines (overlay-start overlay)
                                 (overlay-end overlay)))
             (label (if (= lines 1) "line" "lines")))
        (overlay-put overlay 'invisible t)
        (overlay-put overlay 'after-string
                     (propertize (format "\t... %d %s folded\n" lines label)
                                 'face 'agentd-tool-output))))))

(defun agentd--record (conversation record)
  "Render one agentd JSON RECORD in CONVERSATION.
The transcript mirrors agentd-shell: assistant text is highlighted, user
prompts start with \"> \", tool calls are shown as \"[name] summary\", and
tool output is tab-indented and foldable."
  (pcase (alist-get 'type record)
    ("session"
     (let ((id (alist-get 'id record))
           (provider (alist-get 'provider record))
           (model (alist-get 'model record))
           (effort (alist-get 'effort record)))
       (setf (agentd--conversation-session conversation)
             (and id (not (string-empty-p id)) id)
             (agentd--conversation-provider conversation)
             (and provider (not (string-empty-p provider)) provider)
             (agentd--conversation-model conversation)
             (and model (not (string-empty-p model)) model)
             (agentd--conversation-effort conversation)
             (and effort (not (string-empty-p effort)) effort))
       (agentd--update-mode-lines conversation)))
    ("result"
     (let ((outcome (or (alist-get 'outcome record) "error"))
           (run-id (alist-get 'run_id record))
           (session-id (alist-get 'session_id record))
           (provider (alist-get 'provider record))
           (model (alist-get 'model record)))
       (setf (agentd--conversation-run-id conversation) run-id
             (agentd--conversation-session conversation)
             (or (and session-id (not (string-empty-p session-id)) session-id)
                 (agentd--conversation-session conversation))
             (agentd--conversation-provider conversation)
             (or (and provider (not (string-empty-p provider)) provider)
                 (agentd--conversation-provider conversation))
             (agentd--conversation-model conversation)
             (or (and model (not (string-empty-p model)) model)
                 (agentd--conversation-model conversation)))
       (pcase outcome
         ((or "complete" "running") nil)
         ("interrupted"
          (agentd--line conversation "[interrupted]" 'warning))
         ("max_turns"
          (agentd--line conversation "[max_turns]" 'warning))
         (_
          (agentd--line conversation
                         (concat "error: "
                                 (or (alist-get 'error record) "run failed"))
                         'error)))
       (agentd--update-mode-lines conversation)))
    ("queued"
     (let ((ahead (or (alist-get 'ahead record) 1)))
       (agentd--line conversation
                      (format "queued (%d %s ahead)" ahead
                              (if (= ahead 1) "run" "runs"))
                      'agentd-notice)))
    ("retry"
     (agentd--line conversation
                    (format "retrying (attempt %s/%s in %sms): %s"
                            (or (alist-get 'attempt record) 0)
                            (or (alist-get 'max_attempts record) 0)
                            (or (alist-get 'delay_ms record) 0)
                            (or (alist-get 'message record) ""))
                    'agentd-notice))
    (_
     (pcase (alist-get 'kind record)
       ("user"
        (let ((origin (alist-get 'origin record))
              (text (or (alist-get 'text record) "")))
          (pcase origin
            ("task_note"
             (let* ((newline (string-match "\n" text))
                    (head (if newline (substring text 0 newline) text))
                    (body (if newline (substring text (1+ newline)) "")))
               (agentd--line conversation (concat "[task] " head) 'warning)
               (unless (string-empty-p (string-trim body))
                 (agentd--line conversation (agentd--gutter-lines body)
                                'warning))))
            ("compact_seed"
             (agentd--line conversation "[compacted]" 'warning))
            ("continuation" nil)
            (_
             (unless (string-empty-p text)
               (agentd--line conversation (concat "> " text) 'agentd-user))))))
       ("assistant"
        (let ((text (or (alist-get 'text record) "")))
          (unless (string-empty-p text)
            (agentd--line conversation text 'agentd-assistant))))
       ("tool_call"
        (let* ((name (or (alist-get 'tool_name record) "tool"))
               (arguments-json (or (alist-get 'arguments record) ""))
               (arguments (agentd--tool-arguments arguments-json))
               (detail (agentd--tool-detail name arguments arguments-json)))
          (agentd--insert-tool-call conversation
                                    (format "[%s] %s" name detail)
                                    (alist-get 'call_id record))
          (when (and agentd-lock-file-buffers
                     (member name '("write" "edit"))
                     arguments)
            (let ((path (gethash "path" arguments)))
              (when (and (stringp path) (not (string-empty-p path)))
                (agentd--lock-file conversation path))))))
       ("tool_result"
        (let ((output (or (alist-get 'output record) "")))
          (unless (string-empty-p output)
            (agentd--insert-tool-output conversation
                                        (alist-get 'call_id record)
                                        output))))
       (_ nil)))))

;;;; processes and JSONL streaming

(defun agentd--process-filter (process text)
  "Consume JSONL TEXT from PROCESS and render its records.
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
                      (agentd--record
                       conversation
                       (json-parse-buffer :object-type 'alist
                                          :array-type 'list
                                          :null-object nil
                                          :false-object nil))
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
              (agentd--record
               conversation
               (json-parse-buffer :object-type 'alist
                                  :array-type 'list
                                  :null-object nil
                                  :false-object nil))
            (error
             (agentd--line conversation
                            (concat "protocol error: " (error-message-string err))
                            'error))))))))

(defun agentd--process-sentinel (process event)
  "Finish PROCESS after EVENT and update its conversation."
  (let ((conversation (process-get process 'agentd-conversation))
        (kind (process-get process 'agentd-kind))
        (buffer (process-get process 'agentd-buffer))
        (stderr-buffer (process-get process 'agentd-stderr-buffer)))
    (when (and conversation
               (eq process (agentd--conversation-process conversation))
               (memq (process-status process)
                     '(exit signal failed closed)))
      (agentd--flush-partial process)
      (setf (agentd--conversation-process conversation) nil)
      (when (buffer-live-p buffer) (kill-buffer buffer))
      (let ((stderr (string-trim
                     (agentd--conversation-stderr conversation))))
        (unless (string-empty-p stderr)
          (agentd--line conversation stderr 'agentd-notice)))
      (when (buffer-live-p stderr-buffer)
        (kill-buffer stderr-buffer))
      (if (eq kind 'run)
          (progn
            (agentd--release-file-locks conversation)
            (agentd--update-mode-lines conversation)
            (message "agentd: %s" (string-trim event))
            (when (default-value 'agentd-mode)
              (agentd--refresh))
            (agentd--start-next conversation))
        (agentd--update-mode-lines conversation)
        (message "agentd attach: %s" (string-trim event))))))

(defun agentd--start-process (conversation kind command)
  "Start COMMAND as a JSONL process for CONVERSATION.
KIND is `run' or `attach'.  Return the process."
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
                 :name (format "agentd-%s:%s" kind root)
                 :buffer nil
                 :command command
                 :connection-type 'pipe
                 :coding 'utf-8
                 :noquery t
                 :stderr stderr-buffer
                 :filter #'agentd--process-filter
                 :sentinel #'agentd--process-sentinel))
          (process-put process 'agentd-conversation conversation)
          (process-put process 'agentd-kind kind)
          (process-put process 'agentd-buffer work-buffer)
          (process-put process 'agentd-stderr-buffer stderr-buffer)
          (set-process-query-on-exit-flag process nil)
          ;; `agentd-do' reads piped standard input as prompt context.  Close
          ;; our end so it sees EOF instead of waiting for more input.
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
  "Build `agentd-do' arguments for PROMPT in CONVERSATION."
  (let ((session (agentd--conversation-session conversation))
        (provider (agentd--conversation-selected-provider conversation))
        (model (agentd--conversation-selected-model conversation))
        (effort (agentd--conversation-selected-effort conversation)))
    (append
     (list "--json")
     (and session (not (string-empty-p session))
          (list "--resume" session))
     (and provider (not (string-empty-p provider))
          (list "--provider" provider))
     (and model (not (string-empty-p model))
          (list "--model" model))
     (and effort (not (string-empty-p effort))
          (list "--effort" effort))
     (list "--" prompt))))

(defun agentd--start-run (conversation prompt)
  "Run PROMPT asynchronously in CONVERSATION."
  (when (process-live-p (agentd--conversation-process conversation))
    (error "An agentd prompt is already running"))
  (agentd--release-file-locks conversation)
  (setf (agentd--conversation-run-id conversation) nil)
  (condition-case err
      (let ((process
             (agentd--start-process
              conversation 'run
              (cons agentd-do-program
                    (agentd--run-arguments conversation prompt)))))
        (setf (agentd--conversation-process conversation) process)
        (agentd--update-mode-lines conversation))
    (error
     (agentd--line conversation
                    (concat "error: " (error-message-string err)) 'error)
     (agentd--start-next conversation))))

;;;; the prompt queue

(defun agentd--queue-entries ()
  "Return `tabulated-list-entries' for the current queue buffer."
  (mapcar (lambda (entry)
            (list (car entry) (vector (cdr entry))))
          (agentd--conversation-pending agentd--buffer-conversation)))

(defun agentd--queue-refresh (conversation)
  "Reprint CONVERSATION's queue buffer from its pending list."
  (let ((buffer (agentd--conversation-queue-buffer conversation)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (tabulated-list-print t)))))

(defun agentd--enqueue (conversation prompt)
  "Append PROMPT to CONVERSATION's queue and return its hidden id."
  (incf (agentd--conversation-next-queue-id conversation))
  (let ((id (agentd--conversation-next-queue-id conversation)))
    (setf (agentd--conversation-pending conversation)
          (append (agentd--conversation-pending conversation)
                  (list (cons id prompt))))
    (agentd--queue-refresh conversation)
    (agentd--update-mode-lines conversation)
    id))

(defun agentd--start-next (conversation)
  "Start the first pending queue entry of CONVERSATION when no prompt is running."
  (unless (process-live-p (agentd--conversation-process conversation))
    (when (agentd--conversation-pending conversation)
      (let (prompt)
        (while (and (not prompt)
                    (agentd--conversation-pending conversation))
          (let ((entry (pop (agentd--conversation-pending conversation))))
            (unless (string-empty-p (string-trim (cdr entry)))
              (setq prompt (cdr entry)))))
        (agentd--queue-refresh conversation)
        (agentd--update-mode-lines conversation)
        (when prompt
          (agentd--start-run conversation prompt))))))

(defun agentd--submit-or-edit (conversation prompt)
  "Start PROMPT, or append it to CONVERSATION's queue while busy."
  (when (string-empty-p (string-trim prompt))
    (user-error "Empty prompt"))
  (setq agentd--history
        (cons prompt (seq-take (delete prompt agentd--history)
                               (1- (max 1 agentd--prompt-history-limit)))))
  (if (process-live-p (agentd--conversation-process conversation))
      (agentd--enqueue conversation prompt)
    (agentd--start-run conversation prompt)))

(defun agentd--queue-move (conversation id delta)
  "Move queue entry ID by DELTA positions in CONVERSATION."
  (let* ((pending (agentd--conversation-pending conversation))
         (entry (assoc id pending))
         (position (cl-position entry pending :test #'equal))
         (rest (seq-remove (lambda (candidate) (eq candidate entry)) pending))
         (new-position (+ position delta)))
    (unless entry
      (error "No such queue entry: %s" id))
    (when (and (>= new-position 0)
               (<= new-position (length rest)))
      (setf (agentd--conversation-pending conversation)
            (append (seq-take rest new-position)
                    (list entry)
                    (nthcdr new-position rest))))))

(defun agentd--queue-move-current (delta)
  "Move the queue entry at point by DELTA positions."
  (let* ((conversation (agentd--current-conversation))
         (id (tabulated-list-get-id)))
    (unless id (user-error "No queue entry at point"))
    (agentd--queue-move conversation id delta)
    (agentd--queue-refresh conversation)
    (agentd--update-mode-lines conversation)))

;;;; file locking

(defun agentd--find-lock (conversation buffer)
  "Return CONVERSATION's lock record for BUFFER, or nil."
  (assoc buffer (agentd--conversation-locks conversation)))

(defun agentd--lock-file (conversation path)
  "Temporarily lock the buffer visiting PATH for CONVERSATION.
PATH is relative to the conversation root unless absolute.  The buffer's
contents are never changed: it is made read-only and marked with an overlay."
  (let* ((root (agentd--conversation-root conversation))
         (file (expand-file-name path root))
         (buffer (find-buffer-visiting file)))
    (when (and agentd-lock-file-buffers buffer)
      (cond
       ((agentd--find-lock conversation buffer) nil)
       ((buffer-local-value 'agentd--locked buffer)
        (error "%s is already locked by another agentd conversation"
               (buffer-name buffer)))
       (t
        (with-current-buffer buffer
          (let ((read-only buffer-read-only)
                (modified (buffer-modified-p))
                (overlay (make-overlay (point-min) (point-min))))
            (overlay-put overlay 'agentd-lock t)
            (overlay-put overlay 'before-string
                         (propertize "agentd: locked while the agent edits this file\n"
                                     'face 'warning))
            (setq buffer-read-only t
                  agentd--locked t)
            (push (list buffer read-only modified overlay)
                  (agentd--conversation-locks conversation))
            (force-mode-line-update)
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

;;;; selection and attachment

(defun agentd--choose-provider (conversation)
  "Choose the provider used for CONVERSATION's next prompt.
An empty choice means automatic selection by agentd from configuration and
the resumed session."
  (let (providers)
    (agentd--agentctl '("providers") (agentd--conversation-root conversation)
      (lambda (record)
        (let ((id (alist-get 'id record)))
          (when id (push id providers)))))
    (let* ((default (or (agentd--conversation-selected-provider conversation)
                        (agentd--conversation-provider conversation)
                        ""))
           (choice (completing-read "Provider (empty for automatic): "
                                    (nreverse providers) nil nil nil nil
                                    default)))
      (setf (agentd--conversation-selected-provider conversation)
            (and (not (string-empty-p choice)) choice)
            (agentd--conversation-selected-model conversation) nil)
      (message "agentd: provider %s; model reset to automatic"
               (if (string-empty-p choice)
                   "automatic (configuration/session default)"
                 choice)))))

(defun agentd--choose-model (conversation)
  "Choose the model used for CONVERSATION's next prompt."
  (let* ((provider (or (agentd--conversation-selected-provider conversation)
                       (agentd--conversation-provider conversation)))
         (models '("auto"))
         (choice (progn
                   (agentd--agentctl
                    (append '("models") (and provider (list provider)))
                    (agentd--conversation-root conversation)
                    (lambda (record)
                      (let ((model (alist-get 'model record)))
                        (when model (push model models)))))
                   (completing-read "Model: " (nreverse models) nil nil nil nil
                                    (or (agentd--conversation-selected-model
                                         conversation)
                                        "auto")))))
    (setf (agentd--conversation-selected-model conversation)
          (and (not (member choice '("" "auto"))) choice))))

(defun agentd--choose-effort (conversation)
  "Choose the reasoning effort used for CONVERSATION's next prompt.
Agentd accepts provider-specific effort strings; the offered values are
common choices and completion accepts any string."
  (let ((choice (completing-read "Effort (empty for session/config): "
                                 '("low" "medium" "high" "max")
                                 nil nil nil nil
                                 (agentd--conversation-selected-effort
                                  conversation))))
    (setf (agentd--conversation-selected-effort conversation)
          (and (not (string-empty-p choice)) choice))))

(defun agentd--select-run (root)
  "Prompt for a run id known to the agentd daemon at ROOT."
  (let (choices)
    (agentd--agentctl '("queue") root
      (lambda (record)
        (let ((id (alist-get 'run_id record)))
          (when id
            (push (format "%s  %s  %s/%s"
                          id
                          (or (alist-get 'state record) "?")
                          (or (alist-get 'provider record) "?")
                          (or (alist-get 'model record) "?"))
                  choices)))))
    (unless choices
      (user-error "No runs for this directory"))
    (let ((choice (completing-read "Attach to run: "
                                   (nreverse choices) nil t)))
      (car (split-string choice)))))

;;;; major modes and keymaps

(defvar-keymap agentd-transcript-mode-map
  :doc "Keymap for `agentd-transcript-mode'."
  "RET" #'agentd-do
  "TAB" #'agentd-fold-toggle)

(defvar-keymap agentd-queue-mode-map
  :doc "Keymap for `agentd-queue-mode'."
  "RET" #'agentd-queue-edit
  "e" #'agentd-queue-edit
  "s" #'agentd-queue-start
  "k" #'agentd-kill-entry
  "q" #'agentd-new
  "M-<up>" #'agentd-queue-move-up
  "M-<down>" #'agentd-queue-move-down)

(define-derived-mode agentd-transcript-mode special-mode "Agentd"
  "Read-only plain transcript of an agentd conversation.
The text looks like an agentd-shell session: tool calls are highlighted
and their tab-indented output can be folded with \\[agentd-fold-toggle].
\\{agentd-transcript-mode-map}"
  :interactive nil
  (setq buffer-read-only t)
  (setq-local agentd--transcript-calls (make-hash-table :test #'equal))
  (setq-local mode-line-process
              '(:eval (agentd--conversation-status
                       agentd--buffer-conversation))))

(define-derived-mode agentd-queue-mode tabulated-list-mode "Agentd-Queue"
  "Prompt queue of an agentd conversation.
Entries are stored in the conversation and displayed with `tabulated-list-mode';
their ids are line ids and are not shown.  Edit entries with `agentd-queue-edit'
and reorder them with `agentd-queue-move-up' and `agentd-queue-move-down'.
\\{agentd-queue-mode-map}"
  :interactive nil
  (setq tabulated-list-format [("Prompt" 0 nil)]
        tabulated-list-entries #'agentd--queue-entries
        tabulated-list-padding 0
        mode-line-process
        '(:eval (agentd--conversation-status agentd--buffer-conversation)))
  (tabulated-list-init-header))

(defun agentd--make-transcript-buffer (conversation)
  "Create and initialize CONVERSATION's transcript buffer."
  (let ((buffer (get-buffer-create
                 (agentd--buffer-name (agentd--conversation-root conversation)
                                      ""))))
    (with-current-buffer buffer
      (agentd-transcript-mode)
      (setq agentd--buffer-conversation conversation
            default-directory (agentd--conversation-root conversation)))
    buffer))

(defun agentd--make-queue-buffer (conversation)
  "Create and initialize CONVERSATION's queue buffer."
  (let ((buffer (get-buffer-create
                 (agentd--buffer-name (agentd--conversation-root conversation)
                                      " queue"))))
    (with-current-buffer buffer
      (agentd-queue-mode)
      (setq agentd--buffer-conversation conversation
            default-directory (agentd--conversation-root conversation))
      (tabulated-list-print t))
    buffer))

(defun agentd--ensure-conversation (root &optional create)
  "Return the conversation rooted at ROOT, creating its buffers when CREATE."
  (let ((root (agentd--canonical root)))
    (or (gethash root agentd--conversations)
        (and create
             (let ((conversation (agentd--make-conversation :root root)))
               (setf (agentd--conversation-buffer conversation)
                     (agentd--make-transcript-buffer conversation)
                     (agentd--conversation-queue-buffer conversation)
                     (agentd--make-queue-buffer conversation))
               (puthash root conversation agentd--conversations)
               conversation)))))

;;;; commands

;;;###autoload
(defun agentd-new (&optional directory)
  "Open an agentd conversation for DIRECTORY.
Interactively, use the running daemon owning `default-directory', else the
current project's root, else `default-directory'.  With a prefix argument,
prompt for a project."
  (interactive
   (list (agentd--default-root nil current-prefix-arg)))
  (let* ((root (agentd--canonical (or directory (agentd--default-root))))
         (conversation (agentd--ensure-conversation root t)))
    (display-buffer (agentd--conversation-buffer conversation))
    conversation))

;;;###autoload
(defun agentd-do (prompt &optional directory)
  "Submit PROMPT to the agentd daemon for DIRECTORY, or queue it when busy.
Interactively, submit the active region when nonempty, otherwise read PROMPT
from the minibuffer.  Without a prefix argument use the running daemon owning
`default-directory', else the current project's root, else
`default-directory'.  With a prefix argument, prompt for the exact daemon."
  (interactive
   (let* ((region (and (use-region-p)
                       (buffer-substring-no-properties
                        (region-beginning) (region-end))))
          (directory (agentd--default-root nil current-prefix-arg
                                           #'agentd--read-daemon))
          (prompt (if (and region
                           (not (string-empty-p (string-trim region))))
                      region
                    (read-from-minibuffer
                     "Agentd prompt (C-q C-j for newline): "
                     nil nil nil 'agentd--history))))
     (list prompt directory)))
  (let* ((root (agentd--canonical (or directory (agentd--default-root))))
         (conversation (agentd--ensure-conversation root t)))
    (agentd--submit-or-edit conversation prompt)
    (display-buffer (agentd--conversation-buffer conversation))))

;;;###autoload
(defun agentd-queue (&optional directory)
  "Edit the pending prompt queue for DIRECTORY.
Interactively, use the running daemon owning `default-directory', else the
current project's root, else `default-directory'.  With a prefix argument,
prompt for a project."
  (interactive
   (list (agentd--default-root nil current-prefix-arg)))
  (let* ((root (agentd--canonical (or directory (agentd--default-root))))
         (conversation (agentd--ensure-conversation root t)))
    (display-buffer (agentd--conversation-queue-buffer conversation))
    conversation))

(defun agentd-queue-edit ()
  "Edit the queued prompt on the current line in the minibuffer."
  (declare (modes agentd-queue-mode))
  (interactive)
  (let* ((conversation (agentd--current-conversation))
         (id (tabulated-list-get-id))
         (entry (and id (assoc id (agentd--conversation-pending
                                   conversation)))))
    (unless entry (user-error "No queue entry at point"))
    (let ((prompt (read-from-minibuffer
                   "Edit queued prompt (C-q C-j for newline): "
                   (cdr entry) nil nil nil)))
      (when (string-empty-p (string-trim prompt))
        (user-error "Empty prompt"))
      (setcdr entry prompt)
      (agentd--queue-refresh conversation)
      (agentd--update-mode-lines conversation))))

(defun agentd-queue-start ()
  "Start the queued prompt on the current line now, if idle."
  (declare (modes agentd-queue-mode))
  (interactive)
  (let* ((conversation (agentd--current-conversation))
         (id (tabulated-list-get-id))
         (entry (and id (assoc id (agentd--conversation-pending
                                   conversation)))))
    (unless entry (user-error "No queue entry at point"))
    (when (string-empty-p (string-trim (cdr entry)))
      (user-error "Empty prompt"))
    (if (process-live-p (agentd--conversation-process conversation))
        (message "agentd: entry remains queued while a prompt is running")
      (setf (agentd--conversation-pending conversation)
            (delq entry (agentd--conversation-pending conversation)))
      (agentd--queue-refresh conversation)
      (agentd--update-mode-lines conversation)
      (agentd--start-run conversation (cdr entry)))))

(defun agentd-kill-entry ()
  "Delete the queued prompt on the current line without submitting it."
  (declare (modes agentd-queue-mode))
  (interactive)
  (let* ((conversation (agentd--current-conversation))
         (id (tabulated-list-get-id))
         (entry (and id (assoc id (agentd--conversation-pending
                                   conversation)))))
    (unless entry (user-error "No queue entry at point"))
    (setf (agentd--conversation-pending conversation)
          (delq entry (agentd--conversation-pending conversation)))
    (agentd--queue-refresh conversation)
    (agentd--update-mode-lines conversation)))

(defun agentd-queue-move-up ()
  "Move the queue entry at point up one position."
  (declare (modes agentd-queue-mode))
  (interactive)
  (agentd--queue-move-current -1))

(defun agentd-queue-move-down ()
  "Move the queue entry at point down one position."
  (declare (modes agentd-queue-mode))
  (interactive)
  (agentd--queue-move-current 1))

(defun agentd-select-provider ()
  "Choose the provider used for the next prompt in this conversation."
  (declare (modes agentd-transcript-mode agentd-queue-mode))
  (interactive)
  (agentd--choose-provider (agentd--current-conversation)))

(defun agentd-select-model ()
  "Choose the model used for the next prompt in this conversation."
  (declare (modes agentd-transcript-mode agentd-queue-mode))
  (interactive)
  (agentd--choose-model (agentd--current-conversation)))

(defun agentd-select-effort ()
  "Choose the reasoning effort used for the next prompt in this conversation."
  (declare (modes agentd-transcript-mode agentd-queue-mode))
  (interactive)
  (agentd--choose-effort (agentd--current-conversation)))

(defun agentd-attach (&optional directory)
  "Open a new transcript buffer attached to a daemon run.
The run is selected from the daemon owning DIRECTORY (by default the current
daemon or project root).  With a prefix argument, prompt for a daemon."
  (interactive
   (list (agentd--default-root nil current-prefix-arg #'agentd--read-daemon)))
  (let* ((root (agentd--canonical (or directory (agentd--default-root))))
         (run-id (agentd--select-run root))
         (conversation (agentd--make-conversation :root root))
         (buffer (get-buffer-create
                  (agentd--buffer-name root (format " attach %s" run-id)))))
    (with-current-buffer buffer
      (agentd-transcript-mode)
      (setq agentd--buffer-conversation conversation
            default-directory root))
    (setf (agentd--conversation-buffer conversation) buffer)
    (condition-case err
        (let ((process
               (agentd--start-process
                conversation 'attach
                (list agentd-agentctl-program "attach" "--json" run-id))))
          (setf (agentd--conversation-process conversation) process)
          (push conversation agentd--attachments)
          (agentd--update-mode-lines conversation)
          (display-buffer buffer)
          conversation)
      (error
       (when (buffer-live-p buffer) (kill-buffer buffer))
       (error "%s" (error-message-string err))))))

(defun agentd-interrupt ()
  "Interrupt the running agentd prompt in this conversation."
  (declare (modes agentd-transcript-mode agentd-queue-mode))
  (interactive)
  (let ((process (agentd--conversation-process
                  (agentd--current-conversation))))
    (if (process-live-p process)
        (progn
          (interrupt-process process)
          (message "agentd: interruption requested"))
      (user-error "No agentd prompt is running"))))

(defun agentd-refresh ()
  "Refresh daemon and run information used by `agentd-mode'."
  (interactive)
  (agentd--refresh))

(defun agentd--shutdown-conversation (conversation)
  "Release locks and interrupt CONVERSATION's process."
  (agentd--release-file-locks conversation)
  (let ((process (agentd--conversation-process conversation)))
    (when (process-live-p process)
      (interrupt-process process))))

(defun agentd-shutdown ()
  "Interrupt client processes and restore all file buffers locked by agentd."
  (interactive)
  (maphash (lambda (_root conversation)
             (agentd--shutdown-conversation conversation))
           agentd--conversations)
  (dolist (conversation agentd--attachments)
    (agentd--shutdown-conversation conversation)))

(provide 'agentd)
;;; agentd.el ends here
