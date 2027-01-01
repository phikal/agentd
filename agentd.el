;;; agentd.el --- Emacs client for agentd  -*- lexical-binding: t; -*-

;; Version: 0
;; Package-Requires: ((emacs "28.1") (project "0.9") (compat "31"))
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
;; `agentd-do' submits a prompt through `agentctl do' and
;; `agentd-shell' starts `agentctl shell' in a comint buffer.  The
;; daemon queues prompts that overlap within a directory, so
;; submitting while the agent is busy is enough.  When the region is
;; active, `agentd-do' sends the selected text along with a reference
;; to the visited file or buffer as prompt context.
;; `agentd-lock-file-buffers' makes visited file buffers read-only
;; while the agent edits them, as long as `agentd-mode' is on.  For all
;; other functionality, use agentctl directly.
;;
;; `agentd-mode' is a global minor mode whose mode-line lighter shows the
;; activity of the project's daemon, `idle' or busy with a prompt,
;; including prompts started by other clients.  It also governs file
;; locking.

;;; Code:

(require 'cl-lib)
(require 'comint)
(require 'json)
(require 'outline)
(require 'project)
(require 'subr-x)
(require 'compat)

(defgroup agentd nil
  "Emacs client for the agentd daemon."
  :group 'tools
  :prefix "agentd-")

(defcustom agentd-control-program "agentctl"
  "Name of preferred agentd client."
  :type 'string)

(defcustom agentd-lock-file-buffers t
  "Temporarily make visited file buffers read-only while the agent edits them.
This takes effect only while `agentd-mode' is enabled."
  :type 'boolean)

;;;; Directories

(defun agentd--canonical (directory)
  "Return DIRECTORY as an absolute local directory name with trailing slash.
Local symlinks are resolved with `file-truename' so names match the daemon's
canonical roots.  Remote directories are not supported."
  (file-name-as-directory (file-truename (expand-file-name directory))))

(defun agentd--default-root (&optional directory prefix)
  "Return the directory for an agentd command in DIRECTORY.
With PREFIX non-nil, prompt for a project instead of resolving one.
Otherwise prefer the current project's root, then DIRECTORY itself."
  (if prefix
      (agentd--canonical (project-prompt-project-dir))
    (let* ((directory (agentd--canonical (or directory default-directory)))
           (project (ignore-errors (project-current nil directory))))
      (or (and project (agentd--canonical (project-root project)))
          directory))))

;;;; Root states

(defvar agentd--states (make-hash-table :test #'equal)
  "Map canonical roots to their live processes and mode-line lighter.
Each value is a cons cell whose car is the list of live prompt
processes rooted there and whose cdr is the lighter cached for them.")

(defvar agentd--roots-version 0
  "Incremented whenever a root is added to `agentd--states'.
Buffers use it to notice that their cached lookup key is stale.")

(defvar agentd--history nil
  "Prompt history for `agentctl do', newest first.")

(defun agentd--state (root &optional create)
  "Return the state of ROOT, or nil.
The state is a cons of ROOT's live prompt processes and its mode-line
lighter.  With CREATE non-nil, add ROOT when it is missing and
invalidate the buffers' cached root keys."
  (or (gethash root agentd--states)
      (and create
           (progn
             (incf agentd--roots-version)
             (puthash root (cons nil nil) agentd--states)))))

(defun agentd--set-activity (root activity)
  "Show ROOT's daemon ACTIVITY in its cached mode-line lighter.
ACTIVITY is `running' or `queued' while a run is in flight, `idle'
while the daemon is up without one, and nil when no daemon is known.
Redraw the mode lines when the lighter changed."
  (let ((state (agentd--state root t))
        (lighter (when activity
                   (propertize (concat " agentd:" activity)
                               'help-echo (format "agentd: %s in %s"
                                                  activity root)))))
    (unless (equal lighter (cdr state))
      (setcdr state lighter)
      (force-mode-line-update t))))

(defun agentd--track (process)
  "Record PROCESS as a live prompt process of its root."
  (let* ((root (process-get process 'agentd-root))
         (state (agentd--state root t)))
    (push process (car state))
    ;; The daemon has not reported the run yet, so show it optimistically
    ;; until its queued or session record arrives.
    (agentd--set-activity root "running")))

(defun agentd--untrack (process)
  "Drop PROCESS from the live prompt processes of its root."
  (let* ((root (process-get process 'agentd-root))
         (state (agentd--state root)))
    (when state
      (setcar state (remq process (car state)))
      ;; The daemon that ran the prompt usually stays up, idle; the
      ;; refresh timer corrects this when it has exited.
      (unless (car state)
        (agentd--set-activity root "idle")))))

;;;; File locking

(defface agentd-locked
  '((t :inherit shadow))
  "Face used over the whole of a buffer locked read-only by agentd.")

(defvar-local agentd--lock-overlay nil
  "Overlay over this buffer while agentd holds it locked read-only.")

(defun agentd--locking-enabled-p ()
  "Return non-nil when the agent may lock visited file buffers.
Locking is part of `agentd-mode': nothing is locked while the mode is
off, or while `agentd-lock-file-buffers' is nil."
  (and (bound-and-true-p agentd-mode) agentd-lock-file-buffers))

(defun agentd--lock-file (process path)
  "Temporarily lock for PROCESS the buffer visiting PATH.
PATH is the absolute name of the file the agent is about to write or
edit.  The buffer's contents are never changed: it is made read-only
and highlighted with `agentd-locked'.  A buffer with unsaved user edits
is left unlocked so the user can keep editing it.  Locking is part of
`agentd-mode': nothing is locked while the mode is off."
  (let ((buffer (find-buffer-visiting path)))
    (when (and (agentd--locking-enabled-p) buffer
               (not (buffer-local-value 'agentd--lock-overlay buffer)))
      (if (buffer-modified-p buffer)
          (message "agentd: %s has unsaved changes; leaving it unlocked"
                   (buffer-name buffer))
        (with-current-buffer buffer
          (process-put process 'agentd-locks
                       (cons (cons buffer buffer-read-only)
                             (process-get process 'agentd-locks)))
          (setq buffer-read-only t)
          (save-restriction
            (widen)
            (setq agentd--lock-overlay (make-overlay (point-min) (point-max))))
          (overlay-put agentd--lock-overlay 'face 'agentd-locked)
          (overlay-put agentd--lock-overlay 'help-echo
                       "agentd: read-only while the agent edits this file")
          (force-mode-line-update t)
          (message "agentd: locked %s while the agent edits it"
                   (buffer-name buffer)))))))

(defun agentd--unlock-buffer (buffer read-only)
  "Drop the lock on BUFFER and restore its READ-ONLY state."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when agentd--lock-overlay
        (delete-overlay agentd--lock-overlay)
        (setq agentd--lock-overlay nil))
      (setq buffer-read-only read-only)
      (force-mode-line-update))))

(defun agentd--unlock-buffers ()
  "Undo the read-only locks this client holds for its prompts.
The buffers stay on their prompts' lock lists, so their external changes
are still loaded when the prompts finish."
  (maphash (lambda (_root state)
             (dolist (process (car state))
               (dolist (lock (process-get process 'agentd-locks))
                 (agentd--unlock-buffer (car lock) (cdr lock)))))
           agentd--states))

(defun agentd--release-file-locks (process)
  "Restore buffers locked by PROCESS and load their external changes.
A clean buffer whose file changed is reverted with
`revert-buffer-with-fine-grain', so point and window starts stay near
the text they were on instead of moving to the beginning."
  (dolist (lock (process-get process 'agentd-locks))
    (let ((buffer (car lock))
          (read-only (cdr lock)))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (let ((modified (buffer-modified-p)))
            (agentd--unlock-buffer buffer nil)
            (when (and (not modified)
                       (not (verify-visited-file-modtime buffer)))
              (revert-buffer-with-fine-grain t t))
            (agentd--unlock-buffer buffer read-only))))))
  (process-put process 'agentd-locks nil))

;;;; Processes and records

(defun agentd--record (process record)
  "Process one agentd JSON RECORD from PROCESS.
Note when the daemon starts or queues the run, keep the result for the
sentinel, and lock visited file buffers before the agent edits them."
  (let ((root (process-get process 'agentd-root)))
    (pcase (alist-get 'type record)
      ("session" (agentd--set-activity root "running"))
      ("result"
       (process-put process 'agentd-outcome
                    (or (alist-get 'outcome record) "error"))
       (process-put process 'agentd-error (alist-get 'error record)))
      ("queued"
       (let ((ahead (alist-get 'ahead record 1)))
         (message "agentd: queued (%d %s ahead)" ahead
                  (if (= ahead 1) "run" "runs"))
         (agentd--set-activity root "queued")))
      ("file_edit"
       (when-let* ((path (alist-get 'path record)))
         (agentd--lock-file process path))))))

(defun agentd--process-filter (process text)
  "Consume JSONL TEXT from PROCESS and process its records.
An incomplete final line stays in PROCESS until more output arrives."
  (let* ((lines (split-string
                 (concat (process-get process 'agentd-partial) text)
                 "\n"))
         (partial (car (last lines))))
    (process-put process 'agentd-partial partial)
    (dolist (line (butlast lines))
      (unless (string-empty-p (string-trim line))
        (condition-case err
            (agentd--record
             process
             (json-parse-string line
                                :object-type 'alist
                                :array-type 'list
                                :null-object nil
                                :false-object nil))
          (error
           (message "agentd: protocol error: %s"
                    (error-message-string err))))))))

(defun agentd--process-sentinel (process _event)
  "Finish PROCESS, report its result, and restore the buffers it locked."
  (when (memq (process-status process) '(exit signal failed closed))
    (let ((outcome (process-get process 'agentd-outcome))
          (error-text (process-get process 'agentd-error))
          (stderr (or (process-get (process-get process 'agentd-stderr)
                                   'agentd-stderr)
                      "")))
      (agentd--untrack process)
      (agentd--release-file-locks process)
      (message "agentd: %s"
               (cond
                ((and outcome (not (equal outcome "complete")))
                 (if (and error-text (not (string-empty-p error-text)))
                     (format "prompt failed: %s" error-text)
                   (format "prompt %s" outcome)))
                ((not (string-empty-p (string-trim stderr)))
                 (string-trim stderr))
                (t "prompt finished"))))))

(defun agentd--start-process (root command &optional context)
  "Start COMMAND as a JSONL process for ROOT.
When CONTEXT is non-nil, write it to standard input as prompt context
before closing the input."
  (let* ((default-directory root)
         ;; Diagnostics go to their own pipe process so they stay out of the
         ;; JSONL stream and accumulate for the final message.
         (stderr (make-pipe-process
                  :name (format " agentd-stderr:%s" root)
                  :coding 'utf-8
                  :noquery t
                  :filter (lambda (pipe text)
                            (process-put
                             pipe 'agentd-stderr
                             (concat (or (process-get pipe 'agentd-stderr) "")
                                     text)))))
         process)
    (process-put stderr 'agentd-stderr "")
    (condition-case err
        (progn
          (setq process
                (make-process
                 :name (format " agentd:%s" root)
                 :buffer nil
                 :command command
                 :connection-type 'pipe
                 :coding 'utf-8
                 :noquery t
                 :stderr stderr
                 :filter #'agentd--process-filter
                 :sentinel #'agentd--process-sentinel))
          (process-put process 'agentd-root root)
          (process-put process 'agentd-stderr stderr)
          (process-put process 'agentd-partial "")
          (set-process-query-on-exit-flag process nil)
          ;; `agentctl do' reads piped standard input as prompt context.  Send
          ;; it, then close our end so it sees EOF instead of waiting for more
          ;; input.
          (when context
            (process-send-string process context))
          (process-send-eof process)
          process)
      (error
       (delete-process stderr)
       (when (process-live-p process) (delete-process process))
       (error "%s" (error-message-string err))))))

(defun agentd--run-arguments (prompt)
  "Build `agentctl' arguments for PROMPT.
Every prompt passes `--continue', which continues the directory's newest
session when it has one and starts one otherwise."
  (list "do" "--json" "--continue" "--" prompt))

(defun agentd--start-run (root prompt &optional context)
  "Run PROMPT asynchronously for ROOT.
When CONTEXT is non-nil, pass it to the model as prompt context.
Prompts that overlap with a running one are separate processes; the
daemon queues them behind the run in progress."
  (condition-case err
      (let ((process
             (agentd--start-process
              root
              (cons agentd-control-program (agentd--run-arguments prompt))
              context)))
        (agentd--track process)
        process)
    (error
     (message "agentd: %s" (error-message-string err))
     nil)))

;;;; Mode line indication

(defvar-local agentd--root-cache nil
  "Cached lookup key for this buffer's mode-line status.
A list of the `default-directory' it was resolved for, the value of
`agentd--roots-version' then, the root key itself, and the time the
lookup was last attempted.  A nil root is retried after
`agentd--rediscover-interval' seconds.")

(defvar agentd--rediscover-interval 5
  "Seconds to wait before retrying a root lookup that found no daemon.")

(defun agentd--buffer-root ()
  "Return the `agentd--states' key for the current buffer, or nil.
The key is the closest root containing `default-directory', cached
buffer-locally.  When no known root contains the directory, the daemon
inhabiting it is asked for its root and activity, so that prompts
other clients start show up as well.  A failed lookup is retried after
`agentd--rediscover-interval' seconds so a later daemon is noticed."
  (let ((cache agentd--root-cache)
        (now (float-time)))
    (if (and cache
             (equal (nth 0 cache) default-directory)
             (= (nth 1 cache) agentd--roots-version)
             (or (nth 2 cache)
                 (and (nth 3 cache)
                      (< (- now (nth 3 cache))
                         agentd--rediscover-interval))))
        (nth 2 cache)
      (let* ((directory (agentd--canonical default-directory))
             (root (or (agentd--closest-root directory)
                       (agentd--discover-root directory))))
        (setq agentd--root-cache
              (list default-directory agentd--roots-version root now))
        root))))

(defun agentd--closest-root (directory)
  "Return the longest known root containing DIRECTORY, or nil."
  (let (root)
    (maphash (lambda (candidate _state)
               (when (and (string-prefix-p candidate directory)
                          (or (null root) (> (length candidate) (length root))))
                 (setq root candidate)))
             agentd--states)
    root))

(defun agentd--daemon-status (directory)
  "Return the root and activity of the daemon inhabiting DIRECTORY, or nil.
Run `agentctl status --json' synchronously in DIRECTORY.  The value is
a cons of the daemon's canonical root and its activity, `running' or
`queued' while a run is in flight and `idle' otherwise, or nil when no
daemon answers."
  (with-temp-buffer
    (when (condition-case nil
              (let ((default-directory directory))
                (zerop (call-process agentd-control-program nil t nil
                                     "status" "--json")))
            (error nil))
      (goto-char (point-min))
      (let* ((response (json-parse-buffer
                        :object-type 'alist :array-type 'list
                        :null-object nil :false-object nil))
             (root (alist-get 'root (alist-get 'daemon response))))
        (when root
          (cons (agentd--canonical root)
                (or (alist-get 'activity response) "idle")))))))

(defun agentd--discover-root (directory)
  "Return the root of the daemon inhabiting DIRECTORY and record its activity.
Return nil when no daemon answers; nothing is recorded then."
  (when-let* ((status (agentd--daemon-status directory)))
    (agentd--set-activity (car status) (cdr status))
    (car status)))

(defun agentd--refresh-daemons ()
  "Update the activity of every known root without a prompt in flight.
`agentd-mode' runs this from an idle timer, so runs other clients start
and finish show up in the mode lines.  A root with a prompt of this
client in flight keeps the status its records reported."
  (let (roots)
    (maphash (lambda (root state)
               (when (null (car state))
                 (push root roots)))
             agentd--states)
    (dolist (root roots)
      (agentd--set-activity root (cdr (agentd--daemon-status root)))))
  ;; Retry buffers whose lookup found no daemon: one may have been started
  ;; since, and a cached nil root would otherwise hide it forever.
  (dolist (buffer (buffer-list))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (when (and agentd--root-cache
                   (equal (nth 0 agentd--root-cache) default-directory)
                   (null (nth 2 agentd--root-cache))
                   ;; Look up the root again so the buffer's cache is
                   ;; updated and the daemon recorded.
                   (agentd--buffer-root))
          (force-mode-line-update t))))))

(defun agentd--lighter ()
  "Return the mode-line lighter for `agentd-mode'."
  (when (bound-and-true-p agentd-mode)
    (when-let* ((root (agentd--buffer-root))
                (state (agentd--state root)))
      (cdr state))))

(defvar agentd--timer nil
  "Idle timer refreshing the daemons while `agentd-mode' is on.")

;;;###autoload
(define-minor-mode agentd-mode
  "Global minor mode showing agentd activity in the mode line.
In buffers whose project has a daemon, the mode-line lighter shows its
activity: `running' or `queued' while a prompt is in flight and `idle'
otherwise.  Nothing is shown in buffers whose project has no daemon.
The lighter is looked up in a cache that this client updates from its
prompts' records and, while Emacs is idle, from the daemons of the roots
without a prompt in flight, so prompts submitted by other clients show
up as well.

The mode also governs file locking: while it is on, buffers visiting the
files the agent edits are made read-only (see `agentd-lock-file-buffers'),
and turning the mode off releases the locks this client holds."
  :global t
  :lighter (:eval (agentd--lighter))
  (when agentd--timer
    (cancel-timer agentd--timer)
    (setq agentd--timer nil))
  (unless agentd-mode
    (agentd--unlock-buffers))
  (when agentd-mode
    (setq agentd--timer
          (run-with-idle-timer 1 t #'agentd--refresh-daemons)))
  (force-mode-line-update t))

;;;; Shell

(defface agentd-shell-annotation
  '((t :inherit font-lock-function-name-face))
  "Face used for the label of a tool annotation in `agentd-shell-mode'.")

(defface agentd-shell-detail
  '((t :inherit shadow))
  "Face used for tab-indented detail rows in `agentd-shell-mode'.")

(defface agentd-shell-warning
  '((t :inherit warning))
  "Face used for warning and status annotations in `agentd-shell-mode'.")

(defface agentd-shell-error
  '((t :inherit error))
  "Face used for diagnostics in `agentd-shell-mode'.")

(defface agentd-shell-prompt
  '((t :inherit font-lock-keyword-face :weight bold))
  "Face used for the REPL's prompts in `agentd-shell-mode'.")

(defvar agentd-shell-font-lock-keywords
  (let ((tools (regexp-opt '("agents" "bash" "edit" "message" "messages"
                             "read" "subagent" "wait" "write"))))
    (list
     ;; Lines the REPL prompted for, "> " followed by the echoed input.
     '("^> [^\n]*" 0 'agentd-shell-prompt)
     ;; Tool call annotations, "[bash] ls" and "[read] path".
     (list (concat "^\\[" tools "\\]") '(0 'agentd-shell-annotation))
     ;; Prompt outcomes and failed shell escapes.
     '("^\\[\\(?:detached\\|interrupted\\|max_turns\\)\\]"
       0 'agentd-shell-warning)
     '("^\\[\\(?:exit\\|signal\\) [^]\n]+\\]" 0 'agentd-shell-warning)
     ;; Background task and agent reports are notices rather than tool calls.
     '("^\\[\\(?:task\\|agent\\)\\]" 0 'agentd-shell-warning)
     ;; Compaction is routine, like the detail it summarises.
     '("^\\[compacted\\]" 0 'agentd-shell-detail)
     ;; Multi-line detail after an annotation is tab-indented.
     '("^\t[^\n]*" 0 'agentd-shell-detail)
     ;; Queueing and retry notices on standard error.
     '("^\\(?:retrying\\|agentctl: queued\\)[^\n]*" 0 'agentd-shell-warning)
     ;; Diagnostics from agentctl and prompt failures.
     '("^\\(?:agentctl\\|error\\): [^\n]*" 0 'agentd-shell-error)))
  "Font Lock keywords for `agentd-shell-mode'.")

(define-derived-mode agentd-shell-mode comint-mode "Agentd-Shell"
  "Major mode for an `agentctl shell' buffer.
Derived from `comint-mode' with the REPL's annotations and
diagnostics highlighted.  Prompt lines start Outline headings, so
the output below a prompt can be folded with `outline-cycle'."
  :group 'agentd
  (setq-local comint-prompt-regexp "^> ")
  (setq-local outline-regexp "^> ")
  (setq-local outline-level (lambda () 1))
  (setq-local outline-minor-mode-cycle t)
  (setq-local outline-minor-mode-highlight nil)
  (outline-minor-mode 1)
  ;; Comint sets font-lock-defaults only for its `font-lock-face' prompt
  ;; properties; add our keywords without enabling syntactic fontification.
  (setq-local font-lock-defaults '(agentd-shell-font-lock-keywords t)))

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
             (start-line (line-number-at-pos start t))
             (end-line (line-number-at-pos
                        (if (> end start) (1- end) start) t))
             (range (if (= start-line end-line)
                        (format "line %d" start-line)
                      (format "lines %d-%d" start-line end-line)))
             (attributes
              (format "%s, major mode: %s, %sunsaved changes"
                      range major-mode (if (buffer-modified-p) "" "no "))))
        (format "Region from %s (%s), provided as context:\n\n%s"
                source attributes text)))))

;;;###autoload
(defun agentd-do (prompt &optional directory context)
  "Submit PROMPT to the agentd daemon for DIRECTORY.
When CONTEXT is non-nil, pass it to the model alongside the prompt.
A prompt submitted while the directory's agent is busy waits in the
daemon's queue; this command returns after submitting it either way.
Interactively, read PROMPT from the minibuffer and, when the region is
active, send the contents of the region as context naming its visited
file or buffer, line range, major mode, and whether it has unsaved
changes.  Without a prefix argument use the current project's root, else
`default-directory'.  With a prefix argument, prompt for a project."
  (interactive
   (let* ((directory (agentd--default-root nil current-prefix-arg))
          (context (and (use-region-p)
                        (agentd--region-context
                         (region-beginning) (region-end) directory)))
          (prompt (read-from-minibuffer
                   "Agentd prompt (C-q C-j for newline): "
                   nil nil nil 'agentd--history)))
     (list prompt directory context)))
  (when (string-empty-p (string-trim prompt))
    (user-error "Empty prompt"))
  (agentd--start-run (agentd--canonical (or directory (agentd--default-root)))
                     prompt context))

;;;###autoload
(defun agentd-shell (&optional directory)
  "Start an \"agentctl shell\" for DIRECTORY in a comint buffer.
If the directory's shell buffer already holds a live process, display it
instead of starting another shell.  Interactively, use the current
project's root, else `default-directory'.  With a prefix argument, prompt
for a project."
  (interactive (list (agentd--default-root nil current-prefix-arg)))
  (let* ((root (agentd--canonical (or directory (agentd--default-root))))
         (buffer (get-buffer-create (format "*agentd shell: %s*"
                                            (abbreviate-file-name root)))))
    (unless (comint-check-proc buffer)
      (with-current-buffer buffer
        (unless (derived-mode-p 'agentd-shell-mode)
          (agentd-shell-mode))
        (setq-local default-directory root
                    ;; Comint does its own line editing; keep the REPL from
                    ;; re-executing itself under rlwrap when the terminal
                    ;; description would otherwise allow it.
                    process-environment
                    (cons "AGENTD_SHELL_RLWRAP=1" process-environment)))
      (make-comint-in-buffer (format "agentd:%s" root)
                             buffer agentd-control-program nil "shell"))
    (pop-to-buffer buffer nil)))

(provide 'agentd)
;;; agentd.el ends here
