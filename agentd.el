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
;; while the agent edits them.  For all other functionality, use
;; agentctl directly.
;;
;; `agentd-mode' is a global minor mode whose mode-line lighter shows the
;; status of the project's running prompts, including those started by
;; other clients.

;;; Code:

(require 'cl-lib)
(require 'comint)
(require 'json)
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
  "Temporarily make visited file buffers read-only while the agent edits them."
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
Each value is a cons cell whose car is the list of live prompt processes
rooted there and whose cdr is the lighter built for them, or nil while
none is live.")

(defvar agentd--sessions (make-hash-table :test #'equal)
  "Canonical roots whose directory session this client has seen.
A prompt in such a root continues the directory's newest session with
`--continue'.")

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

(defun agentd--status (root)
  "Return the mode-line status for ROOT's prompts, or nil while idle.
The status is `running' while one of its processes runs and `queued'
while all of them wait in the daemon's queue."
  (let ((processes (car (gethash root agentd--states))))
    (cond
     ((null processes) nil)
     ((any (lambda (process)
             (not (process-get process 'agentd-queued)))
           processes)
      "running")
     (t "queued"))))

(defun agentd--make-lighter (status root &optional locked)
  "Return the mode-line lighter for STATUS in ROOT.
When LOCKED is non-nil, the lighter marks the buffer read-only while
the agent edits its file."
  (when status
    (propertize
     (concat " agentd:" status (and locked ":locked"))
     'face (and locked 'warning)
     'help-echo
     (if locked
         (format "agentd: %s in %s; this buffer is read-only while the agent edits it"
                 status root)
       (format "agentd: %s in %s" status root)))))

(defun agentd--refresh-root (root)
  "Recompute ROOT's stored mode-line lighter from its live processes."
  (let ((state (agentd--state root t)))
    (setcdr state (agentd--make-lighter (agentd--status root) root)))
  (force-mode-line-update t))

;;;; File locking

(defvar-local agentd--locked nil
  "Non-nil while this buffer is temporarily locked read-only by agentd.")

(defun agentd--lock-file (process path)
  "Temporarily lock for PROCESS the buffer visiting PATH.
PATH is relative to the root of PROCESS unless absolute.  The buffer's
contents are never changed: it is made read-only.  A buffer with unsaved
user edits is left unlocked so the user can keep editing it."
  (let* ((file (expand-file-name path (process-get process 'agentd-root)))
         (buffer (find-buffer-visiting file)))
    (when (and agentd-lock-file-buffers buffer
               (not (buffer-local-value 'agentd--locked buffer)))
      (if (buffer-modified-p buffer)
          (message "agentd: %s has unsaved changes; leaving it unlocked"
                   (buffer-name buffer))
        (with-current-buffer buffer
          (process-put process 'agentd-locks
                       (cons (cons buffer buffer-read-only)
                             (process-get process 'agentd-locks)))
          (setq buffer-read-only t
                agentd--locked t)
          (force-mode-line-update t)
          (message "agentd: locked %s while the agent edits it"
                   (buffer-name buffer)))))))

(defun agentd--release-file-locks (process)
  "Restore buffers locked by PROCESS and revert clean external changes."
  (dolist (lock (process-get process 'agentd-locks))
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
  (process-put process 'agentd-locks nil))

;;;; Processes and records

(defun agentd--record (process record)
  "Process one agentd JSON RECORD from PROCESS.
Remember whether the run has a session, note when the daemon queues it,
keep the result for the sentinel, and lock visited file buffers before
the agent edits them."
  (let ((root (process-get process 'agentd-root)))
    (pcase (alist-get 'type record)
      ("session"
       (let ((id (alist-get 'id record)))
         (when (and id (not (string-empty-p id)))
           (puthash root t agentd--sessions))
         (process-put process 'agentd-queued nil)
         (agentd--refresh-root root)))
      ("result"
       (let ((id (alist-get 'session_id record)))
         ;; A run that fails before opening a session reports no session, so
         ;; the next prompt has to start a new one instead of continuing.
         (if (and id (not (string-empty-p id)))
             (puthash root t agentd--sessions)
           (remhash root agentd--sessions))
         (process-put process 'agentd-outcome
                      (or (alist-get 'outcome record) "error"))
         (process-put process 'agentd-error (alist-get 'error record))
         (process-put process 'agentd-queued nil)
         (agentd--refresh-root root)))
      ("queued"
       (let ((ahead (alist-get 'ahead record 1)))
         (process-put process 'agentd-queued t)
         (message "agentd: queued (%d %s ahead)" ahead
                  (if (= ahead 1) "run" "runs"))
         (agentd--refresh-root root)))
      ((guard (equal (alist-get 'kind record) "tool_call"))
       (when (member (alist-get 'tool_name record) '("write" "edit"))
         (let* ((arguments
                 (condition-case nil
                     (json-parse-string (or (alist-get 'arguments record) "")
                                        :object-type 'hash-table
                                        :array-type 'list
                                        :null-object nil
                                        :false-object nil)
                   (json-parse-error nil)))
                (path (and (hash-table-p arguments)
                           (gethash "path" arguments))))
           (when (and (stringp path) (not (string-empty-p path)))
             (agentd--lock-file process path))))))))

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
      (process-put process 'agentd-queued nil)
      (let* ((root (process-get process 'agentd-root))
             (state (agentd--state root)))
        (when state
          (setcar state (remq process (car state)))
          (agentd--refresh-root root)))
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
                  :name (format "agentd-stderr:%s" root)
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
                 :name (format "agentd:%s" root)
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

(defun agentd--run-arguments (root prompt)
  "Build `agentctl' arguments for PROMPT in ROOT.
The prompt continues the directory's newest session once this client has
seen one, and also while another prompt for ROOT is still in flight: the
daemon runs a directory's prompts in order, so that session exists by the
time this prompt starts."
  (let ((state (agentd--state root)))
    (append (list "do" "--json")
            (and (or (gethash root agentd--sessions)
                     (car state))
                 (list "--continue"))
            (list "--" prompt))))

(defun agentd--start-run (root prompt &optional context)
  "Run PROMPT asynchronously for ROOT.
When CONTEXT is non-nil, pass it to the model as prompt context.
Prompts that overlap with a running one are separate processes; the
daemon queues them behind the run in progress."
  (condition-case err
      (let ((process
             (agentd--start-process
              root
              (cons agentd-control-program (agentd--run-arguments root prompt))
              context)))
        (let* ((root (process-get process 'agentd-root))
               (state (agentd--state root t)))
          (setcar state (cons process (car state)))
          (agentd--refresh-root root))
        process)
    (error
     (message "agentd: %s" (error-message-string err))
     nil)))

;;;; Mode line indication

(defvar-local agentd--root-cache nil
  "Cached lookup key for this buffer's mode-line status.
A list of the `default-directory' it was resolved for, the value of
`agentd--roots-version' then, and the root key itself.")

(defun agentd--buffer-root ()
  "Return the `agentd--states' key for the current buffer, or nil.
The key is the closest root containing `default-directory', cached
buffer-locally and recomputed only when the directory changed or a root
was added."
  (let ((cache agentd--root-cache))
    (if (and cache
             (equal (nth 0 cache) default-directory)
             (= (nth 1 cache) agentd--roots-version))
        (nth 2 cache)
      (let ((directory (agentd--canonical default-directory))
            root)
        (maphash (lambda (candidate _state)
                   (when (and (string-prefix-p candidate directory)
                              (or (null root) (> (length candidate) (length root))))
                     (setq root candidate)))
                 agentd--states)
        (setq agentd--root-cache
              (list default-directory agentd--roots-version root))
        root))))

(defun agentd--daemon-status (directory)
  "Return the root and status of the daemon inhabiting DIRECTORY, or nil.
Run `agentctl status --json' synchronously in DIRECTORY.  The value is
a cons of the daemon's canonical root and `running' or `queued' for the
runs it has in flight, or nil when no daemon answers or none is in
flight."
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
             (runs (alist-get 'runs response))
             (root (alist-get 'root (alist-get 'daemon response))))
        (when (and runs root)
          (cons (agentd--canonical root)
                (if (cl-some (lambda (run)
                               (equal "running" (alist-get 'state run)))
                             runs)
                    "running"
                  "queued")))))))

(defun agentd--lighter ()
  "Return the mode-line lighter for `agentd-mode'."
  (when (bound-and-true-p agentd-mode)
    (let ((root (agentd--buffer-root)))
      (or (when root
            (if agentd--locked
                (agentd--make-lighter (agentd--status root) root t)
              (cdr (gethash root agentd--states))))
          (let ((daemon (agentd--daemon-status default-directory)))
            (when daemon
              (agentd--make-lighter (cdr daemon) (car daemon) agentd--locked)))))))

;;;###autoload
(define-minor-mode agentd-mode
  "Global minor mode showing agentd activity in the mode line.
In buffers whose project has a prompt in flight, the mode-line lighter
shows its status, `running' or `queued', followed by `:locked' while the
buffer is locked read-only because the agent edits its file.  Prompts
submitted by other clients are discovered from the daemon with
`agentctl status'."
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
        (unless (derived-mode-p 'comint-mode)
          (comint-mode))
        (setq-local default-directory root
                    comint-prompt-regexp "^> "
                    ;; Comint does its own line editing; keep the REPL from
                    ;; re-executing itself under rlwrap when the terminal
                    ;; description would otherwise allow it.
                    process-environment
                    (cons "AGENTD_SHELL_RLWRAP=1"
                          (cl-remove-if
                           (lambda (entry)
                             (string-prefix-p "AGENTD_SHELL_RLWRAP=" entry))
                           process-environment))))
      (make-comint-in-buffer (format "agentd:%s" root)
                             buffer agentd-control-program nil "shell"))
    (display-buffer buffer)))

(provide 'agentd)
;;; agentd.el ends here
