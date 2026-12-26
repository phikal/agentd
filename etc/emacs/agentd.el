;;; agentd.el --- Emacs client for agentd  -*- lexical-binding: t; -*-

;; Version: 0.1.0
;; Package-Requires: ((emacs "28.1") (compat "31"))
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

;; `agentd' opens a conversation for the current project, `agentd-do'
;; submits or queues a prompt, and `agentd-queue' edits pending prompts.
;; `agentd-mode' is a global minor mode whose mode-line lighter shows when
;; a running daemon owns the current directory and which models it has
;; recently run; `agentd-local-mode' toggles it in one buffer.  The client
;; uses only `agentd-do --json' and `agentctl --json'; it does not need a
;; daemon-specific Emacs protocol.
;;
;; Without a prefix argument, `agentd', `agentd-do', and `agentd-queue'
;; use the running daemon owning `default-directory', else the current
;; project's root, else `default-directory'.  With a prefix argument,
;; `agentd-do' prompts for the exact daemon, while `agentd' and
;; `agentd-queue' prompt for a project.
;;
;; In a transcript buffer:
;;   C-c C-c  send the prompt of the entry at point again
;;   C-c C-q  show the editable queue
;;   C-c C-p  choose a provider
;;   C-c C-m  choose a model
;;   C-c C-e  choose a reasoning effort
;;   C-c C-i  interrupt the running prompt
;;   C-c C-a  attach to a daemon run
;;   TAB      fold or unfold the entry at point
;;   C-c TAB  fold or unfold every entry
;; In a queue buffer, C-c C-c starts the entry at point, C-c C-k kills
;; it, C-c C-q returns to the transcript, M-<up> and M-<down> reorder
;; entries, and M-<left> and M-<right> demote and promote them.

;;; Code:

(require 'cl-lib)
(require 'compat)
(require 'json)
(require 'outline)
(require 'project)
(require 'seq)
(require 'subr-x)

(defgroup agentd nil
  "Emacs client for the agentd daemon."
  :group 'tools
  :prefix "agentd-")

(defcustom agentd-do-program "agentd-do"
  "Executable used to submit prompts."
  :type 'string)

(defcustom agentd-agentctl-program nil
  "Executable used for administration.
Nil means agentctl next to `agentd-do-program', or agentctl on `exec-path'."
  :type '(choice (const :tag "Find next to agentd-do" nil) string))

(defcustom agentd-prompt-history-limit 100
  "Maximum number of submitted prompts retained for completion."
  :type 'natnum)

(defcustom agentd-status-refresh 5
  "Seconds between refreshes of the `agentd-mode' mode-line lighter."
  :type 'natnum)

(defcustom agentd-lock-file-buffers t
  "Temporarily make visited file buffers read-only while the agent edits them."
  :type 'boolean)

(defvar agentd--conversations (make-hash-table :test #'equal))
(defvar agentd--history nil)
(defvar agentd--queue-counter 0)
(defvar-local agentd--buffer-conversation nil)
(defvar-local agentd--locked nil
  "Non-nil while `agentd-mode' should show this buffer as locked.")
(defvar agentd-mode)
(defvar agentd-local-mode)

(defconst agentd--queue-heading-regexp
  (rx bol (+ "*") " Queue entry " (group (+ digit)) (* space) eol))

(cl-defstruct (agentd--conversation (:constructor agentd--make-conversation))
  root buffer queue-buffer (session nil) (provider nil) (model nil) (effort nil)
  (selected-provider nil) (selected-model nil) (selected-effort nil)
  (process nil) (run-id nil) (pending nil) (stderr "") (locks nil))

(defun agentd--buffer-name (root suffix)
  "Return the buffer name for ROOT with SUFFIX."
  (format "*agentd%s: %s*" suffix (abbreviate-file-name root)))

(defun agentd--find-agentctl ()
  "Return the agentctl executable to use.
Prefer `agentd-agentctl-program', then a sibling of `agentd-do-program'
(including the .exe suffix of a dune build tree), then agentctl on
`exec-path'."
  (or agentd-agentctl-program
      (let* ((program (expand-file-name agentd-do-program))
             (directory (file-name-directory program))
             (sibling (and directory
                           (cl-some (lambda (name)
                                      (let ((candidate (expand-file-name name directory)))
                                        (and (file-executable-p candidate) candidate)))
                                    '("agentctl" "agentctl.exe")))))
        (or sibling "agentctl"))))

(defun agentd--call (program arguments directory)
  "Run PROGRAM with ARGUMENTS in DIRECTORY and return (STATUS OUTPUT ERROR)."
  (let ((default-directory (file-name-as-directory directory))
        (output (generate-new-buffer " *agentd-command*"))
        (errors (make-temp-file "agentd-command-errors-")))
    (unwind-protect
        (list (apply #'process-file program nil (list output errors) nil arguments)
              (with-current-buffer output (buffer-string))
              (with-temp-buffer
                (insert-file-contents errors)
                (buffer-string)))
      (kill-buffer output)
      (delete-file errors))))

(defun agentd--json-lines (text)
  "Parse newline-delimited JSON in TEXT, ignoring blank and invalid lines."
  (with-work-buffer
    (insert text)
    (goto-char (point-min))
    (let (records)
      (while (not (eobp))
        (skip-chars-forward " \t\r\n")
        (unless (eobp)
          (let ((start (point)))
            (condition-case nil
                (push (json-parse-buffer :object-type 'alist :array-type 'list
                                         :null-object nil :false-object nil)
                      records)
              (json-parse-error (goto-char start)))
            (forward-line 1))))
      (nreverse records))))

(defun agentd--json-call (program arguments directory)
  "Run a JSON administration command and return its records or signal an error."
  (pcase-let ((`(,status ,output ,error-text)
               (agentd--call program arguments directory)))
    (unless (and (integerp status) (zerop status))
      (error "%s" (string-trim (concat error-text output))))
    (agentd--json-lines output)))

(defun agentd--nonempty (value)
  "Return VALUE when it is a nonempty string, or nil."
  (and (stringp value) (not (string-empty-p value)) value))

;; ---- directories ----

(defun agentd--canonical (directory)
  "Return DIRECTORY as an absolute trailing-slash name.
Local directories have symlinks resolved; remote directories are only
expanded, so no Tramp connection is opened."
  (let ((expanded (expand-file-name directory)))
    (file-name-as-directory
     (if (file-remote-p expanded) expanded (file-truename expanded)))))

(defun agentd--local-directory ()
  "Return a local directory to run `agentctl' from."
  (if (file-remote-p default-directory)
      (expand-file-name "~/")
    default-directory))

(defun agentd--running-daemons ()
  "Return the canonical roots of the running agentd daemons."
  (mapcar (lambda (record)
            (agentd--canonical (alist-get 'root record)))
          (agentd--json-call (agentd--find-agentctl) '("list" "--json")
                             (agentd--local-directory))))

(defun agentd--daemon-root (&optional directory)
  "Return the closest running daemon root owning DIRECTORY, or nil."
  (let ((directory (agentd--canonical (or directory default-directory)))
        best)
    (dolist (root (ignore-errors (agentd--running-daemons)))
      (when (and (string-prefix-p root directory)
                 (or (null best) (> (length root) (length best))))
        (setq best root)))
    best))

(defun agentd--project-root (&optional directory)
  "Return the root of the project containing DIRECTORY, or nil."
  (let* ((directory (agentd--canonical (or directory default-directory)))
         (project (ignore-errors (project-current nil directory))))
    (when project
      (agentd--canonical (project-root project)))))

(defun agentd--default-root (&optional directory)
  "Return the directory for an agentd command in DIRECTORY.
Prefer the daemon owning DIRECTORY, then the current project's root, then
DIRECTORY itself."
  (let ((directory (agentd--canonical (or directory default-directory))))
    (or (agentd--daemon-root directory)
        (agentd--project-root directory)
        directory)))

(defun agentd--read-project ()
  "Prompt for a project directory with `project.el'."
  (let* ((prompter (if (boundp 'project-prompter)
                       project-prompter
                     #'project-prompt-project-dir))
         (directory (funcall prompter))
         (project (ignore-errors (project-current nil directory))))
    (agentd--canonical (or (and project (project-root project)) directory))))

(defun agentd--read-daemon ()
  "Prompt for the agentd daemon directory to use."
  (let* ((default (agentd--default-root))
         (roots (ignore-errors (agentd--running-daemons)))
         (choices (mapcar #'abbreviate-file-name roots)))
    (if choices
        (agentd--canonical
         (completing-read (format "Agentd daemon (default %s): "
                                  (abbreviate-file-name default))
                          choices nil nil nil nil (abbreviate-file-name default)))
      (read-directory-name "Agentd daemon: " default default t))))

;; ---- the daemon indicator ----

(defvar agentd--daemons nil
  "Cached daemons as (ROOT . MODELS) entries for `agentd-mode'.
ROOT is a canonical directory name, and MODELS the models recently run by
that daemon, newest first.")

(defvar agentd--timer nil
  "Timer refreshing `agentd--daemons', or nil.")

(defun agentd--recent-models (root)
  "Return the models recently run by the agentd daemon rooted at ROOT."
  (let ((records (ignore-errors
                   (agentd--json-call (agentd--find-agentctl) '("queue" "--json")
                                      root))))
    (cl-remove-duplicates
     (delq nil
           (mapcar (lambda (record)
                     (or (agentd--nonempty (alist-get 'model record))
                         (agentd--nonempty (alist-get 'provider record))))
                   records))
     :test #'equal)))

(defun agentd--refresh ()
  "Refresh `agentd--daemons' and the mode line."
  (setq agentd--daemons
        (ignore-errors
          (mapcar (lambda (root)
                    (cons root (agentd--recent-models root)))
                  (agentd--running-daemons))))
  (force-mode-line-update t))

(defun agentd--owning-daemon (&optional directory)
  "Return the cached daemon entry owning DIRECTORY, or nil."
  (let ((directory (agentd--canonical (or directory default-directory)))
        best)
    (dolist (daemon agentd--daemons)
      (when (and (string-prefix-p (car daemon) directory)
                 (or (null best)
                     (> (length (car daemon)) (length (car best)))))
        (setq best daemon)))
    best))

(defun agentd--lighter (local)
  "Return the mode-line lighter string for the daemon indicator.
When LOCAL is non-nil, return the lighter for `agentd-local-mode', which
stays empty while the global `agentd-mode' already shows the indicator."
  (let ((enabled (if local
                     (and agentd-local-mode (not agentd-mode))
                   agentd-mode)))
    (when enabled
      (if agentd--locked
          (propertize " agentd:locked"
                      'face 'warning
                      'help-echo "Read-only while an agentd agent edits this file")
        (when-let* ((daemon (agentd--owning-daemon)))
          (let ((models (cdr daemon)))
            (propertize
             (concat " agentd"
                     (when models
                       (format ":%s%s"
                               (mapconcat #'identity (seq-take models 2) ",")
                               (if (> (length models) 2)
                                   (format "+%d" (- (length models) 2))
                                 ""))))
             'help-echo
             (concat (format "agentd daemon %s" (car daemon))
                     (when models
                       (concat "\nmodels: " (string-join models ", ")))))))))))

(defun agentd--update-timer ()
  "Start the status refresh timer when the indicator is shown anywhere.
The timer stops once neither `agentd-mode' nor any buffer's
`agentd-local-mode' is active."
  (if (or agentd-mode
          (cl-some (lambda (buffer)
                     (and (local-variable-p 'agentd-local-mode buffer)
                          (buffer-local-value 'agentd-local-mode buffer)))
                   (buffer-list)))
      (unless (timerp agentd--timer)
        (setq agentd--timer
              (run-with-timer (max 1 agentd-status-refresh)
                              (max 1 agentd-status-refresh)
                              #'agentd--refresh)))
    (when (timerp agentd--timer)
      (cancel-timer agentd--timer)
      (setq agentd--timer nil))
    (setq agentd--daemons nil)))

;;;###autoload
(define-minor-mode agentd-mode
  "Global minor mode indicating an agentd daemon owns this directory.

The mode-line lighter shows \" agentd:MODEL...\" for the models the
owning daemon has recently run, or \" agentd:locked\" while the agent
edits the visited file.  To toggle the lighter in one buffer, use
`agentd-local-mode'."
  :global t
  :lighter (:eval (agentd--lighter nil))
  (when agentd-mode (agentd--refresh))
  (agentd--update-timer)
  (force-mode-line-update t))

;;;###autoload
(define-minor-mode agentd-local-mode
  "Show the agentd daemon indicator in this buffer only.
Unlike `agentd-mode', which applies to every buffer, this enables the
lighter just in the current buffer."
  :lighter (:eval (agentd--lighter t))
  (when agentd-local-mode (agentd--refresh))
  (agentd--update-timer)
  (force-mode-line-update))

;; ---- conversations ----

(defun agentd--conversation (&optional root)
  "Return the conversation for ROOT, or for `default-directory'."
  (gethash (agentd--canonical (or root default-directory)) agentd--conversations))

(defun agentd--current-conversation ()
  "Return the conversation of this buffer or of `default-directory'."
  (or (agentd--conversation)
      (and (buffer-live-p (bound-and-true-p agentd--buffer-conversation))
           agentd--buffer-conversation)
      (user-error "No agentd conversation for this directory")))

(defun agentd--status (conversation)
  "Return the mode-line status string for CONVERSATION."
  (let ((pending (length (agentd--conversation-pending conversation)))
        (run-id (agentd--conversation-run-id conversation)))
    (concat (if (process-live-p (agentd--conversation-process conversation))
                ":running"
              ":idle")
            (if (agentd--conversation-session conversation) " resumed" "")
            (if (> pending 0) (format " queued:%d" pending) "")
            (if run-id (format " run:%s" (substring run-id 0 (min 8 (length run-id)))) ""))))

(defun agentd--refresh-mode-line (conversation)
  "Refresh the mode-line status for CONVERSATION's buffers."
  (dolist (buffer (list (agentd--conversation-buffer conversation)
                        (agentd--conversation-queue-buffer conversation)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (setq mode-line-process (agentd--status conversation))
        (force-mode-line-update)))))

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
  "Return the editable body of the entry at point."
  (pcase-let ((`(,start ,end) (agentd--entry-bounds)))
    (unless start (user-error "Point is not in an agentd entry"))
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

;; ---- the prompt queue ----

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
  "Return the queue entry number at point, or nil."
  (save-excursion
    (unless (outline-on-heading-p) (outline-previous-heading))
    (when (looking-at agentd--queue-heading-regexp)
      (string-to-number (match-string 1)))))

(defun agentd--queue-entry-regexp (id)
  "Return a regexp matching the heading of queue entry ID."
  (rx bol (+ "*") " Queue entry " (literal (number-to-string id)) (* space) eol))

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
          (when (re-search-forward (agentd--queue-entry-regexp id) nil t)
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
            (setf (agentd--conversation-process conversation) process)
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

(defun agentd--parse-line (conversation line)
  "Parse one JSON LINE and render it in CONVERSATION."
  (unless (string-empty-p (string-trim line))
    (condition-case err
        (agentd--record conversation
                        (json-parse-string line :object-type 'alist :array-type 'list
                                           :null-object nil :false-object nil))
      (json-parse-error
       (agentd--insert-block conversation 2 "Protocol error"
                             (error-message-string err) 'agentd-error-face)))))

(defun agentd--process-filter (conversation process text)
  "Consume JSONL TEXT from PROCESS in CONVERSATION.
Incomplete lines stay in PROCESS until more output arrives."
  (let ((partial (concat (or (process-get process 'agentd-partial) "") text))
        (start 0) newline)
    (while (setq newline (string-search "\n" partial start))
      (agentd--parse-line conversation (substring partial start newline))
      (setq start (1+ newline)))
    (process-put process 'agentd-partial (substring partial start))))

(defun agentd--flush-partial (conversation process)
  "Render any unterminated JSON line left in PROCESS."
  (let ((partial (process-get process 'agentd-partial)))
    (unless (or (null partial) (string-empty-p (string-trim partial)))
      (agentd--parse-line conversation partial))
    (process-put process 'agentd-partial nil)))

(defun agentd--process-output (conversation process text)
  "Consume JSONL OUTPUT from PROCESS for CONVERSATION."
  (when (eq process (agentd--conversation-process conversation))
    (agentd--process-filter conversation process text)))

(defun agentd--process-sentinel (conversation process event)
  "Finish PROCESS for CONVERSATION after EVENT."
  (when (and (eq process (agentd--conversation-process conversation))
             (memq (process-status process) '(exit signal failed closed)))
    (agentd--flush-partial conversation process)
    (setf (agentd--conversation-process conversation) nil)
    (agentd--release-file-locks conversation)
    (agentd--refresh-mode-line conversation)
    (unless (string-empty-p (string-trim (agentd--conversation-stderr conversation)))
      (agentd--insert-block conversation 2 "Diagnostics"
                            (string-trim-right (agentd--conversation-stderr conversation))
                            'agentd-notice-face))
    (message "agentd: %s" (string-trim event))
    (when (default-value 'agentd-mode)
      (agentd--refresh))
    (agentd--start-next conversation)))

(defun agentd--record (conversation record)
  "Render one agentd JSON RECORD in CONVERSATION."
  (let ((type (alist-get 'type record))
        (kind (alist-get 'kind record)))
    (cond
     ((equal type "session")
      (setf (agentd--conversation-session conversation)
            (agentd--nonempty (alist-get 'id record))
            (agentd--conversation-provider conversation)
            (alist-get 'provider record)
            (agentd--conversation-model conversation)
            (alist-get 'model record)
            (agentd--conversation-effort conversation)
            (alist-get 'effort record))
      (agentd--refresh-mode-line conversation))
     ((equal type "result")
      (setf (agentd--conversation-run-id conversation)
            (alist-get 'run_id record)
            (agentd--conversation-session conversation)
            (or (agentd--nonempty (alist-get 'session_id record))
                (agentd--conversation-session conversation)))
      (let ((outcome (or (alist-get 'outcome record) "error")))
        (unless (member outcome '("complete" "interrupted"))
          (agentd--insert-block conversation 2 outcome
                                (or (alist-get 'error record) "Run failed")
                                'agentd-error-face)))
      (agentd--refresh-mode-line conversation))
     ((equal type "queued")
      (agentd--insert-block conversation 2 "Queued"
                            (format "%s run(s) ahead"
                                    (or (alist-get 'ahead record) 1))
                            'agentd-notice-face))
     ((equal type "retry")
      (agentd--insert-block conversation 2 "Retry"
                            (or (alist-get 'message record) "Retrying")
                            'agentd-notice-face))
     ((equal kind "user")
      (pcase (alist-get 'origin record)
        ("task_note" (agentd--insert-block conversation 2 "Task"
                                            (alist-get 'text record)
                                            'agentd-tool-face))
        ("compact_seed" (agentd--insert-block conversation 2 "Compacted" nil
                                              'agentd-notice-face))))
     ((equal kind "assistant")
      (let ((text (or (alist-get 'text record) "")))
        (unless (string-empty-p text)
          (agentd--insert-block conversation 2 "Agent" text 'agentd-assistant-face))))
     ((equal kind "tool_call")
      (agentd--tool-call conversation record))
     ((equal kind "tool_result")
      (let ((output (or (alist-get 'output record) "")))
        (unless (string-empty-p output)
          (agentd--insert-block conversation 3 "Result" output 'agentd-tool-face)))))))

(defun agentd--tool-arguments (record)
  "Return the parsed arguments of tool call RECORD, or nil."
  (condition-case nil
      (json-parse-string (or (alist-get 'arguments record) "")
                         :object-type 'alist :array-type 'list
                         :null-object nil :false-object nil)
    (json-parse-error nil)))

(defun agentd--tool-call (conversation record)
  "Render and, for file writes, lock the target of tool call RECORD."
  (let* ((name (or (alist-get 'tool_name record) "tool"))
         (arguments (agentd--tool-arguments record))
         (detail (or (alist-get 'command arguments)
                     (alist-get 'path arguments)
                     (alist-get 'id arguments)
                     (alist-get 'arguments record))))
    (agentd--insert-block conversation 2 name (format "%s" (or detail ""))
                          'agentd-tool-face)
    (when (and agentd-lock-file-buffers (member name '("write" "edit"))
               (agentd--nonempty (alist-get 'path arguments)))
      (agentd--lock-file conversation (alist-get 'path arguments)))))

(defun agentd--lock-file (conversation path)
  "Read-only lock the buffer visiting PATH for the duration of CONVERSATION."
  (let* ((root (agentd--conversation-root conversation))
         (file (expand-file-name path root))
         (buffer (find-buffer-visiting file)))
    (when (and buffer (not (assoc buffer (agentd--conversation-locks conversation))))
      (with-current-buffer buffer
        (push (list buffer buffer-read-only (buffer-modified-p)
                    (verify-visited-file-modtime buffer)
                    (local-variable-p 'agentd-local-mode)
                    agentd-local-mode)
              (agentd--conversation-locks conversation))
        (setq buffer-read-only t
              agentd--locked t)
        (agentd-local-mode 1)
        (force-mode-line-update)
        (message "agentd: locked %s while the agent edits it" (buffer-name))))))

(defun agentd--release-file-locks (conversation)
  "Restore buffers locked by CONVERSATION, reverting clean external changes."
  (dolist (lock (agentd--conversation-locks conversation))
    (pcase-let ((`(,buffer ,read-only ,modified ,_unchanged ,local ,mode) lock))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (let ((now-modified (buffer-modified-p)))
            (setq buffer-read-only nil)
            (when (and (not now-modified) (not modified)
                       (not (verify-visited-file-modtime buffer)))
              (revert-buffer :ignore-auto :no-confirm t))
            (setq buffer-read-only read-only
                  agentd--locked nil)
            (if local
                (setq-local agentd-local-mode mode)
              (kill-local-variable 'agentd-local-mode))
            (set-buffer-modified-p now-modified)
            (force-mode-line-update))))))
  (setf (agentd--conversation-locks conversation) nil))

;; ---- selection and attachment ----

(defun agentd--completing-provider (conversation)
  "Return provider completion candidates for CONVERSATION."
  (let ((records (agentd--json-call (agentd--find-agentctl)
                                    '("providers" "--json")
                                    (agentd--conversation-root conversation))))
    (mapcar (lambda (record)
              (let ((id (alist-get 'id record)))
                (propertize id 'agentd-provider record
                            'display
                            (format "%s%s" id
                                    (if (eq (alist-get 'available record) t)
                                        ""
                                      (format " (%s)"
                                              (or (alist-get 'reason record)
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
                                       (or (alist-get 'model record) ""))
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
                   :filter (lambda (proc text)
                             (agentd--process-filter conversation proc text))
                   :sentinel (lambda (proc event)
                               (agentd--flush-partial conversation proc)
                               (when (memq (process-status proc)
                                           '(exit signal failed closed))
                                 (message "agentd attach: %s"
                                          (string-trim event)))))))
    process))

(defun agentd--select-run (conversation)
  "Select a run known to CONVERSATION's daemon."
  (let* ((records (agentd--json-call (agentd--find-agentctl)
                                     '("queue" "--json")
                                     (agentd--conversation-root conversation)))
         (choices (mapcar (lambda (record)
                            (let ((id (alist-get 'run_id record)))
                              (propertize id 'agentd-run record
                                          'display
                                          (format "%s %s %s/%s" id
                                                  (or (alist-get 'state record) "?")
                                                  (or (alist-get 'provider record) "?")
                                                  (or (alist-get 'model record) "?")))))
                          records)))
    (unless choices (user-error "No runs for this directory"))
    (completing-read "Attach to run: " choices nil t)))

;; ---- faces and keymaps ----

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

(defvar agentd-transcript-mode-map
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
  "Keymap for `agentd-transcript-mode'.")

(defvar agentd-queue-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map agentd-transcript-mode-map)
    (define-key map (kbd "C-c C-k") #'agentd-kill-entry)
    (define-key map (kbd "C-c C-q") #'agentd)
    (define-key map (kbd "M-<up>") #'outline-move-subtree-up)
    (define-key map (kbd "M-<down>") #'outline-move-subtree-down)
    (define-key map (kbd "M-<left>") #'outline-promote)
    (define-key map (kbd "M-<right>") #'outline-demote)
    map)
  "Keymap for `agentd-queue-mode'.")

;; ---- major modes ----

(defun agentd--outline-level ()
  "Return the outline level of the heading at point, counting stars."
  (1- (length (match-string 0))))

(define-derived-mode agentd-transcript-mode outline-mode "Agentd"
  "Read-only, outline-foldable conversation with an agentd daemon.
\\{agentd-transcript-mode-map}"
  :interactive nil
  (setq buffer-read-only t
        outline-level #'agentd--outline-level
        outline-regexp "^\\*+ "))

(define-derived-mode agentd-queue-mode outline-mode "Agentd-Queue"
  "Editable outline of prompts waiting for an agentd daemon.
\\{agentd-queue-mode-map}"
  :interactive nil
  (setq buffer-read-only nil
        outline-level #'agentd--outline-level
        outline-regexp "^\\*+ "))

(defun agentd--make-transcript-buffer (conversation)
  "Create CONVERSATION's transcript buffer."
  (let ((buffer (get-buffer-create
                 (agentd--buffer-name (agentd--conversation-root conversation) ""))))
    (with-current-buffer buffer
      (agentd-transcript-mode)
      (setq agentd--buffer-conversation conversation
            default-directory (agentd--conversation-root conversation))
      (agentd--refresh-mode-line conversation))
    buffer))

(defun agentd--make-queue-buffer (conversation)
  "Create CONVERSATION's queue buffer."
  (let ((buffer (get-buffer-create
                 (agentd--buffer-name (agentd--conversation-root conversation)
                                      " queue"))))
    (with-current-buffer buffer
      (agentd-queue-mode)
      (setq agentd--buffer-conversation conversation
            default-directory (agentd--conversation-root conversation))
      (insert "* Pending prompts\n"
              "Edit entries, reorder them with M-<up> and M-<down>, then C-c C-c to send.\n"
              "C-c C-k deletes an entry; C-c C-q returns to the transcript.\n")
      (agentd--refresh-mode-line conversation))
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

;; ---- commands ----

;;;###autoload
(defun agentd (&optional directory)
  "Open an agentd conversation for DIRECTORY.

Interactively, use the running daemon owning `default-directory', else
the current project's root, else `default-directory'.  With a prefix
argument, prompt for a project."
  (interactive
   (list (if current-prefix-arg
             (agentd--read-project)
           (agentd--default-root))))
  (let* ((root (agentd--canonical (or directory (agentd--default-root))))
         (conversation (agentd--ensure-conversation root t)))
    (pop-to-buffer (agentd--conversation-buffer conversation))
    conversation))

;;;###autoload
(defun agentd-do (prompt &optional directory)
  "Submit PROMPT to the agentd daemon for DIRECTORY, or queue it when busy.

Interactively, submit the region or read PROMPT from the minibuffer.
Without a prefix argument use the running daemon owning
`default-directory', else the current project's root, else
`default-directory'.  With a prefix argument, prompt for the exact
daemon to use."
  (interactive
   (let* ((region (and (use-region-p)
                       (buffer-substring-no-properties
                        (region-beginning) (region-end))))
          (directory (if current-prefix-arg
                         (agentd--read-daemon)
                       (agentd--default-root)))
          (prompt (or region
                      (read-from-minibuffer "Agentd prompt (C-q C-j for newline): "
                                            nil nil nil 'agentd--history))))
     (list prompt directory)))
  (let* ((root (agentd--canonical (or directory (agentd--default-root))))
         (conversation (agentd--ensure-conversation root t)))
    (agentd--submit-or-edit conversation prompt)
    (pop-to-buffer (agentd--conversation-buffer conversation))))

;;;###autoload
(defun agentd-queue (&optional directory)
  "Edit the pending prompt queue for DIRECTORY.

Interactively, use the running daemon owning `default-directory', else
the current project's root, else `default-directory'.  With a prefix
argument, prompt for a project."
  (interactive
   (list (if current-prefix-arg
             (agentd--read-project)
           (agentd--default-root))))
  (let* ((root (agentd--canonical (or directory (agentd--default-root))))
         (conversation (agentd--ensure-conversation root t)))
    (pop-to-buffer (agentd--conversation-queue-buffer conversation))))

(defun agentd-send-entry ()
  "Send the prompt of the entry at point to the agentd daemon.
In a transcript, send the body of the entry at point.  In a queue, start
that entry immediately when idle, or leave it queued while busy."
  (declare (modes agentd-transcript-mode agentd-queue-mode))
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
  (declare (modes agentd-queue-mode))
  (interactive)
  (unless (derived-mode-p 'agentd-queue-mode)
    (user-error "Queue entries can only be killed in the queue buffer"))
  (agentd--delete-entry)
  (agentd--sync-queue (agentd--current-conversation)))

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

(defun agentd-attach ()
  "Attach this conversation to a selected daemon run."
  (declare (modes agentd-transcript-mode agentd-queue-mode))
  (interactive)
  (let ((conversation (agentd--current-conversation)))
    (agentd--attach conversation (agentd--select-run conversation))))

(defun agentd-cycle-entry ()
  "Fold or unfold the outline entry at point."
  (declare (modes agentd-transcript-mode agentd-queue-mode))
  (interactive)
  (if (get-char-property (point) 'invisible)
      (outline-show-subtree)
    (outline-hide-subtree)))

(defun agentd-cycle-all ()
  "Fold or unfold all conversation entries."
  (declare (modes agentd-transcript-mode agentd-queue-mode))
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

(defun agentd--interrupt (conversation)
  "Interrupt CONVERSATION's running prompt without killing its daemon run."
  (declare (modes agentd-transcript-mode agentd-queue-mode))
  (interactive (list (agentd--current-conversation)))
  (let ((process (agentd--conversation-process conversation)))
    (if (process-live-p process)
        (progn (interrupt-process process)
               (message "agentd: interruption requested"))
      (user-error "No agentd prompt is running"))))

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
