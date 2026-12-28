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
;; `agentd-transcript' opens a transcript buffer for the current project,
;; either a new one or one close by, such as the project's conversation.
;; `agentd-do' submits or queues a prompt and `agentd-queue' edits pending
;; prompts.

;;; Code:

(require 'cl-lib)
(require 'compat)
(require 'json)
(require 'outline)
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

(defcustom agentd-agentctl-program "agentctl"
  "Executable used for administration.
It defaults to `agentctl' on `exec-path', like `agentd-do-program'."
  :type 'string)

(defcustom agentd-lock-file-buffers t
  "Temporarily make visited file buffers read-only while the agent edits them."
  :type 'boolean)

(defcustom agentd-fold-tool-output t
  "Fold tool output in transcripts as it arrives.
When non-nil, new transcripts start with `agentd-tool-output-mode' enabled,
so the output of each tool call is hidden behind the tool call line;
expand it with `outline-cycle' or toggle all tool output with
`agentd-tool-output-mode'."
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
ROOT is a canonical directory name with a trailing slash.  BUFFER is the
transcript buffer and QUEUE-BUFFER the tabulated prompt queue.  SESSION,
PROVIDER, MODEL, and EFFORT hold the session values from the last agentd
record; SELECTED-PROVIDER, -MODEL, and -EFFORT hold explicit choices for the
next prompt.  PROCESS is the running client process, RUN-ID the last run
id, PENDING an ordered list of (ID . PROMPT) queue entries shown above the
transcript prompt and in the queue buffer, PENDING-CONTEXTS an alist of
(ID . CONTEXT) for queued prompts that carry context, PENDING-DEPENDENCIES
an alist of (ID . IDS) recording the queued entries that ID waits for,
NEXT-QUEUE-ID the next hidden queue id, STDERR accumulated diagnostics,
LOCAL-PROMPT the user message already rendered for the current run while
the daemon's matching user record is pending, and LOCKS the file buffers
temporarily locked while the agent edits them."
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
  (pending-contexts nil)
  (pending-dependencies nil)
  (next-queue-id 0)
  (stderr "")
  (local-prompt nil)
  (locks nil))

(defvar agentd--conversations (make-hash-table :test #'equal)
  "Map canonical project roots to their `agentd--conversation' structs.")

(defvar agentd--transcripts nil
  "List of all conversations that have or had transcript buffers.
Every conversation, whether the project's default or an additional
close-by transcript, is listed here once so commands treat them alike.")

(defvar-local agentd--buffer-conversation nil
  "Conversation whose transcript or queue is shown by this buffer.
Set in agentd transcript and queue buffers so commands work even when the
buffer's `default-directory' is not the conversation root.")

(defvar-local agentd--log-end-marker nil
  "Marker at the end of the log in a transcript buffer.
Log output is inserted here, before the pending queue block that is shown
above the input prompt.")

(defvar-local agentd--prompt-start-marker nil
  "Marker at the start of the read-only input prompt in a transcript buffer.
The pending queue block, when nonempty, lies between `agentd--log-end-marker'
and this marker.")

(defvar-local agentd--prompt-marker nil
  "Marker at the start of the editable input in a transcript buffer.
The read-only prompt indicator lies between `agentd--prompt-start-marker'
and this marker; text composed after it is submitted with RET.")

(defun agentd--buffer-name (root suffix)
  "Return the buffer name for ROOT with SUFFIX."
  (format "*agentd%s: %s*" suffix (abbreviate-file-name root)))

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

(defun agentd--register-conversation (conversation &optional root)
  "Record CONVERSATION as a transcript and, with ROOT, as its project's.
ROOT defaults to nil, which registers an additional transcript for a
project without changing the project's default conversation."
  (unless (memq conversation agentd--transcripts)
    (push conversation agentd--transcripts))
  (when root
    (puthash (agentd--canonical root) conversation agentd--conversations))
  conversation)

(defun agentd--drop-conversation (conversation)
  "Forget CONVERSATION after it could not be opened."
  (setq agentd--transcripts (delq conversation agentd--transcripts))
  (maphash (lambda (root registered)
             (when (eq registered conversation)
               (remhash root agentd--conversations)))
           agentd--conversations))

(defun agentd--conversation-status (conversation)
  "Return the mode-line status string for CONVERSATION."
  (if (not conversation)
      ""
    (let ((run-id (agentd--conversation-run-id conversation))
          (model (agentd--conversation-model conversation)))
      (concat (if (process-live-p (agentd--conversation-process conversation))
                  ":running"
                ":idle")
              (if model (concat " " model) "")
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


;;;; Transcript

(defface agentd-user
  '((t :weight bold))
  "Face for user prompts in agentd transcripts."
  :group 'agentd)

(defface agentd-assistant
  '((t :inherit italic))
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

(defface agentd-prompt
  '((t :inherit font-lock-keyword-face :weight bold))
  "Face for the input prompt at the end of an agentd transcript."
  :group 'agentd)

(defun agentd--fill-buffer (width)
  "Fill the current buffer's prose to WIDTH columns.
Leave fenced and indented code, headings, list items, and blockquotes
readable as Markdown without joining their lines into prose paragraphs."
  (let ((fill-column width)
        (adaptive-fill-mode t)
        (inhibit-read-only t))
    (goto-char (point-min))
    (while (not (eobp))
      (cond
       ((looking-at "^[ \t]*$")
        (forward-line 1))
       ((looking-at "^[ \t]*\\(```\\|~~~\\)")
        (let ((fence (match-string 1)))
          (forward-line 1)
          (while (and (not (eobp))
                      (not (looking-at
                            (concat "^[ \t]*" (regexp-quote fence)))))
            (forward-line 1))
          (unless (eobp)
            (forward-line 1))))
       ((looking-at "^[ \t]+\\S-")
        (while (and (not (eobp)) (looking-at "^[ \t]+\\S-"))
          (forward-line 1)))
       ((looking-at "^#")
        (forward-line 1))
       ((looking-at "^[ \t]*>")
        (let ((start (point))
              (prefix (save-excursion
                        (beginning-of-line)
                        (when (looking-at "^[ \t]*\\(?:>[ \t]*\\)+")
                          (match-string 0)))))
          (forward-line 1)
          (while (and (not (eobp)) (looking-at "^[ \t]*>"))
            (forward-line 1))
          (save-excursion
            (let ((fill-prefix prefix))
              (fill-region start (point))))))
       ((looking-at "^[ \t]*\\(?:[-*+]\\|[0-9]+\\.\\)[ \t]+")
        (let ((start (point)))
          (forward-line 1)
          (while (and (not (eobp))
                      (not (looking-at "^[ \t]*$"))
                      (not (looking-at
                            "^[ \t]*\\(?:[-*+]\\|[0-9]+\\.\\)[ \t]+"))
                      (not (looking-at "^#")))
            (forward-line 1))
          (save-excursion
            (fill-region start (point)))))
       (t
        (let ((start (point)))
          (forward-line 1)
          (while (and (not (eobp))
                      (not (looking-at "^[ \t]*$"))
                      (not (looking-at
                            "^[ \t]*\\(?:[-*+]\\|[0-9]+\\.\\)[ \t]+"))
                      (not (looking-at "^[ \t]*>"))
                      (not (looking-at "^#"))
                      (not (looking-at "^[ \t]*\\(```\\|~~~\\)"))
                      (not (looking-at "^[ \t]+\\S-")))
            (forward-line 1))
          (save-excursion
            (fill-region start (point)))))))))

(defun agentd--fill-text (text width)
  "Fill TEXT to WIDTH columns and return the result."
  (let ((buffer (generate-new-buffer " *agentd-fill*")))
    (unwind-protect
        (with-current-buffer buffer
          (insert text)
          (agentd--fill-buffer width)
          (buffer-string))
      (kill-buffer buffer))))


(defun agentd--add-face (string face)
  "Return STRING with FACE added below any existing faces."
  (if (string-empty-p string)
      string
    (with-temp-buffer
      (insert string)
      (add-face-text-property (point-min) (point-max) face t)
      (buffer-string))))

(defun agentd--render-assistant (conversation text)
  "Render assistant TEXT for insertion into CONVERSATION's transcript.
Wrap it to the transcript buffer's `fill-column' and apply the
`agentd-assistant' face."
  (let* ((buffer (agentd--conversation-buffer conversation))
         (width (if (buffer-live-p buffer)
                    (buffer-local-value 'fill-column buffer)
                  fill-column))
         (rendered (agentd--fill-text text width)))
    (agentd--add-face rendered 'agentd-assistant)))

(defun agentd--one-line (text)
  "Return TEXT with its line breaks replaced by spaces."
  (replace-regexp-in-string "[\n\r]" " " text))

(defun agentd--gutter-lines (output)
  "Return OUTPUT with a tab prefixed to every line, like agentctl shell.
A single trailing newline in OUTPUT is not turned into an empty row."
  (mapconcat (lambda (line) (concat "\t" line)) (string-lines output) "\n"))

(defun agentd--insert (conversation text &optional face)
  "Append TEXT to CONVERSATION's transcript with FACE and return its bounds.
Return (START END) when TEXT was inserted, otherwise nil.  When FACE is
non-nil it is applied to all of TEXT.  TEXT is inserted at the end of the
log, before the pending queue block and the transcript's input prompt, so a
prompt being composed stays at the end of the buffer; a window showing the
transcript follows the new output only when its point was already at the
end, so reading earlier output is not disturbed."
  (let ((buffer (agentd--conversation-buffer conversation))
        bounds)
    (when (and (buffer-live-p buffer) (not (string-empty-p text)))
      (with-current-buffer buffer
        (let* ((inhibit-read-only t)
               (window (get-buffer-window buffer))
               (follow (and window (= (window-point window) (point-max)))))
          (save-excursion
            (let ((insert-marker (or agentd--log-end-marker
                                     agentd--prompt-start-marker))
                  (prompt-start agentd--prompt-start-marker)
                  (prompt-end agentd--prompt-marker))
              (goto-char (or insert-marker (point-max)))
              ;; Advance the markers past the inserted log so the log stays
              ;; before the queue block, the prompt, and the composed text.
              (dolist (marker (list insert-marker prompt-start prompt-end))
                (when (markerp marker)
                  (set-marker-insertion-type marker t)))
              (let ((start (point)))
                (insert text)
                (when face
                  (put-text-property start (point) 'face face))
                (setq bounds (list start (point))))
              (dolist (marker (list insert-marker prompt-start prompt-end))
                (when (markerp marker)
                  (set-marker-insertion-type marker nil)))))
          (when (and window follow)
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
Like agentctl shell, prefer the command of bash, the path of the file tools,
and the id of wait, falling back to the raw JSON text on one line."
  (let ((value (and arguments
                    (pcase name
                      ("bash" (gethash "command" arguments))
                      ((or "read" "write" "edit") (gethash "path" arguments))
                      ("wait" (gethash "id" arguments))))))
    (agentd--one-line (if (stringp value) value arguments-json))))

(defun agentd--flag-foldable (function from to flag)
  "Call FUNCTION to flag FROM..TO, folding only tool output.
In an agentd transcript, outline treats model prose below a heading as
body, so hiding a heading's subtree would hide prose as well.  Restrict
hidden regions to text marked `agentd-foldable', leaving model prose
visible."
  (if (not (and flag (derived-mode-p 'agentd-transcript-mode)))
      (funcall function from to flag)
    ;; Show the range first, then re-hide only the foldable tool output in it.
    (funcall function from to nil)
    (save-excursion
      (goto-char from)
      (while (< (point) to)
        (let ((start (text-property-any (point) to 'agentd-foldable t)))
          (if (not start)
              (goto-char to)
            (let* ((run-end (or (next-single-property-change
                                 start 'agentd-foldable)
                                (point-max)))
                   ;; Include the newline ending the preceding heading so the
                   ;; fold starts right after it, but keep the body's own
                   ;; trailing newline visible so the next log line inserts on
                   ;; a line of its own.
                   (hide-start (if (and (> start from)
                                        (eq (char-before start) ?\n))
                                   (1- start)
                                 start))
                   (hide-end (min to (1- run-end))))
              (when (< hide-start hide-end)
                (funcall function hide-start hide-end t))
              (goto-char (max run-end (1+ start))))))))))

(advice-add 'outline-flag-region :around #'agentd--flag-foldable)

(defun agentd--fold-tool-output (conversation)
  "Fold the tool output just appended to CONVERSATION's transcript.
The output is the body of the preceding tool call heading; hide it so tool
results arrive collapsed.  Only the log is folded, never the pending queue
block or the input prompt after `agentd--log-end-marker'.  The fold keeps
the body's trailing newline visible so later log lines insert on a line of
their own instead of running together with the heading."
  (let ((buffer (agentd--conversation-buffer conversation)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (save-excursion
          (let ((end (or (marker-position agentd--log-end-marker)
                         (marker-position agentd--prompt-start-marker)
                         (point-max))))
            ;; Start from the log's last character, not the prompt, since the
            ;; prompt line is itself an outline heading.
            (goto-char (1- end))
            (when (ignore-errors (outline-back-to-heading))
              (outline-end-of-heading)
              ;; Fold from the heading's trailing newline through the body,
              ;; but leave the body's own trailing newline visible: standard
              ;; outline folding would hide it too, gluing the next log line
              ;; onto the heading.  Keeping the fold start at the heading's
              ;; newline also lets `outline-cycle' recognise it as folded.
              (outline-flag-region (point) (1- end) t))))))))

(define-minor-mode agentd-tool-output-mode
  "Show or hide tool output in an agentd transcript buffer.
When enabled, the tab-indented output of each tool call is hidden behind
its tool call line; disabling reveals all tool output.  Toggle with
\\[agentd-tool-output-mode] in a transcript buffer."
  :init-value nil
  :lighter " Agentd-Out"
  (if agentd-tool-output-mode
      (outline-flag-region (point-min) (point-max) t)
    (outline-flag-region (point-min) (point-max) nil)))

(define-minor-mode agentd-quiet-mode
  "Hide tool calls in transcript buffers."
  :init-value nil
  :lighter " Quiet"
  (if agentd-tool-output-mode
      (push 'agentd-tool buffer-invisibility-spec)
    (cl-callf2 delq 'agentd-tool buffer-invisibility-spec)))

(defun agentd--record (conversation record)
  "Render one agentd JSON RECORD in CONVERSATION.
The transcript mirrors agentctl shell: assistant text is highlighted, user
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
       (setf (agentd--conversation-local-prompt conversation) nil)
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
             (if (and (agentd--conversation-local-prompt conversation)
                          (equal text (agentd--conversation-local-prompt conversation)))
                 (setf (agentd--conversation-local-prompt conversation) nil)
               (unless (string-empty-p text)
                 (agentd--line conversation (concat "> " text) 'agentd-user)))))))
       ("assistant"
        (let ((text (or (alist-get 'text record) "")))
          (unless (string-empty-p text)
            (agentd--line conversation
                           (agentd--render-assistant conversation text)))))
       ("tool_call"
        (let* ((name (or (alist-get 'tool_name record) "tool"))
               (arguments-json (or (alist-get 'arguments record) ""))
               (arguments (agentd--tool-arguments arguments-json))
               (detail (agentd--tool-detail name arguments arguments-json))
               (start (point)))
          (agentd--line conversation (format "[%s] %s" name detail)
                         'agentd-tool-call)
          (when (and agentd-lock-file-buffers
                     (member name '("write" "edit"))
                     arguments)
            (let ((path (gethash "path" arguments)))
              (when (and (stringp path) (not (string-empty-p path)))
                (agentd--lock-file conversation path))))
          (put-text-property start (point) 'invisible 'agentd-tool)))
       ("tool_result"
        (let ((output (or (alist-get 'output record) "")))
          (unless (string-empty-p output)
            (let ((bounds (agentd--line conversation
                                        (agentd--gutter-lines output)
                                        'agentd-tool-output)))
              (when bounds
                (with-current-buffer (agentd--conversation-buffer conversation)
                  (let ((inhibit-read-only t))
                    (put-text-property (car bounds) (cadr bounds)
                                       'agentd-foldable t)
                    (put-text-property (car bounds) (cadr bounds)
                                       'invisible 'agentd-tool))
                  (when agentd-tool-output-mode
                    (agentd--fold-tool-output conversation))))))))
       (_ nil)))))


;;;; Processes

(defun agentd--read-json ()
  "Read and return the JSON value at point as an alist."
  (json-parse-buffer :object-type 'alist
                     :array-type 'list
                     :null-object nil
                     :false-object nil))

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
             (agentd--line conversation
                            (concat "protocol error: " (error-message-string err))
                            'error))))))))

(defun agentd--process-sentinel (process event)
  "Finish PROCESS after EVENT and update its conversation."
  (let ((conversation (process-get process 'agentd-conversation))
        (buffer (process-get process 'agentd-buffer))
        (stderr-buffer (process-get process 'agentd-stderr-buffer)))
    (when (and conversation
               (eq process (agentd--conversation-process conversation))
               (memq (process-status process)
                     '(exit signal failed closed)))
      (agentd--flush-partial process)
      (setf (agentd--conversation-process conversation) nil
            (agentd--conversation-local-prompt conversation) nil)
      (when (buffer-live-p buffer) (kill-buffer buffer))
      (let ((stderr (string-trim
                     (agentd--conversation-stderr conversation))))
        (unless (string-empty-p stderr)
          (agentd--line conversation stderr 'agentd-notice)))
      (when (buffer-live-p stderr-buffer)
        (kill-buffer stderr-buffer))
      (agentd--release-file-locks conversation)
      (agentd--update-mode-lines conversation)
      (message "agentd: %s" (string-trim event))
      (agentd--start-next conversation))))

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
  "Build `agentctl do' arguments for PROMPT in CONVERSATION."
  (let ((session (agentd--conversation-session conversation))
        (provider (agentd--conversation-selected-provider conversation))
        (model (agentd--conversation-selected-model conversation))
        (effort (agentd--conversation-selected-effort conversation)))
    (append
     (list "do" "--json")
     (and session (not (string-empty-p session))
          (list "--resume" session))
     (and provider (not (string-empty-p provider))
          (list "--provider" provider))
     (and model (not (string-empty-p model))
          (list "--model" model))
     (and effort (not (string-empty-p effort))
          (list "--effort" effort))
     (list "--" prompt))))

(defun agentd--with-context (prompt context)
  "Return the user message `agentctl do' forms for PROMPT and CONTEXT.
`agentctl do' trims its positional prompt and piped context and joins
them with a blank line."
  (let ((prompt (string-trim prompt))
        (context (and context (string-trim context))))
    (if (and context (not (string-empty-p context)))
        (concat prompt "\n\n" context)
      prompt)))

(defun agentd--start-run (conversation prompt &optional context)
  "Run PROMPT asynchronously in CONVERSATION.
When CONTEXT is non-nil, pass it to the model as prompt context."
  (when (process-live-p (agentd--conversation-process conversation))
    (error "An agentd prompt is already running"))
  (agentd--release-file-locks conversation)
  (let* ((context (and context
                       (not (string-empty-p (string-trim context)))
                       context))
         (text (agentd--with-context prompt context)))
    (setf (agentd--conversation-run-id conversation) nil
          (agentd--conversation-local-prompt conversation) text)
    (unless (string-empty-p (string-trim prompt))
      (agentd--line conversation (concat "> " text) 'agentd-user))
    (condition-case err
        (let ((process
               (agentd--start-process
                conversation
                (cons agentd-do-program
                      (agentd--run-arguments conversation prompt))
                context)))
          (setf (agentd--conversation-process conversation) process)
          (agentd--update-mode-lines conversation))
      (error
       (setf (agentd--conversation-local-prompt conversation) nil)
       (agentd--line conversation
                      (concat "error: " (error-message-string err)) 'error)
       (agentd--start-next conversation)))))


;;;; Queue

(defconst agentd--prompt-history-limit 100
  "Maximum number of submitted prompts retained for completion.")

(defvar agentd--history nil
  "Prompt history for `agentctl do', newest first.")

(defun agentd--queue-id-string (id)
  "Return queue entry ID as the short string shown in the UI."
  (if (stringp id) id (number-to-string id)))

(defun agentd--queue-entry-dependencies (conversation id)
  "Return the queue entry ids that CONVERSATION's entry ID waits for."
  (cdr (assq id (agentd--conversation-pending-dependencies conversation))))

(defun agentd--queue-set-dependencies (conversation id dependencies)
  "Record that CONVERSATION's queue entry ID waits for DEPENDENCIES."
  (let ((alist (assq-delete-all id
                                (agentd--conversation-pending-dependencies
                                 conversation))))
    (when dependencies
      (push (cons id (delete-dups (copy-sequence dependencies))) alist))
    (setf (agentd--conversation-pending-dependencies conversation) alist)))

(defun agentd--queue-clear-entry-dependencies (conversation id)
  "Forget the dependencies recorded for CONVERSATION's queue entry ID."
  (setf (agentd--conversation-pending-dependencies conversation)
        (assq-delete-all
         id (agentd--conversation-pending-dependencies conversation))))

(defun agentd--queue-drop-dependency-references (conversation id)
  "Remove queue entry ID from the dependency lists of remaining entries.
CONVERSATION is the queue's conversation.  Removing a dependency drops it
from entries that wait for it, so a deleted entry does not strand others."
  (let ((alist (agentd--conversation-pending-dependencies conversation)))
    (dolist (entry alist)
      (setcdr entry (remove id (cdr entry))))
    (setf (agentd--conversation-pending-dependencies conversation)
          (cl-remove-if-not #'cdr alist))))

(defun agentd--queue-forget-dependencies (conversation id)
  "Forget CONVERSATION's queue entry ID and every edge touching it."
  (agentd--queue-clear-entry-dependencies conversation id)
  (agentd--queue-drop-dependency-references conversation id))

(defun agentd--queue-dependency-reaches-p (conversation start target)
  "Return non-nil when CONVERSATION's entry START depends on TARGET."
  (let ((seen nil))
    (cl-labels ((visit (id)
                  (unless (member id seen)
                    (push id seen)
                    (or (equal id target)
                        (cl-some #'visit
                                 (agentd--queue-entry-dependencies
                                  conversation id))))))
      (visit start))))

(defun agentd--queue-add-dependency (conversation id dependency)
  "Make CONVERSATION's queue entry ID wait for another entry DEPENDENCY.
Signal a `user-error' when either entry is not queued or when the new
dependency would close a cycle in the queue's DAG."
  (let ((pending (agentd--conversation-pending conversation)))
    (unless (assq id pending)
      (user-error "No such queue entry: %s" id))
    (unless (assq dependency pending)
      (user-error "No such queue entry: %s" dependency))
    (when (equal id dependency)
      (user-error "A queue entry cannot depend on itself"))
    (when (agentd--queue-dependency-reaches-p conversation dependency id)
      (user-error "Dependency would create a cycle"))
    (let ((dependencies (agentd--queue-entry-dependencies conversation id)))
      (unless (member dependency dependencies)
        (setq dependencies (append dependencies (list dependency)))
        (agentd--queue-set-dependencies conversation id dependencies))
      dependencies)))

(defun agentd--queue-remove-dependency (conversation id dependency)
  "Remove queue entry DEPENDENCY from CONVERSATION's entry ID."
  (let ((pending (agentd--conversation-pending conversation)))
    (unless (assq id pending)
      (user-error "No such queue entry: %s" id))
    (let ((dependencies (agentd--queue-entry-dependencies conversation id)))
      (unless (member dependency dependencies)
        (user-error "Queue entry %s does not depend on %s"
                    (agentd--queue-id-string id)
                    (agentd--queue-id-string dependency)))
      (agentd--queue-set-dependencies
       conversation id (remove dependency dependencies))
      (agentd--queue-entry-dependencies conversation id))))

(defun agentd--queue-entry-ready-p (conversation id pending)
  "Return non-nil when CONVERSATION's entry ID waits on no entry in PENDING."
  (cl-notany (lambda (dependency) (assq dependency pending))
             (agentd--queue-entry-dependencies conversation id)))

(defun agentd--queue-entries ()
  "Return `tabulated-list-entries' for the current queue buffer."
  (let ((conversation agentd--buffer-conversation))
    (mapcar (lambda (entry)
              (let ((id (car entry)))
                (list id
                      (vector (agentd--queue-id-string id)
                              (mapconcat #'agentd--queue-id-string
                                         (agentd--queue-entry-dependencies
                                          conversation id)
                                         ", ")
                              (cdr entry)))))
            (agentd--conversation-pending conversation))))

(defun agentd--queue-block-text (conversation)
  "Return the transcript text showing CONVERSATION's pending queue.
Each pending prompt is one notice line directly above the input prompt,
with its internal line breaks folded to spaces like the TUI front end."
  (mapconcat (lambda (entry)
               (let ((dependencies (agentd--queue-entry-dependencies
                                    conversation (car entry))))
                 (concat "  queued: " (agentd--one-line (cdr entry))
                         (if dependencies
                             (format " (after %s)"
                                     (mapconcat #'agentd--queue-id-string
                                                dependencies ", "))
                           "")
                         "\n")))
             (agentd--conversation-pending conversation)
             ""))

(defun agentd--refresh-queue-block (conversation)
  "Draw CONVERSATION's pending queue between its log and input prompt."
  (let ((buffer (agentd--conversation-buffer conversation)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (when (and (markerp agentd--log-end-marker)
                   (eq (marker-buffer agentd--log-end-marker) buffer)
                   (markerp agentd--prompt-start-marker)
                   (eq (marker-buffer agentd--prompt-start-marker) buffer))
          (let ((inhibit-read-only t)
                (buffer-undo-list t))
            (save-excursion
              (goto-char agentd--log-end-marker)
              (delete-region agentd--log-end-marker
                             agentd--prompt-start-marker)
              (goto-char agentd--log-end-marker)
              ;; The queue block sits before the prompt, so the prompt marker
              ;; advances past the inserted text while the log end stays put.
              (set-marker-insertion-type agentd--prompt-start-marker t)
              (insert (propertize (agentd--queue-block-text conversation)
                                  'face 'agentd-notice))
              (set-marker-insertion-type agentd--prompt-start-marker nil))))))))

(defun agentd--queue-refresh (conversation)
  "Redraw CONVERSATION's pending queue in its transcript and queue buffers."
  (agentd--refresh-queue-block conversation)
  (let ((buffer (agentd--conversation-queue-buffer conversation)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (tabulated-list-print t)))))

(defun agentd--queue-entry-context (conversation id)
  "Return the context attached to queue entry ID in CONVERSATION."
  (cdr (assq id (agentd--conversation-pending-contexts conversation))))

(defun agentd--clear-queue-context (conversation id)
  "Forget the context attached to queue entry ID in CONVERSATION."
  (setf (agentd--conversation-pending-contexts conversation)
        (assq-delete-all id (agentd--conversation-pending-contexts conversation))))

(defun agentd--enqueue (conversation prompt &optional context after)
  "Append PROMPT to CONVERSATION's queue and return its hidden id.
When CONTEXT is non-nil, keep it with PROMPT and send it to the model
when the prompt starts.  AFTER is an optional queue id or list of queue ids
that this entry waits for."
  (let* ((id (1+ (agentd--conversation-next-queue-id conversation)))
         (dependencies (cond ((null after) nil)
                             ((listp after) (copy-sequence after))
                             (t (list after))))
         (pending (agentd--conversation-pending conversation)))
    (dolist (dependency dependencies)
      (unless (assq dependency pending)
        (user-error "No such queue entry: %s"
                    (agentd--queue-id-string dependency))))
    (setf (agentd--conversation-next-queue-id conversation) id
          (agentd--conversation-pending conversation)
          (append pending (list (cons id prompt))))
    (when dependencies
      (agentd--queue-set-dependencies conversation id dependencies))
    (when (and context (not (string-empty-p (string-trim context))))
      (setf (agentd--conversation-pending-contexts conversation)
            (cons (cons id context)
                  (agentd--conversation-pending-contexts conversation))))
    (agentd--queue-refresh conversation)
    (agentd--update-mode-lines conversation)
    id))

(defun agentd--start-next (conversation)
  "Start the first ready pending queue entry of CONVERSATION when idle.
Entries wait for the queue entries they depend on, so a blocked entry at
the head of the queue does not stop later entries that can already run."
  (unless (process-live-p (agentd--conversation-process conversation))
    (when (agentd--conversation-pending conversation)
      (let* ((old (agentd--conversation-pending conversation))
             (pending (cl-remove-if
                       (lambda (entry)
                         (string-empty-p (string-trim (cdr entry))))
                       old))
             (kept-ids (mapcar #'car pending)))
        ;; Drop blank entries together with their dependency edges.
        (dolist (entry old)
          (unless (memq (car entry) kept-ids)
            (agentd--queue-forget-dependencies conversation (car entry))))
        (setf (agentd--conversation-pending conversation) pending)
        (let* ((entry (cl-find-if
                       (lambda (candidate)
                         (agentd--queue-entry-ready-p
                          conversation (car candidate) pending))
                       pending))
               (prompt nil)
               (context nil))
          (when entry
            (let ((id (car entry)))
              (setq prompt (cdr entry)
                    context (agentd--queue-entry-context conversation id))
              (setf (agentd--conversation-pending conversation)
                    (delq entry pending))
              (agentd--clear-queue-context conversation id)
              (agentd--queue-forget-dependencies conversation id)))
          (agentd--queue-refresh conversation)
          (agentd--update-mode-lines conversation)
          (when prompt
            (agentd--start-run conversation prompt context)))))))

(defun agentd--submit-or-edit (conversation prompt &optional context after)
  "Start PROMPT, or append it to CONVERSATION's queue while busy.
When CONTEXT is non-nil, send it to the model alongside the prompt.
AFTER optionally names queue entries that PROMPT waits for."
  (when (string-empty-p (string-trim prompt))
    (user-error "Empty prompt"))
  (setq agentd--history
        (cons prompt (seq-take (delete prompt agentd--history)
                               (1- (max 1 agentd--prompt-history-limit)))))
  (if (process-live-p (agentd--conversation-process conversation))
      (agentd--enqueue conversation prompt context after)
    (if after
        (let ((id (agentd--enqueue conversation prompt context after)))
          ;; An idle client can still have waiting entries carrying dependencies
          ;; from before; let the ready one start first.
          (agentd--start-next conversation)
          id)
      (agentd--start-run conversation prompt context))))

(defun agentd--queue-move (conversation id delta)
  "Move queue entry ID by DELTA positions in CONVERSATION."
  (let* ((pending (agentd--conversation-pending conversation))
         (entry (assoc id pending)))
    (unless entry
      (error "No such queue entry: %s" id))
    (let* ((position (cl-position entry pending :test #'equal))
           (rest (remove entry pending))
           (new-position (+ position delta)))
      (when (<= 0 new-position (length rest))
        (setf (agentd--conversation-pending conversation)
              (append (seq-take rest new-position)
                      (list entry)
                      (nthcdr new-position rest)))))))

(defun agentd--queue-move-current (delta)
  "Move the queue entry at point by DELTA positions."
  (let* ((conversation (agentd--current-conversation))
         (id (tabulated-list-get-id)))
    (unless id (user-error "No queue entry at point"))
    (agentd--queue-move conversation id delta)
    (agentd--queue-refresh conversation)
    (agentd--update-mode-lines conversation)))

(defvar-keymap agentd-queue-mode-map
  :doc "Keymap for `agentd-queue-mode'."
  "RET" #'agentd-queue-edit
  "e" #'agentd-queue-edit
  "s" #'agentd-queue-start
  "a" #'agentd-queue-add-dependency
  "r" #'agentd-queue-remove-dependency
  "k" #'agentd-kill-entry
  "M-<up>" #'agentd-queue-move-up
  "M-<down>" #'agentd-queue-move-down)

(define-derived-mode agentd-queue-mode tabulated-list-mode "Agentd-Queue"
  "Prompt queue of an agentd conversation.
Entries are stored in the conversation and displayed with `tabulated-list-mode'.
The ID column names an entry, and the After column lists the entries it
waits for before it is started.  Edit entries with `agentd-queue-edit',
add or remove dependencies with `agentd-queue-add-dependency' and
`agentd-queue-remove-dependency', and reorder them with
`agentd-queue-move-up' and `agentd-queue-move-down'.
\\{agentd-queue-mode-map}"
  :interactive nil
  (setq tabulated-list-format [("ID" 4 t) ("After" 10 t) ("Prompt" 0 nil)]
        tabulated-list-entries #'agentd--queue-entries
        tabulated-list-padding 0
        mode-line-process
        '(:eval (agentd--conversation-status agentd--buffer-conversation)))
  (tabulated-list-init-header))

(defun agentd-queue-edit ()
  "Edit the queued prompt on the current line in the minibuffer.
Any context attached to the queued prompt is kept."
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

(defun agentd--queue-read-entry-id (conversation prompt &optional candidates)
  "Read a queue entry id of CONVERSATION with PROMPT.
CANDIDATES defaults to every pending entry.  Return the id."
  (let* ((pending (agentd--conversation-pending conversation))
         (entries (if candidates
                      (cl-remove-if-not
                       (lambda (entry) (memq (car entry) candidates))
                       pending)
                    pending))
         (labels (mapcar (lambda (entry)
                           (cons (format "%s  %s"
                                         (agentd--queue-id-string (car entry))
                                         (agentd--one-line (cdr entry)))
                                 (car entry)))
                         entries)))
    (unless entries
      (user-error "No queue entry to choose"))
    (let ((choice (completing-read prompt labels nil t)))
      (cdr (assoc choice labels)))))

(defun agentd-queue-add-dependency ()
  "Make the queued prompt on the current line wait for another entry."
  (declare (modes agentd-queue-mode))
  (interactive)
  (let* ((conversation (agentd--current-conversation))
         (id (tabulated-list-get-id))
         (pending (agentd--conversation-pending conversation)))
    (unless (assq id pending)
      (user-error "No queue entry at point"))
    (let* ((others (mapcar #'car (cl-remove id pending :key #'car :test #'eql)))
           (dependency
            (agentd--queue-read-entry-id
             conversation "Wait for queue entry: " others)))
      (agentd--queue-add-dependency conversation id dependency)
      (agentd--queue-refresh conversation)
      (agentd--update-mode-lines conversation))))

(defun agentd-queue-remove-dependency ()
  "Remove a dependency from the queued prompt on the current line."
  (declare (modes agentd-queue-mode))
  (interactive)
  (let* ((conversation (agentd--current-conversation))
         (id (tabulated-list-get-id))
         (dependencies (and id (agentd--queue-entry-dependencies
                                conversation id))))
    (unless (assq id (agentd--conversation-pending conversation))
      (user-error "No queue entry at point"))
    (unless dependencies
      (user-error "Queue entry has no dependencies"))
    (let ((dependency
           (if (cdr dependencies)
               (agentd--queue-read-entry-id
                conversation "Drop dependency: " dependencies)
             (car dependencies))))
      (agentd--queue-remove-dependency conversation id dependency)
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
      (let ((context (agentd--queue-entry-context conversation id)))
        (agentd--clear-queue-context conversation id)
        (setf (agentd--conversation-pending conversation)
              (delq entry (agentd--conversation-pending conversation)))
        (agentd--queue-forget-dependencies conversation id)
        (agentd--queue-refresh conversation)
        (agentd--update-mode-lines conversation)
        (agentd--start-run conversation (cdr entry) context)))))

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
    (agentd--queue-forget-dependencies conversation id)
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


;;;; Transcript buffer

(defconst agentd--outline-regexp
  "^\\(\\[[^]]+\\]\\|> \\|queued \\|retrying \\|error: \\)"
  "Regexp matching transcript lines that start an outline heading.
Tool calls and bracketed notices ([bash], [interrupted], ...), user
prompts (\"> ...\"), and single-line status messages are headings; model
prose and tool output are body.")

(defun agentd--update-prompt ()
  "Insert the read-only \"> \" input prompt in the current transcript buffer.
The prompt between `agentd--prompt-start-marker' and `agentd--prompt-marker'
carries the `agentd-prompt' face, is read-only, and is rear-nonsticky so
text typed after it does not inherit the prompt's face or the log's last
face."
  (let ((buffer-undo-list t)
        (inhibit-read-only t))
    (save-excursion
      (delete-region agentd--prompt-start-marker agentd--prompt-marker)
      (goto-char agentd--prompt-start-marker)
      (let ((start (point)))
        (insert-before-markers "> ")
        (set-marker agentd--prompt-start-marker start)
        (unless (zerop (- (marker-position agentd--prompt-marker)
                          (marker-position agentd--prompt-start-marker)))
          (add-text-properties
           agentd--prompt-start-marker agentd--prompt-marker
           (list 'face 'agentd-prompt
                 'read-only t
                 'field 'agentd-prompt
                 'rear-nonsticky t)))))))

(defvar-keymap agentd-transcript-mode-map
  :doc "Keymap for `agentd-transcript-mode'."
  :parent outline-minor-mode-cycle-map
  "RET" #'agentd-transcript-send
  "C-c C-o" #'agentd-tool-output-mode)

(define-derived-mode agentd-transcript-mode fundamental-mode "Agentd"
  "Editable transcript of an agentd conversation.
The log can be edited in place, and the prompt composed after the read-only
\"> \" indicator is submitted with \\[agentd-transcript-send].
Pending prompts are shown as `queued:' notice lines directly above the
prompt.
Tool calls are highlighted and their tab-indented output can be folded with
outline-minor-mode (\\[outline-cycle] on a tool call line), or all tool
output can be shown or hidden together with `agentd-tool-output-mode'
(\\[agentd-tool-output-mode]).  Tool calls,
bracketed notices, user prompts, and single-line status messages are
outline headings; model prose and tool output are body.  Model prose is
filled to the transcript buffer's `fill-column'.

The mode deliberately does not derive from `text-mode' so that prose modes
installed in `text-mode-hook' (for example `auto-fill-mode',
`flyspell-mode', or font-locking modes) do not wrap the prompt or clear the
faces applied to transcript lines.
\\{agentd-transcript-mode-map}"
  :interactive nil
  (unless (and (markerp agentd--prompt-marker)
               (eq (marker-buffer agentd--prompt-marker) (current-buffer)))
    (setq-local agentd--prompt-start-marker (point-max-marker))
    (setq-local agentd--prompt-marker (point-max-marker))
    (agentd--update-prompt)
    (setq-local agentd--log-end-marker
                (copy-marker (marker-position agentd--prompt-start-marker)))
    (goto-char (point-max)))
  (setq-local outline-regexp agentd--outline-regexp)
  (setq-local outline-level (lambda () 1))
  (setq-local outline-minor-mode-cycle t)
  (setq-local outline-minor-mode-highlight nil)
  (outline-minor-mode 1)
  (when agentd-fold-tool-output
    (agentd-tool-output-mode 1))
  (setq-local mode-line-process
              '(:eval (agentd--conversation-status
                       agentd--buffer-conversation))))

(defun agentd-transcript-send ()
  "Submit the prompt composed at the end of the transcript buffer.
With point in the log, move to the prompt.  With point after
`agentd--prompt-marker', send the prompt text to the daemon and clear it."
  (declare (modes agentd-transcript-mode))
  (interactive)
  (let ((conversation (agentd--current-conversation)))
    (if (< (point) agentd--prompt-marker)
        (goto-char (point-max))
      (let ((prompt (buffer-substring-no-properties
                     agentd--prompt-marker (point-max))))
        (if (string-empty-p (string-trim prompt))
            (user-error "Empty prompt")
          (delete-region agentd--prompt-marker (point-max))
          (goto-char (point-max))
          (agentd--submit-or-edit conversation prompt))))))

(defun agentd--make-transcript-buffer (conversation)
  "Create and initialize CONVERSATION's transcript buffer."
  (let ((buffer (get-buffer-create
                 (generate-new-buffer-name
                  (agentd--buffer-name (agentd--conversation-root conversation)
                                       "")))))
    (with-current-buffer buffer
      (agentd-transcript-mode)
      (setq agentd--buffer-conversation conversation
            default-directory (agentd--conversation-root conversation)))
    buffer))

(defun agentd--make-conversation-buffers (conversation)
  "Create CONVERSATION's transcript and queue buffers and return it."
  (setf (agentd--conversation-buffer conversation)
        (agentd--make-transcript-buffer conversation)
        (agentd--conversation-queue-buffer conversation)
        (agentd--make-queue-buffer conversation))
  (agentd--queue-refresh conversation)
  conversation)

(defun agentd--ensure-transcript-buffer (conversation)
  "Return CONVERSATION's live transcript buffer, creating it if needed."
  (unless (buffer-live-p (agentd--conversation-buffer conversation))
    (setf (agentd--conversation-buffer conversation)
          (agentd--make-transcript-buffer conversation))
    (agentd--queue-refresh conversation))
  (agentd--conversation-buffer conversation))

(defun agentd--ensure-queue-buffer (conversation)
  "Return CONVERSATION's live queue buffer, creating it if needed."
  (unless (buffer-live-p (agentd--conversation-queue-buffer conversation))
    (setf (agentd--conversation-queue-buffer conversation)
          (agentd--make-queue-buffer conversation)))
  (agentd--conversation-queue-buffer conversation))

(defun agentd--ensure-conversation (root &optional create)
  "Return the conversation rooted at ROOT, creating its buffers when CREATE."
  (let ((root (agentd--canonical root)))
    (or (gethash root agentd--conversations)
        (and create
             (let ((conversation (agentd--make-conversation :root root)))
               (agentd--make-conversation-buffers conversation)
               (agentd--register-conversation conversation root)
               conversation)))))

(defun agentd--conversation-for-command (root)
  "Return the conversation a command for ROOT should use.
Prefer the transcript or queue buffer shown in the current buffer when it
belongs to ROOT, so an opened transcript behaves like the project's own."
  (let ((root (agentd--canonical root)))
    (if (and agentd--buffer-conversation
             (buffer-live-p
              (agentd--conversation-buffer agentd--buffer-conversation))
             (equal (agentd--conversation-root agentd--buffer-conversation)
                    root))
        agentd--buffer-conversation
      (agentd--ensure-conversation root t))))


;;;; Selection and daemons

(defun agentd--agentctl (arguments directory function)
  "Run agentctl with ARGUMENTS in DIRECTORY and call FUNCTION on each record.
ARGUMENTS is a list whose first element is the agentctl subcommand; \"--json\"
is inserted after it.  Signal an error with agentctl's diagnostics when it
exits unsuccessfully."
  (let* ((default-directory (agentd--canonical directory))
         (output (generate-new-buffer " *agentd-agentctl-output*"))
         (errors (make-temp-file "agentd-errors")))
    (unwind-protect
        (let ((status (apply #'process-file
                             agentd-agentctl-program nil (list output errors) nil
                             (append (list (car arguments) "--json")
                                     (cdr arguments)))))
          (unless (and (integerp status) (zerop status))
            (let ((text (string-trim
                         (with-current-buffer output
                           (goto-char (point-min))
                           (insert-file-contents errors)
                           (buffer-string)))))
              (error "agentctl %s (status %s): %s"
                     (string-join arguments " ") status
                     (if (string-empty-p text) "no diagnostics" text))))
          (with-current-buffer output
            (goto-char (point-min))
            (while (progn
                     (skip-chars-forward " \t\r\n")
                     (not (eobp)))
              (funcall function (agentd--read-json)))))
      (when (buffer-live-p output) (kill-buffer output))
      (delete-file errors))))

(defun agentd--providers (root)
  "Return the ids of available, non-internal providers at ROOT."
  (let (providers)
    (agentd--agentctl '("providers") root
      (lambda (record)
        (let ((id (alist-get 'id record)))
          (when (and id
                     (alist-get 'available record)
                     (not (alist-get 'internal record)))
            (push id providers)))))
    (nreverse providers)))

(defun agentd--choose-provider (conversation &optional providers)
  "Choose the provider used for CONVERSATION's next prompt.
PROVIDERS, when given, is the provider id list already fetched from agentctl;
otherwise `agentd--providers' is used.  An empty choice means automatic
selection by agentd from configuration and the resumed session."
  (let* ((providers (or providers
                        (agentd--providers
                         (agentd--conversation-root conversation))))
         (default (or (agentd--conversation-selected-provider conversation)
                      (agentd--conversation-provider conversation)
                      ""))
         (choice (completing-read "Provider (empty for automatic): "
                                  providers nil nil nil nil
                                  default)))
    (setf (agentd--conversation-selected-provider conversation)
          (and (not (string-empty-p choice)) choice)
          (agentd--conversation-selected-model conversation) nil)
    (message "agentd: provider %s; model reset to automatic"
             (if (string-empty-p choice)
                 "automatic (configuration/session default)"
               choice))))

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

(defun agentd--configure-new-conversation (conversation)
  "Offer provider, model, and effort selection for new CONVERSATION.
Prompt for the provider only when more than one is available, then for the
model and reasoning effort.  A failure to list models is reported but does
not prevent the conversation from opening."
  (let ((providers (agentd--providers
                    (agentd--conversation-root conversation))))
    (if (null providers)
        (message "agentd: no provider available; set credentials and retry")
      (when (> (length providers) 1)
        (agentd--choose-provider conversation providers))
      (condition-case err
          (progn
            (agentd--choose-model conversation)
            (agentd--choose-effort conversation))
        (error (message "agentd: %s" (error-message-string err)))))))

(defun agentd--daemons (&optional directory)
  "Return the running daemons reported by `agentctl list' as alists."
  (let (daemons)
    (agentd--agentctl '("list") (or directory (agentd--default-root))
      (lambda (record) (push record daemons)))
    (nreverse daemons)))

(defun agentd--daemon-owning (daemons directory)
  "Return the daemon in DAEMONS that owns DIRECTORY, or nil.
Ownership follows agentctl: the longest root that contains DIRECTORY."
  (let ((path (file-name-as-directory (expand-file-name directory)))
        best best-length)
    (dolist (daemon daemons best)
      (let* ((root (alist-get 'root daemon))
             (prefix (and root
                          (file-name-as-directory (expand-file-name root)))))
        (when (and prefix (string-prefix-p prefix path)
                   (or (null best) (> (length prefix) best-length)))
          (setq best daemon
                best-length (length prefix)))))))

(defun agentd--read-daemon (&optional directory)
  "Prompt for a running agentd daemon and return its root directory.
DIRECTORY defaults to the current project's root; the daemon owning it,
if any, is the default choice, otherwise the first running daemon is."
  (let* ((root (agentd--canonical (or directory (agentd--default-root))))
         (daemons (agentd--daemons root))
         (roots (mapcar (lambda (record) (alist-get 'root record)) daemons)))
    (unless roots
      (user-error "No agentd daemon is running"))
    (let ((owner (agentd--daemon-owning daemons root)))
      (completing-read "Stop agentd daemon for: " roots nil nil nil nil
                       (or (and owner (alist-get 'root owner))
                           (car roots))))))

(defun agentd--new-conversation (root)
  "Create, configure, and register a new conversation for ROOT."
  (let ((conversation
         (agentd--make-conversation :root (agentd--canonical root))))
    (agentd--configure-new-conversation conversation)
    (agentd--make-conversation-buffers conversation)
    (agentd--register-conversation conversation
                                   (agentd--conversation-root conversation))))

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


;;;; Commands

(defun agentd--close-transcripts (root)
  "Return transcripts whose directories are close to ROOT.
That is transcripts for ROOT itself, a directory containing it, or a
directory it contains.  Preserve the newest-first order of
`agentd--transcripts'."
  (let ((root (agentd--canonical root)))
    (cl-remove-if-not
     (lambda (conversation)
       (let ((other (agentd--conversation-root conversation)))
         (and other
              (or (string-prefix-p other root)
                  (string-prefix-p root other)))))
     agentd--transcripts)))

(defun agentd--transcript-label (conversation)
  "Return a completion label for CONVERSATION."
  (let ((buffer (agentd--conversation-buffer conversation)))
    (if (buffer-live-p buffer)
        (buffer-name buffer)
      (concat (agentd--buffer-name
               (agentd--conversation-root conversation) "")
              " (closed)"))))

(defun agentd--open-transcript-choice (root)
  "Read and return the transcript choice for ROOT.
The choices are a new transcript or a close-by transcript buffer.
Return a list (KIND DATA)."
  (let* ((root (agentd--canonical root))
         (transcripts
          (cl-remove-if-not
           (lambda (conversation)
             (buffer-live-p (agentd--conversation-buffer conversation)))
           (agentd--close-transcripts root)))
         (entries
          (cons
           (list "new transcript" 'new root)
           (mapcar (lambda (conversation)
                     (list (agentd--transcript-label conversation)
                           'conversation conversation))
                   transcripts)))
         (entries (let ((seen (make-hash-table :test #'equal)))
                    (mapcar
                     (lambda (entry)
                       (let ((label (car entry))
                             (count (gethash (car entry) seen 0)))
                         (puthash label (1+ count) seen)
                         (if (> count 0)
                             (cons (format "%s <%d>" label (1+ count))
                                   (cdr entry))
                           entry)))
                     entries)))
         (default
          (or (cl-find-if
               (lambda (entry)
                 (and (eq (nth 1 entry) 'conversation)
                      (equal (agentd--conversation-root (nth 2 entry)) root)))
               entries)
              (car entries))))
    (if (= (length entries) 1)
        (cdr (car entries))
      (let* ((label (completing-read
                     "Open transcript (new or close by): "
                     (mapcar #'car entries) nil t nil nil
                     (and default (car default))))
             (entry (cl-find label entries :key #'car :test #'equal)))
        (if entry
            (cdr entry)
          (list 'new root))))))

;;;###autoload
(defun agentd-transcript (&optional directory)
  "Open a transcript buffer for DIRECTORY as a new or close-by one.
Close-by transcripts are the transcripts of the project's directories.
Interactively, use the current project's root, else `default-directory';
with a prefix argument, prompt for a project."
  (interactive
   (list (agentd--default-root nil current-prefix-arg)))
  (let* ((root (agentd--canonical (or directory (agentd--default-root))))
         (choice (agentd--open-transcript-choice root)))
    (pcase-let ((`(,kind ,data) choice))
      (pcase kind
        ('new
         (let ((conversation (agentd--new-conversation root)))
           (display-buffer
            (agentd--conversation-buffer conversation))
           conversation))
        ('conversation
         (display-buffer (agentd--ensure-transcript-buffer data))
         data)
        (_ (user-error "Unknown transcript choice"))))))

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
(defun agentd-do (prompt &optional directory context after)
  "Submit PROMPT to the agentd daemon for DIRECTORY, or queue it when busy.
When CONTEXT is non-nil, pass it to the model alongside the prompt.
AFTER optionally names queue entries that PROMPT waits for, as a queue id
or a list of queue ids.
Interactively, read PROMPT from the minibuffer and, when the region is
active, send the region as context naming its file or buffer, line range,
major mode, and whether it has unsaved changes.  Without a prefix argument
use the current project's root, else `default-directory'.  With a prefix
argument, prompt for a project."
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
    (agentd--submit-or-edit conversation prompt context after)
    (display-buffer (agentd--ensure-transcript-buffer conversation))))

;;;###autoload
(defun agentd-queue (&optional directory)
  "Edit the pending prompt queue for DIRECTORY.
Interactively, use the current project's root, else `default-directory'.
With a prefix argument, prompt for a project."
  (interactive (list (agentd--default-root nil current-prefix-arg)))
  (let* ((root (agentd--canonical (or directory (agentd--default-root))))
         (conversation (agentd--conversation-for-command root)))
    (agentd--ensure-queue-buffer conversation)
    (agentd--queue-refresh conversation)
    (display-buffer (agentd--conversation-queue-buffer conversation))
    conversation))

(defun agentd-interrupt ()
  "Interrupt the running agentd prompt in this conversation."
  (declare (modes agentd-transcript-mode agentd-queue-mode))
  (interactive)
  (let ((process (agentd--conversation-process
                  (agentd--current-conversation))))
    (unless (process-live-p process)
      (user-error "No agentd prompt is running"))
    (interrupt-process process)
    (message "agentd: interruption requested")))

(defun agentd--shutdown-conversation (conversation)
  "Release locks and interrupt CONVERSATION's process."
  (agentd--release-file-locks conversation)
  (let ((process (agentd--conversation-process conversation)))
    (when (process-live-p process)
      (interrupt-process process))))

(defun agentd-cleanup ()
  "Interrupt client processes and restore all file buffers locked by agentd."
  (interactive)
  (dolist (conversation agentd--transcripts)
    (agentd--shutdown-conversation conversation)))

(defun agentd-stop (&optional directory)
  "Stop the agentd daemon owning DIRECTORY and its sub-daemons.
The daemon is asked to stop gracefully, so in-flight runs finish first.
Interactively, prompt for a running daemon, defaulting to the one owning
the current project's root.  With a prefix argument, prompt for a project."
  (interactive
   (list (agentd--read-daemon (agentd--default-root nil current-prefix-arg))))
  (let ((root (agentd--canonical (or directory (agentd--default-root))))
        (stopped nil))
    (agentd--agentctl (list "stop" root) root
      (lambda (record)
        (let ((record-root (alist-get 'root record)))
          (when record-root (push record-root stopped)))))
    (message "agentd: stopped %s"
             (mapconcat (lambda (record-root)
                          (concat "daemon in " record-root))
                        (or (nreverse stopped) (list (directory-file-name root)))
                        ", "))))

(provide 'agentd)
;;; agentd.el ends here
