;;; agentd.el --- drive agentd from Emacs -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; A thin Emacs front end for agentd, built on `agentctl do --sexp'.  It does
;; not talk to the daemon itself: each prompt is one `agentctl' process whose
;; s-expression records are rendered into an `*agentd: DIR*' buffer.
;;
;; Put this file on `load-path', then
;;
;;   (require 'agentd)
;;   (agentd-mode 1)
;;
;; turns on `agentd-mode', a global minor mode whose mode-line lighter shows
;; "agentd" in buffers whose directory an agent owns.  From such a buffer,
;; `M-x agentd-prompt' sends a prompt and shows the exchange in a conversation
;; buffer.  When the agent writes or edits a file that is open in Emacs, the
;; visiting buffer is made read-only while the run lasts, and is reloaded from
;; disk with its original read-only state when the run finishes.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'seq)
(require 'subr-x)

(defgroup agentd nil
  "Front end for the agentd coding assistant."
  :group 'tools)

(defcustom agentd-program "agentctl"
  "The agentctl executable."
  :type 'file)

(defcustom agentd-status-refresh 5
  "Seconds between checks for a daemon owning a directory."
  :type 'number)

(defcustom agentd-result-lines 10
  "Maximum lines of a tool result to show in a conversation buffer."
  :type 'integer)

;; ---- the daemon of a directory ----

(defvar agentd-mode)

(defvar agentd--owners (make-hash-table :test 'equal)
  "Map from directory to (OWNED . TIME) for the mode line lighter.")

(defun agentd--owned-p (directory)
  "Non-nil when an agentd daemon owns DIRECTORY.
`agentctl status' answers without starting a daemon; the answer is cached for
`agentd-status-refresh' seconds because the mode line asks on every redisplay."
  (let ((cached (gethash directory agentd--owners)))
    (if (and cached (< (- (float-time) (cdr cached)) agentd-status-refresh))
        (car cached)
      (let ((owned (and (ignore-errors
                          (zerop (call-process agentd-program nil nil nil "status" directory)))
                        t)))
        (puthash directory (cons owned (float-time)) agentd--owners)
        owned))))

(defun agentd--lighter ()
  "Mode-line lighter: \" agentd\" when the buffer's directory has a daemon."
  (and agentd-mode (agentd--owned-p default-directory) " agentd"))

(defun agentd--refresh ()
  (clrhash agentd--owners)
  (force-mode-line-update t))

(defvar agentd--timer nil)

;;;###autoload
(define-minor-mode agentd-mode
  "Global minor mode showing when the current directory has an agentd daemon.

With no argument, toggle the mode.  The mode line lighter reads \" agentd\"
in buffers whose directory is owned by a running daemon."
  :global t
  :lighter (:eval (agentd--lighter))
  (if agentd-mode
      (setq agentd--timer (run-with-timer 0 agentd-status-refresh #'agentd--refresh))
    (when agentd--timer
      (cancel-timer agentd--timer)
      (setq agentd--timer nil))
    (clrhash agentd--owners))
  (force-mode-line-update t))

;; ---- rendering records ----

(defvar-local agentd--session nil
  "Session id of the conversation in this buffer, once a run has reported one.")

(defun agentd--json (string)
  "Parse JSON STRING into a plist, or nil."
  (and (stringp string)
       (condition-case nil
           (if (fboundp 'json-parse-string)
               (json-parse-string string :object-type 'plist)
             (let ((json-object-type 'plist)) (json-read-from-string string)))
         (error nil))))

(defun agentd--indent (text)
  (mapconcat (lambda (line) (concat "  " line)) (split-string text "\n") "\n"))

(defun agentd--summary (record)
  "The one-line annotation for a tool call RECORD."
  (let* ((name (or (plist-get record :tool_name) "tool"))
         (args (agentd--json (plist-get record :arguments)))
         (detail (or (and (equal name "bash") (plist-get args :command))
                     (and (member name '("read" "write" "edit")) (plist-get args :path))
                     (plist-get record :arguments)
                     "")))
    (format "[%s] %s" name (car (split-string detail "\n")))))

(defun agentd--tool-output (record)
  "The output of a tool result RECORD, shortened to `agentd-result-lines'."
  (let* ((output (or (plist-get record :output) ""))
         (lines (split-string output "\n")))
    (if (<= (length lines) agentd-result-lines)
        output
      (concat
       (mapconcat #'identity (seq-take lines agentd-result-lines) "\n")
       (format "\n… %d more lines" (- (length lines) agentd-result-lines))))))

(defun agentd--protect (proc record)
  "Make the buffer visiting the file RECORD edits read-only until PROC ends."
  (let* ((name (plist-get record :tool_name))
         (path (and (member name '("write" "edit"))
                    (plist-get (agentd--json (plist-get record :arguments)) :path)))
         (buffer (and path
                      (get-file-buffer
                       (expand-file-name path (process-get proc 'agentd-directory))))))
    (when (and buffer (not (assq buffer (process-get proc 'agentd-protected))))
      (with-current-buffer buffer
        (process-put proc 'agentd-protected
                     (cons (cons buffer buffer-read-only) (process-get proc 'agentd-protected)))
        (setq buffer-read-only t)
        (message "agentd: %s is read-only while the agent works on it"
                 (buffer-name buffer))))))

(defun agentd--render (proc record)
  "Render one RECORD from the stream of PROC in its conversation buffer."
  (let ((buffer (process-get proc 'agentd-buffer)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (goto-char (point-max))
        (pcase (plist-get record :type)
          ("session"
           (setq agentd--session (plist-get record :id))
           (insert (propertize (format "agentctl: %s | %s\n"
                                       (plist-get record :provider)
                                       (plist-get record :model))
                               'face 'shadow)))
          ("text" (insert (or (plist-get record :text) "")))
          ("retry"
           (insert (propertize (format "retrying: %s\n" (plist-get record :message))
                               'face 'warning)))
          ("queued"
           (insert (propertize (format "queued (%s ahead)\n" (plist-get record :ahead))
                               'face 'shadow)))
          ("result"
           (unless (member (plist-get record :outcome) '("complete" "running"))
             (unless (bolp) (insert "\n"))
             (insert (propertize
                      (format "[%s] %s\n" (plist-get record :outcome)
                              (or (plist-get record :error) ""))
                      'face 'error)))
           (unless (bolp) (insert "\n")))
          ("item"
           (pcase (plist-get record :kind)
             ("tool_call"
              (unless (bolp) (insert "\n"))
              (agentd--protect proc record)
              (insert (propertize (agentd--summary record) 'face 'shadow) "\n"))
             ("tool_result"
              (let ((output (agentd--tool-output record)))
                (unless (string-blank-p output)
                  (insert (agentd--indent output) "\n"))))
             ;; Assistant text already arrived as streamed text records.
             ("assistant" nil)
             (_ nil))))))))

(defun agentd--filter (proc chunk)
  (let* ((partial (concat (or (process-get proc 'agentd-partial) "") chunk))
         (lines (split-string partial "\n")))
    (process-put proc 'agentd-partial (car (last lines)))
    (dolist (line (butlast lines))
      (unless (string-blank-p line)
        (let ((record (condition-case nil (car (read-from-string line)) (error nil))))
          (if (and (consp record) (ignore-errors (stringp (plist-get record :type))))
              (agentd--render proc record)
            ;; Not a record this client knows: keep the line so nothing is lost.
            (let ((buffer (process-get proc 'agentd-buffer)))
              (when (buffer-live-p buffer)
                (with-current-buffer buffer
                  (goto-char (point-max))
                  (insert line "\n"))))))))))

(defun agentd--sentinel (proc _event)
  (when (memq (process-status proc) '(exit signal))
    (dolist (entry (process-get proc 'agentd-protected))
      (when (buffer-live-p (car entry))
        (with-current-buffer (car entry)
          (unwind-protect
              (when (and buffer-read-only (not (buffer-modified-p)))
                (revert-buffer t t t))
            (setq buffer-read-only (cdr entry))))))))

;; ---- prompting ----

(defun agentd--conversation-buffer (directory)
  (let ((name (format "*agentd: %s*" (abbreviate-file-name directory))))
    (or (get-buffer name)
        (with-current-buffer (get-buffer-create name)
          (setq default-directory directory)
          (current-buffer)))))

;;;###autoload
(defun agentd-prompt (prompt &optional new-session)
  "Send PROMPT to the agentd daemon owning the current directory.

The exchange is shown in an `*agentd: DIR*' buffer.  The first prompt in a
buffer starts a new session, later ones resume it and so build a conversation;
with a prefix argument or when NEW-SESSION is non-nil, the prompt starts a new
session instead."
  (interactive "sPrompt: \nP")
  (let* ((directory (expand-file-name default-directory))
         (buffer (agentd--conversation-buffer directory))
         (session (and (not new-session)
                       (buffer-local-value 'agentd--session buffer)))
         (stderr (make-pipe-process
                  :name "agentd-stderr"
                  :noquery t
                  :filter (lambda (_ chunk)
                            (with-current-buffer buffer
                              (goto-char (point-max))
                              (insert (propertize chunk 'face 'error))))))
         (proc (make-process
                :name "agentd"
                :buffer nil
                :noquery t
                :connection-type 'pipe
                :stderr stderr
                :filter #'agentd--filter
                :sentinel #'agentd--sentinel
                :command (append (list agentd-program "do" "--sexp")
                                 (and session (list "--resume" session))
                                 (list "--" prompt)))))
    (process-send-eof proc)
    (process-put proc 'agentd-buffer buffer)
    (process-put proc 'agentd-directory directory)
    (process-put proc 'agentd-protected nil)
    (with-current-buffer buffer
      (goto-char (point-max))
      (unless (bolp) (insert "\n"))
      (insert (propertize (concat "> " prompt "\n") 'face 'bold)))
    (display-buffer buffer)
    proc))

(provide 'agentd)
;;; agentd.el ends here
