;;; task-spooler.el --- Manage Task Spooler queue from Emacs -*- lexical-binding: t; -*-


;; Author: NapoleonWils0n
;; Version: 0.1.0
;; Package-Requires: ((emacs "27.1"))
;; Keywords: processes, tools
;; task-spooler
;; https://github.com/NapoleonWils0n/task-spooler

;; task-spooler
;; URL: https://github.com/justanhduc/task-spooler

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.


;;; Commentary:
;; Provides a queue view (`M-x task-spooler`) and interactive commands for
;; managing Task Spooler (`tsp` or `ts`) jobs, with reliable queue polling
;; when `*task-spooler*' is open.

;;; Code:

;; Load Common Lisp helpers (`cl-some`), string/list utilities, and table UI.
(require 'cl-lib)
(require 'subr-x)
(require 'tabulated-list)
(declare-function evil-set-initial-state "evil-core" (mode state))
(declare-function evil-local-set-key "evil-core" (state key def))

;; Top-level customization group for the package.
(defgroup task-spooler nil
  "Customization group for Task Spooler."
  :prefix "task-spooler-"
  :group 'external)

;; Control whether opening the queue buffer takes over the entire frame.
(defcustom task-spooler-full-frame nil
  "When non-nil, `task-spooler' also closes other windows in the frame."
  :type 'boolean
  :group 'task-spooler)

;; Control background polling while `*task-spooler*' is visible.
(defcustom task-spooler-auto-refresh t
  "When non-nil, automatically poll Task Spooler while `*task-spooler*' is open."
  :type 'boolean
  :group 'task-spooler)

;; How often (in seconds) the timer checks for queue or socket changes.
(defcustom task-spooler-poll-interval 0.75
  "Polling interval in seconds for refreshing `*task-spooler*'."
  :type 'number
  :group 'task-spooler)

;;; Executable detection

;; Verify that PATH actually points to Task Spooler (and not another `ts'
;; utility such as `moreutils' `ts') by checking `-V' output.
(defun task-spooler--task-spooler-binary-p (path)
  "Return non-nil if PATH appears to be Task Spooler rather than another `ts'."
  (when (and path (file-executable-p path))
    (with-temp-buffer
      (let ((code (call-process path nil t nil "-V")))
        (and (zerop code)
             (string-match-p "Task Spooler" (buffer-string)))))))

;; Prefer `ts' on BSDs and `tsp' on Linux, falling back to whichever binary
;; exists in PATH.
(defun task-spooler--detect-executable ()
  "Detect the Task Spooler binary (`tsp` or `ts')."
  (let* ((candidates
          (pcase system-type
            ('berkeley-unix '("ts" "tsp"))
            ('darwin '("ts" "tsp"))
            ('gnu/linux '("tsp" "ts"))
            (_ '("tsp" "ts"))))
         (found
          (cl-some (lambda (name)
                     (let ((exe (executable-find name)))
                       (when (task-spooler--task-spooler-binary-p exe)
                         exe)))
                   candidates)))
    (or found
        (executable-find "tsp")
        (executable-find "ts")
        "tsp")))

;; Allow the user to override the auto-detected binary path or name.
(defcustom task-spooler-executable (task-spooler--detect-executable)
  "Name or path to the Task Spooler executable (`tsp` or `ts')."
  :type 'file
  :group 'task-spooler)

;;; Environment variable options

;; Subgroup for environment variables forwarded to Task Spooler invocations.
(defgroup task-spooler-environment nil
  "Environment variables passed to Task Spooler processes."
  :group 'task-spooler)

;; Socket path override (`TS_SOCKET').
(defcustom task-spooler-socket nil
  "Value for `TS_SOCKET' (path to the Unix socket used by Task Spooler)."
  :type '(choice (const :tag "Default" nil) file)
  :group 'task-spooler-environment)

;; Email recipient override (`TS_MAILTO') used with `-m'.
(defcustom task-spooler-mailto nil
  "Value for `TS_MAILTO' (recipient address when using `-m')."
  :type '(choice (const :tag "Default (local user)" nil) string)
  :group 'task-spooler-environment)

;; Cap on finished jobs retained in the queue (`TS_MAXFINISHED').
(defcustom task-spooler-maxfinished nil
  "Value for `TS_MAXFINISHED' (maximum finished jobs kept in the queue)."
  :type '(choice (const :tag "Default" nil) integer)
  :group 'task-spooler-environment)

;; Cap on concurrent client connections (`TS_MAXCONN').
(defcustom task-spooler-maxconn nil
  "Value for `TS_MAXCONN' (maximum simultaneous client connections)."
  :type '(choice (const :tag "Default" nil) integer)
  :group 'task-spooler-environment)

;; Hook binary invoked when a job finishes (`TS_ONFINISH').
(defcustom task-spooler-onfinish nil
  "Value for `TS_ONFINISH' (executable run when a job finishes)."
  :type '(choice (const :tag "None" nil) file)
  :group 'task-spooler-environment)

;; Command run at enqueue time to capture extra job metadata (`TS_ENV').
(defcustom task-spooler-env nil
  "Value for `TS_ENV' (command run on enqueue to determine extra job info)."
  :type '(choice (const :tag "None" nil) string)
  :group 'task-spooler-environment)

;; Backup queue file used if the server dies (`TS_SAVELIST').
(defcustom task-spooler-savelist nil
  "Value for `TS_SAVELIST' (file used to save queue if the server dies)."
  :type '(choice (const :tag "None" nil) file)
  :group 'task-spooler-environment)

;; Initial simultaneous job slots when starting the server (`TS_SLOTS').
(defcustom task-spooler-slots nil
  "Value for `TS_SLOTS' (initial max simultaneous jobs when starting server)."
  :type '(choice (const :tag "Default" nil) integer)
  :group 'task-spooler-environment)

;; Temp directory override (`TMPDIR') for outputs and the default socket.
(defcustom task-spooler-tmpdir nil
  "Value for `TMPDIR' (directory for output files and default socket)."
  :type '(choice (const :tag "Default" nil) directory)
  :group 'task-spooler-environment)

;; Copy `process-environment' and prepend only non-empty configured `TS_*' /
;; `TMPDIR' overrides so global Emacs environment variables stay untouched.
(defun task-spooler--process-environment ()
  "Build `process-environment' with configured Task Spooler variables."
  (let ((env (copy-sequence process-environment))
        (pairs
         `(("TS_SOCKET" . ,task-spooler-socket)
           ("TS_MAILTO" . ,task-spooler-mailto)
           ("TS_MAXFINISHED" . ,(when task-spooler-maxfinished
                                  (number-to-string task-spooler-maxfinished)))
           ("TS_MAXCONN" . ,(when task-spooler-maxconn
                              (number-to-string task-spooler-maxconn)))
           ("TS_ONFINISH" . ,task-spooler-onfinish)
           ("TS_ENV" . ,task-spooler-env)
           ("TS_SAVELIST" . ,task-spooler-savelist)
           ("TS_SLOTS" . ,(when task-spooler-slots
                            (number-to-string task-spooler-slots)))
           ("TMPDIR" . ,task-spooler-tmpdir))))
    (dolist (pair pairs env)
      (when (and (cdr pair) (not (string-empty-p (cdr pair))))
        (push (format "%s=%s" (car pair) (cdr pair)) env)))))

;; Resolve the active Unix socket path in priority order:
;; `task-spooler-socket' -> `TS_SOCKET' -> `<tmpdir>/socket-ts.<uid>'.
(defun task-spooler--resolve-socket-path ()
  "Resolve the Task Spooler Unix socket path.
Checks `task-spooler-socket', `TS_SOCKET', or `<tmpdir>/socket-ts.<uid>'."
  (let* ((env-socket (getenv "TS_SOCKET"))
         (tmpdir (or (and task-spooler-tmpdir
                          (not (string-empty-p task-spooler-tmpdir))
                          task-spooler-tmpdir)
                     (let ((env-tmp (getenv "TMPDIR")))
                       (when (and env-tmp (not (string-empty-p env-tmp)))
                         env-tmp))
                     "/tmp"))
         (uid (user-uid)))
    (expand-file-name
     (or (and task-spooler-socket
              (not (string-empty-p task-spooler-socket))
              task-spooler-socket)
         (and env-socket
              (not (string-empty-p env-socket))
              env-socket)
         (format "socket-ts.%d" uid))
     tmpdir)))

;;; Runner helpers

;; Resolve and validate the Task Spooler binary before running commands.
(defun task-spooler--exe ()
  "Return resolved executable path or signal a helpful error."
  (let ((exe (or (and task-spooler-executable
                      (executable-find task-spooler-executable))
                 task-spooler-executable)))
    (unless (and exe (file-executable-p exe))
      (user-error "Task Spooler executable not found (`%s'). Set `task-spooler-executable'"
                  task-spooler-executable))
    exe))

;; Run Task Spooler synchronously with ARGS, raising a `user-error' if the
;; exit code is non-zero.
(defun task-spooler--call-string (&rest args)
  "Run Task Spooler with ARGS synchronously and return trimmed stdout.
Signals an error on non-zero exit status."
  (let ((exe (task-spooler--exe))
        (process-environment (task-spooler--process-environment)))
    (with-temp-buffer
      (let ((status (apply #'call-process exe nil (list t t) nil args)))
        (unless (zerop status)
          (user-error "Task Spooler failed (%s): %s"
                      status
                      (string-trim (buffer-string))))
        (string-trim (buffer-string))))))

;; Buffer-local process handle for streaming output (`-c' or `-t') asynchronously.
(defvar-local task-spooler--output-process nil
  "Active process streaming output into the current Task Spooler buffer.")

;; Stop any active output-streaming process when the buffer is killed.
(defun task-spooler--stop-output-process ()
  "Stop any running output process in the current buffer."
  (when (process-live-p task-spooler--output-process)
    (delete-process task-spooler--output-process))
  (setq task-spooler--output-process nil))

;; Process filter that inserts output asynchronously at the end of the buffer,
;; normalizes and preserves point/window scroll cleanly.
(defun task-spooler--output-filter (proc chunk)
  "Insert CHUNK from PROC into its buffer."
  (let ((buf (process-buffer proc)))
    (when (buffer-live-p buf)
      (with-current-buffer buf
        (let ((inhibit-read-only t)
              (normalized (replace-regexp-in-string "\r" "\n" chunk))
              (at-end (eobp))
              (win (get-buffer-window buf t)))
          (save-excursion
            (goto-char (point-max))
            (insert normalized))
          (when at-end
            (goto-char (point-max))
            (when win
              (set-window-point win (point-max)))))))))

;; Sentinel called when the async output process exits or is terminated.
(defun task-spooler--output-sentinel (proc _event)
  "Clean up when PROC finishes streaming output."
  (let ((buf (process-buffer proc)))
    (when (buffer-live-p buf)
      (with-current-buffer buf
        (when (eq proc task-spooler--output-process)
          (setq task-spooler--output-process nil))))))

;; Populate and open a read-only (`view-mode') buffer containing the output of
;; a Task Spooler command such as `-c', `-t', or `-i'. Streams `-c' and `-t'
;; asynchronously so long-running jobs do not lock up Emacs.
(defun task-spooler--show-output-buffer (buf-name title &rest args)
  "Run Task Spooler with ARGS and display output in BUF-NAME with TITLE."
  (let* ((exe (task-spooler--exe))
         (process-environment (task-spooler--process-environment))
         (buf (get-buffer-create buf-name))
         (stream-p (or (member "-c" args) (member "-t" args))))
    (with-current-buffer buf
      (task-spooler--stop-output-process)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (format "# %s\n\n" title))
        (if stream-p
            (let ((proc (make-process
                         :name "task-spooler-output"
                         :buffer buf
                         :command (cons exe args)
                         :filter #'task-spooler--output-filter
                         :sentinel #'task-spooler--output-sentinel
                         :noquery t)))
              (setq task-spooler--output-process proc)
              (add-hook 'kill-buffer-hook #'task-spooler--stop-output-process nil t))
          (apply #'call-process exe nil t nil args)
          ;; Turn ^M progress updates into readable lines
          (goto-char (point-min))
          (while (search-forward "\r" nil t)
            (replace-match "\n"))))
      (goto-char (point-min))
      (view-mode 1))
    (switch-to-buffer buf)))

;;; Queue parsing & polling watcher

;; Stores the `[run=X/Y]' summary parsed from the `ts -l' header line.
(defvar task-spooler--header-status ""
  "Status summary line (such as `[run=1/2]') from the latest `ts -l' output.")

;; Buffer-local polling timer handle.
(defvar-local task-spooler--poll-timer nil
  "Timer polling Task Spooler for changes in the current buffer.")

;; Buffer-local cache of the last `ts -l' output to skip redundant redraws.
(defvar-local task-spooler--last-raw-queue nil
  "Last raw `ts -l' output rendered in the buffer.")

;; Capture whether the socket file exists along with its mtime and ctime.
(defun task-spooler--socket-state (socket-path)
  "Return a state token for SOCKET-PATH (or `missing' if absent)."
  (if (and socket-path (file-exists-p socket-path))
      (let ((attrs (file-attributes socket-path)))
        (list 'present
              (and attrs (file-attribute-modification-time attrs))
              (and attrs (file-attribute-status-change-time attrs))))
    'missing))

;; Buffer-local record of the previously observed socket state.
(defvar-local task-spooler--last-socket-state 'uninitialized
  "Last observed state of the Task Spooler socket.")

;; Parse `ts -l' header and job rows into `tabulated-list-entries' format.
(defun task-spooler--parse-queue (raw)
  "Parse RAW output from `ts -l' into tabulated-list entries and update header."
  (let* ((lines (split-string raw "\n" t))
         (entries '()))
    (setq task-spooler--header-status "")
    (dolist (line lines)
      (cond
       ;; Header line: ID State Output E-Level Times(r/u/s) Command [run=0/1]
       ((string-match-p "\\`ID[ \t]+State[ \t]+" line)
        (when (string-match "\\(\\[run=[^]]+\\]\\)\\s-*\\'" line)
          (setq task-spooler--header-status (match-string 1 line))))
       ;; Job row: <id> <state> <output> <e-level> <times> <command...>
       ((string-match
         "\\`\\([0-9]+\\)[ \t]+\\([^ \t]+\\)[ \t]+\\([^ \t]+\\)[ \t]+\\([^ \t]+\\)[ \t]+\\([^ \t]+\\)[ \t]+\\(.*\\)\\'"
         line)
        (let ((id (match-string 1 line))
              (state (match-string 2 line))
              (output (match-string 3 line))
              (e-level (match-string 4 line))
              (times (match-string 5 line))
              (cmd (match-string 6 line)))
          (push (list id
                      (vector id state e-level times output cmd))
                entries)))))
    (nreverse entries)))

;; Return the job ID of the row under point when inside the queue list mode.
(defun task-spooler--job-id-at-point ()
  "Return the job ID string at point in the queue buffer, or nil."
  (when (derived-mode-p 'task-spooler-list-mode)
    (tabulated-list-get-id)))

;; Recompute `tabulated-list-entries' and update the mode-line status.
(defun task-spooler--refresh (&optional raw)
  "Refresh entries for `tabulated-list-mode'.
When RAW is provided, use it instead of calling `-l' again."
  (let ((text (or raw (task-spooler--call-string "-l"))))
    (setq task-spooler--last-raw-queue text
          tabulated-list-entries (task-spooler--parse-queue text))
    (setq mode-line-buffer-identification
          (list (format "Task Spooler %s" task-spooler--header-status)))))

;; Timer callback that refreshes BUF only when visible and when socket state
;; or queue output has changed.
(defun task-spooler--poll-tick (buf)
  "Check BUF for queue or socket changes and refresh if anything changed."
  (when (and task-spooler-auto-refresh (buffer-live-p buf))
    (with-current-buffer buf
      ;; Only poll when the buffer is visible in a window to stay lightweight.
      (when (get-buffer-window buf t)
        (let* ((sock-path (task-spooler--resolve-socket-path))
               (sock-state (task-spooler--socket-state sock-path)))
          (condition-case nil
              (let ((raw (task-spooler--call-string "-l")))
                (when (or (not (equal sock-state task-spooler--last-socket-state))
                          (not (equal raw task-spooler--last-raw-queue)))
                  (setq task-spooler--last-socket-state sock-state)
                  (task-spooler--refresh raw)
                  (tabulated-list-print t)))
            (user-error
             (when (not (equal sock-state task-spooler--last-socket-state))
               (setq task-spooler--last-socket-state sock-state
                     task-spooler--last-raw-queue ""
                     tabulated-list-entries nil)
               (tabulated-list-print t)))))))))

;; Cancel and clear the buffer-local polling timer if active.
(defun task-spooler--stop-socket-watch ()
  "Stop the queue polling timer in the current buffer."
  (when (timerp task-spooler--poll-timer)
    (cancel-timer task-spooler--poll-timer)
    (setq task-spooler--poll-timer nil)))

;; Initialize baseline socket state and start repeating polling for the buffer.
(defun task-spooler--start-socket-watch ()
  "Start polling for queue and socket changes in the current buffer."
  (task-spooler--stop-socket-watch)
  (when task-spooler-auto-refresh
    (let ((buf (current-buffer)))
      (setq task-spooler--last-socket-state
            (task-spooler--socket-state (task-spooler--resolve-socket-path)))
      (setq task-spooler--poll-timer
            (run-with-timer
             task-spooler-poll-interval
             task-spooler-poll-interval
             #'task-spooler--poll-tick
             buf)))))

;;; Interactive commands

;; Manually refresh the `*task-spooler*' queue buffer if it exists.
;;;###autoload
(defun task-spooler-refresh ()
  "Refresh the Task Spooler queue buffer."
  (interactive)
  (let ((buf (get-buffer "*task-spooler*")))
    (when (buffer-live-p buf)
      (with-current-buffer buf
        (task-spooler--refresh)
        (tabulated-list-print t)))))

;; Enqueue a shell command via `/bin/sh -c', optionally with `-L' label and
;; `-N' slot count when invoked with a prefix argument.
;;;###autoload
(defun task-spooler-add (command &optional label slots)
  "Enqueue COMMAND into Task Spooler.
With prefix argument or optional LABEL and SLOTS, prompt for them."
  (interactive
   (list (read-shell-command "Task Spooler command: ")
         (when current-prefix-arg
           (read-string "Label (optional): "))
         (when current-prefix-arg
           (read-number "Slots (default 1): " 1))))
  (let ((args '()))
    (when (and label (not (string-empty-p label)))
      (setq args (append args (list "-L" label))))
    (when (and slots (> slots 1))
      (setq args (append args (list "-N" (number-to-string slots)))))
    (setq args (append args (list "/bin/sh" "-c" command)))
    (apply #'task-spooler--call-string args)
    (task-spooler-refresh)
    (message "Enqueued: %s" command)))

;; Remove the job at point (`-r <id>'), or the last added job if none is at point.
;;;###autoload
(defun task-spooler-remove (&optional id)
  "Remove job ID (defaults to job at point, or last added if none)."
  (interactive (list (task-spooler--job-id-at-point)))
  (if id
      (task-spooler--call-string "-r" id)
    (task-spooler--call-string "-r"))
  (task-spooler-refresh)
  (message "Removed job %s" (or id "last added")))

;; Send SIGTERM (`-k') to the job at point or the last running job.
;;;###autoload
(defun task-spooler-kill (&optional id)
  "Send SIGTERM to job ID (defaults to job at point)."
  (interactive (list (task-spooler--job-id-at-point)))
  (if id
      (task-spooler--call-string "-k" id)
    (task-spooler--call-string "-k"))
  (task-spooler-refresh)
  (message "Sent SIGTERM to job %s" (or id "last run")))

;; Promote the job at point (`-u <id>') or last added job to the front of the queue.
;;;###autoload
(defun task-spooler-move-first (&optional id)
  "Move job ID (defaults to job at point) to the front of the queue."
  (interactive (list (task-spooler--job-id-at-point)))
  (if id
      (task-spooler--call-string "-u" id)
    (task-spooler--call-string "-u"))
  (task-spooler-refresh)
  (message "Moved job %s to front" (or id "last added")))

;; Clear all finished jobs from the queue (`-C').
;;;###autoload
(defun task-spooler-clear-finished ()
  "Clear finished jobs from the queue (`-C')."
  (interactive)
  (task-spooler--call-string "-C")
  (task-spooler-refresh)
  (message "Cleared finished jobs"))

;; Set the maximum number of simultaneous running jobs (`-S <slots>').
;;;###autoload
(defun task-spooler-set-slots (slots)
  "Set maximum simultaneous jobs to SLOTS (`-S')."
  (interactive "nMax simultaneous slots: ")
  (task-spooler--call-string "-S" (number-to-string slots))
  (task-spooler-refresh)
  (message "Set max slots to %d" slots))

;; Show full stored output (`-c') for the job at point or last job.
;;;###autoload
(defun task-spooler-view-output (&optional id)
  "Display full output (`-c') for job ID (defaults to job at point)."
  (interactive (list (task-spooler--job-id-at-point)))
  (if id
      (task-spooler--show-output-buffer
       (format "*task-spooler-out-%s*" id)
       (format "Output for job %s (-c)" id)
       "-c" id)
    (task-spooler--show-output-buffer
     "*task-spooler-out-last*"
     "Output for last job (-c)"
     "-c")))

;; Show the last 10 lines (`-t') for the job at point or last job.
;;;###autoload
(defun task-spooler-tail-output (&optional id)
  "Display last 10 lines (`-t') for job ID (defaults to job at point)."
  (interactive (list (task-spooler--job-id-at-point)))
  (if id
      (task-spooler--show-output-buffer
       (format "*task-spooler-tail-%s*" id)
       (format "Tail output for job %s (-t)" id)
       "-t" id)
    (task-spooler--show-output-buffer
     "*task-spooler-tail-last*"
     "Tail output for last job (-t)"
     "-t")))

;; Show detailed metadata (`-i') for the job at point or last job.
;;;###autoload
(defun task-spooler-job-info (&optional id)
  "Display job info (`-i') for job ID (defaults to job at point)."
  (interactive (list (task-spooler--job-id-at-point)))
  (if id
      (task-spooler--show-output-buffer
       (format "*task-spooler-info-%s*" id)
       (format "Info for job %s (-i)" id)
       "-i" id)
    (task-spooler--show-output-buffer
     "*task-spooler-info-last*"
     "Info for last job (-i)"
     "-i")))

;;; Major mode

;; Configure initial Evil state when `evil-mode' is used with `task-spooler-list-mode'.
(defcustom task-spooler-evil-initial-state 'motion
  "Initial Evil state for `task-spooler-list-mode' when `evil' is used."
  :type '(choice (const :tag "Motion state" motion)
                 (const :tag "Emacs state" emacs)
                 (const :tag "Normal state" normal)
                 (const :tag "Do not set" nil))
  :group 'task-spooler)

;; Set initial Evil state and bind Task Spooler keys in `normal', `motion',
;; and `visual' states so Evil state maps do not shadow buffer shortcuts.
(defun task-spooler--setup-evil-keys ()
  "Bind `task-spooler-list-mode' shortcuts in Evil states when available."
  (when (and (featurep 'evil) task-spooler-evil-initial-state)
    (evil-set-initial-state 'task-spooler-list-mode task-spooler-evil-initial-state)
    (dolist (state '(normal motion visual))
      (dolist (binding '(("g" . task-spooler-refresh)
                         ("a" . task-spooler-add)
                         ("r" . task-spooler-remove)
                         ("k" . task-spooler-kill)
                         ("u" . task-spooler-move-first)
                         ("C" . task-spooler-clear-finished)
                         ("S" . task-spooler-set-slots)
                         ("c" . task-spooler-view-output)
                         ("t" . task-spooler-tail-output)
                         ("i" . task-spooler-job-info)))
        (evil-local-set-key state (kbd (car binding)) (cdr binding))))))

;; Register the initial Evil state once `evil' finishes loading.
(with-eval-after-load 'evil
  (evil-set-initial-state 'task-spooler-list-mode task-spooler-evil-initial-state))

;; Major-mode keymap inheriting from `tabulated-list-mode-map'.
(defvar task-spooler-list-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map tabulated-list-mode-map)
    (define-key map "g" #'task-spooler-refresh)
    (define-key map "a" #'task-spooler-add)
    (define-key map "r" #'task-spooler-remove)
    (define-key map "k" #'task-spooler-kill)
    (define-key map "u" #'task-spooler-move-first)
    (define-key map "C" #'task-spooler-clear-finished)
    (define-key map "S" #'task-spooler-set-slots)
    (define-key map "c" #'task-spooler-view-output)
    (define-key map "t" #'task-spooler-tail-output)
    (define-key map "i" #'task-spooler-job-info)
    map)
  "Keymap for `task-spooler-list-mode'.")

;; Define the queue list major mode, columns, hooks, watcher, and Evil keys.
(define-derived-mode task-spooler-list-mode tabulated-list-mode "Task-Spooler"
  "Major mode for viewing and managing the Task Spooler queue."
  (use-local-map task-spooler-list-mode-map)
  (setq tabulated-list-format
        [("ID" 6 t)
         ("State" 10 t)
         ("E-Level" 8 t)
         ("Times" 18 t)
         ("Output" 26 t)
         ("Command" 0 t)])
  (setq tabulated-list-sort-key '("ID" . nil))
  (add-hook 'tabulated-list-revert-hook #'task-spooler--refresh nil t)
  (add-hook 'kill-buffer-hook #'task-spooler--stop-socket-watch nil t)
  (tabulated-list-init-header)
  (task-spooler--start-socket-watch)
  (task-spooler--setup-evil-keys))

;; Entry point: create/switch to `*task-spooler*' in the current window and
;; optionally close other windows in the frame.
;;;###autoload
(defun task-spooler ()
  "Open the Task Spooler queue buffer in the current window."
  (interactive)
  (let ((buf (get-buffer-create "*task-spooler*")))
    (with-current-buffer buf
      (unless (derived-mode-p 'task-spooler-list-mode)
        (task-spooler-list-mode))
      (task-spooler--refresh)
      (tabulated-list-print t))
    (switch-to-buffer buf)
    (when task-spooler-full-frame
      (delete-other-windows))))

;;; Global Bindings

;;;###autoload
(defcustom task-spooler-define-global-key-binding t
  "Whether to add a global key binding for `task-spooler'.

When non-nil, bind `C-c t' to `task-spooler' after `after-init-hook'
runs, unless `C-c t' is already bound or `task-spooler' is already
bound to another key."
  :type 'boolean
  :group 'task-spooler)

;;;###autoload
(progn
  (defun task-spooler-maybe-define-global-key-binding (&optional force)
    "Bind `C-c t' to `task-spooler' when enabled.
With prefix argument FORCE, bind it even if the key or command is
already bound."
    (interactive "P")
    (when task-spooler-define-global-key-binding
      (let ((map (current-global-map))
            (key (kbd "C-c t"))
            (def #'task-spooler))
        (when (or force
                  (not (or (lookup-key map key)
                           (where-is-internal def (make-sparse-keymap) t))))
          (define-key map key def)))))
  (if after-init-time
      (task-spooler-maybe-define-global-key-binding)
    (add-hook 'after-init-hook #'task-spooler-maybe-define-global-key-binding t)))

(provide 'task-spooler)
;;; task-spooler.el ends here
