;;; funcs.el --- my-gcal layer functions file for Spacemacs.  -*- lexical-binding: t -*-

(defconst my/gcal--script
  (expand-file-name "scripts/gcal2org.py"
                    (file-name-directory (or load-file-name buffer-file-name)))
  "Script that converts the iCal addresses to an org file.")

(defvar my/gcal--process nil
  "The running sync process, if any.")

(defun my/gcal-refile-files ()
  "Return the agenda files without the generated `my/gcal-org-file'."
  (let ((gcal (file-truename my/gcal-org-file)))
    (seq-remove (lambda (file) (string= (file-truename file) gcal))
                (org-agenda-files 'unrestricted))))

(defun my/gcal--revert ()
  "Reload the buffer of `my/gcal-org-file' if the file has changed."
  (when-let* ((buffer (find-buffer-visiting my/gcal-org-file)))
    (with-current-buffer buffer
      (unless (or (buffer-modified-p) (verify-visited-file-modtime buffer))
        (revert-buffer t t t)))))

(defun my/gcal--url-p ()
  "Return non-nil if `my/gcal-url-file' holds a link."
  (and (file-readable-p my/gcal-url-file)
       (with-temp-buffer
         (insert-file-contents my/gcal-url-file)
         (re-search-forward "^[ \t]*[^# \t\n]" nil t))))

(defun my/gcal-sync (&optional auto)
  "Update `my/gcal-org-file' from Google Calendar in the background.
Do nothing on machines without a link in `my/gcal-url-file'.
AUTO is non-nil when called from the timer: then only report failures.
When called from an agenda, refresh that agenda afterwards."
  (interactive)
  (cond
   ((process-live-p my/gcal--process)
    (unless auto (message "gcal: sync is already running")))
   ((not (my/gcal--url-p))
    (unless auto (message "gcal: no link in %s, not syncing" my/gcal-url-file)))
   ((not (executable-find "uv"))
    (message "gcal: uv not found"))
   (t
    (let ((default-directory (expand-file-name "~/"))
          (buffer (generate-new-buffer " *gcal-sync*"))
          (agenda (and (not auto) (derived-mode-p 'org-agenda-mode)
                       (current-buffer))))
      (setq my/gcal--process
            (make-process
             :name "gcal-sync"
             :buffer buffer
             :noquery t
             :connection-type 'pipe
             :command (list "uv" "run" "--quiet" "--script" my/gcal--script
                            (expand-file-name my/gcal-url-file)
                            (expand-file-name my/gcal-org-file))
             :sentinel
             (lambda (process _event)
               (unless (process-live-p process)
                 (if (zerop (process-exit-status process))
                     (progn (my/gcal--revert)
                            (when-let* ((window (and agenda (get-buffer-window agenda t))))
                              (with-selected-window window (org-agenda-redo)))
                            (unless auto (message "gcal: synced")))
                   (message "gcal: sync failed: %s"
                            (with-current-buffer (process-buffer process)
                              (string-trim (buffer-string)))))
                 (kill-buffer (process-buffer process))))))))))
