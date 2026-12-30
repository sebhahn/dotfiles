;;; funcs.el --- my-television layer functions file for Spacemacs.  -*- lexical-binding: t -*-

(defun my-television-toggle-preview ()
  "Toggle the tv preview panel on/off."
  (interactive)
  (setq my-television-preview (not my-television-preview))
  (message "television preview: %s" (if my-television-preview "on" "off")))

(defun my-television--preview-flags ()
  (if my-television-preview
      "--preview-command 'bat --color=always --style=numbers {}'"
    "--no-preview"))

(defun my-television--run (channel dir action)
  "Open tv for CHANNEL in DIR in a wezterm window. Call ACTION with the selected entry."
  (let* ((dir (expand-file-name dir))
         (result-file (make-temp-file "tv-result"))
         (shell-cmd (format "cd %s && %s %s %s > %s"
                            (shell-quote-argument dir)
                            my-television-binary
                            channel
                            (my-television--preview-flags)
                            (shell-quote-argument result-file)))
         (proc (start-process "television" nil
                              "wezterm" "start" "--" "/bin/sh" "-c" shell-cmd)))
    (set-process-sentinel
     proc
     (lambda (_proc event)
       (when (string-prefix-p "finished" event)
         (let ((result (with-temp-buffer
                         (insert-file-contents result-file)
                         (string-trim (buffer-string)))))
           (delete-file result-file)
           (unless (string-empty-p result)
             (run-with-timer 0 nil action (expand-file-name result dir)))))))))

(defun my-television-find-file ()
  "Pick a file with tv and open it."
  (interactive)
  (my-television--run "files" default-directory #'find-file))

(defun my-television-git-log ()
  "Browse git log with tv."
  (interactive)
  (my-television--run "git-log" default-directory
                      (lambda (entry)
                        (magit-show-commit (car (split-string entry))))))

(defun my-television-git-branch ()
  "Switch git branch with tv."
  (interactive)
  (my-television--run "git-branch" default-directory
                      (lambda (branch)
                        (magit-branch-checkout (string-trim branch)))))
