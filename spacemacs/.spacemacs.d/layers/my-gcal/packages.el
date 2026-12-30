;;; packages.el --- my-gcal layer packages file for Spacemacs.  -*- lexical-binding: t -*-

;;; Commentary:

;; Shows Google Calendar appointments in the org agenda (read-only).
;; scripts/gcal2org.py turns the secret iCal addresses in `my/gcal-url-file'
;; (one "name: url" per line) into `my/gcal-org-file', which lies in the agenda directory.

;;; Code:

(defconst my-gcal-packages
  '((org :location built-in)))

(defun my-gcal/post-init-org ()
  ;; Runs after the org config of my-org: keep the generated file out of the
  ;; refile targets, since the next sync would drop anything refiled there.
  (with-eval-after-load 'org
    (setq org-refile-targets
          (mapcar (lambda (target)
                    (if (eq (car target) 'org-agenda-files)
                        (cons 'my/gcal-refile-files (cdr target))
                      target))
                  org-refile-targets)))
  ;; SPC f e R runs this again
  (cancel-function-timers #'my/gcal-sync)
  (run-with-timer 10 my/gcal-sync-interval #'my/gcal-sync 'auto))
