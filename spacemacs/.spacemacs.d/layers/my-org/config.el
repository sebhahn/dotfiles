;;; config.el --- my-org layer configuration file for Spacemacs.  -*- lexical-binding: t -*-

(defvar my-org-directory "~/ownCloud/org/roam/"
  "Directory of all org files, with a trailing slash.")

(defvar my-org-agenda-directory (concat my-org-directory "areas/agenda/")
  "Directory of the agenda files, with a trailing slash.")

(add-hook 'org-clock-in-hook #'my-org/clock-in-switch-project-to-inpr)
(add-hook 'org-after-todo-state-change-hook #'my-org/park-blocked-projects)
(add-hook 'org-after-todo-state-change-hook #'my-org/unpark-revived-projects)
