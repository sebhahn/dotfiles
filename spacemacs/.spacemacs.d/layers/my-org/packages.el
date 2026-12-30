;;; packages.el --- my-org layer packages file for Spacemacs.  -*- lexical-binding: t -*-
;;
;; Copyright (c) 2012-2021 Sylvain Benner & Contributors
;;
;; Author: Sebastian Hahn <sebastian.hahn@gmail.com>
;; URL: https://github.com/syl20bnr/spacemacs
;;
;; This file is not part of GNU Emacs.
;;
;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Code:

(defconst my-org-packages
  '((org :location built-in)
    (org-agenda :location built-in)
    persp-mode
    cdlatex
    org-noter
    ox-typst))

(defun my-org/post-init-cdlatex ()
  (add-hook 'org-mode-hook 'turn-on-org-cdlatex))

(defun my-org/post-init-org-agenda ()
  ;; org-agenda-kill can't be auto-evilified from C-k (conflicts with evil)
  (with-eval-after-load 'org-agenda
    (evil-define-key 'evilified org-agenda-mode-map
      (kbd "K") 'org-agenda-kill)))

(defun my-org/post-init-persp-mode ()
  (spacemacs|define-custom-layout "@agenda"
    :binding "s"
    :body
    (progn
      (org-agenda nil "k")
      (delete-other-windows)
      (split-window-right)
      (find-file (my-org//journal-file))
      (ace-swap-window)))

  (spacemacs|define-custom-layout "@org-roam"
    :binding "r"
    :body
    (progn
      (find-file (my-org//agenda-file "refile.org"))
      (split-window-right)
      (find-file (my-org//journal-file)))))

(defun my-org/init-ox-typst ()
  (use-package ox-typst
    :defer t))

(defun my-org/init-org-noter ()
  (use-package org-noter
    :defer t))

(defun my-org/pre-init-org ()
  (use-package org
    :defer t
    :commands (org-mode
               org-edit-src-exit
               org-agenda
               org-capture
               org-toggle-latex-fragment
               org-store-link
               org-clock-goto
               org-clock-in))

  (spacemacs|use-package-add-hook org
    :post-config
    (progn
      (setq org-tag-alist
            '(("PRJ" . ?p)
              ("NOTE" . ?n)
              ("MEMO" . ?r)
              ("REFILE" . ?f)
              ("MEETING" . ?m)
              ("PHONE" . ?P)
              ("MAYBE" . ?M)
              ("IDEA" . ?i)))

      (setq org-src-fontify-natively t)
      (setq org-return-follows-link t)
      (setq org-startup-folded t)
      (setq org-hide-leading-stars t)

      (setq org-ditaa-jar-path (expand-file-name "~/bin/ditaa.jar"))
      (setq org-plantuml-jar-path (expand-file-name "~/bin/plantuml.jar"))
      (setq org-contacts-files (list (my-org//agenda-file "contacts.org")))

      (setq org-default-notes-file (my-org//agenda-file "refile.org"))
      (setq org-directory (directory-file-name my-org-directory))

      ;; journal
      (setq org-journal-dir (my-org//agenda-file "journal"))
      (setq org-journal-file-type 'weekly)
      (setq org-journal-file-format "%G-W%V.org")
      (setq org-journal-date-prefix "* ")
      (setq org-journal-date-format "%A, %d %B %Y")
      (setq org-journal-time-prefix "")
      (setq org-journal-time-format "")
      (setq org-journal-file-header #'my-org/journal-weekly-header)
      (advice-add 'org-journal-new-entry :after #'my-org/journal-ensure-title)

      ;; refile and archive
      (setq org-refile-targets '((nil :maxlevel . 5)
                                 (org-agenda-files :maxlevel . 5)))
      (setq org-refile-use-outline-path 'file)
      (setq org-refile-allow-creating-parent-nodes 'confirm)
      (setq org-outline-path-complete-in-steps nil)
      (setq org-archive-mark-done nil)
      (setq org-archive-location (my-org//agenda-file "archive/%s_archive::* Archived Tasks"))

      ;; todo keywords and priorities
      (setq org-todo-keywords
            '((sequence "TODO(t)" "INPR(i)" "|" "DONE(d)")
              (sequence "WAIT(w@/!)" "HOLD(h@/!)" "|" "CNCL(c@/!)")))

      (setq org-todo-keyword-faces
            '(("TODO" :foreground "#f36c60" :weight bold)
              ("DONE" :foreground "#8fb573" :weight bold)
              ("INPR" :foreground "#aaaaff" :weight bold)
              ("WAIT" :foreground "#dbb671" :weight bold)
              ("HOLD" :foreground "#70c2be" :weight bold)
              ("CNCL" :foreground "#8fb573" :weight bold)))

      (setq org-use-fast-todo-selection t)
      (setq org-treat-S-cursor-todo-selection-as-state-change nil)
      (setq org-tags-exclude-from-inheritance '("PRJ"))
      (setq org-highest-priority ?A)
      (setq org-lowest-priority ?D)
      (setq org-default-priority ?D)

      ;; clock
      (setq org-clock-idle-time 90)
      (setq org-log-into-drawer t)
      (org-clock-persistence-insinuate)
      (setq org-clock-history-length 23)
      (setq org-clock-in-resume t)
      (setq org-clock-into-drawer t)
      (setq org-clock-out-remove-zero-time-clocks t)
      (setq org-clock-out-when-done t)
      (setq org-clock-in-switch-to-state #'my-org/clock-in-switch-to-inpr)
      (setq org-clock-persist t)
      (setq org-clock-persist-query-resume nil)
      (setq org-clock-auto-clock-resolution 'when-no-clock-is-running)
      (setq org-clock-report-include-clocking-task t)
      (setq org-time-stamp-rounding-minutes '(1 1))

      ;; appearance
      (setq org-superstar-headline-bullets-list '(?● ?◉ ?○ ?◌))
      (setq org-superstar-cycle-headline-bullets nil)
      (add-hook 'org-mode-hook 'org-indent-mode)
      (add-hook 'org-mode-hook 'auto-fill-mode)

      ;; babel
      (org-babel-do-load-languages
       'org-babel-load-languages
       '((python . t)
         (ditaa . t)
         (plantuml . t)
         (mermaid . t)
         (dot . t)
         (ruby . t)
         (R . t)
         (gnuplot . t)
         (latex . t)))
      (setq org-confirm-babel-evaluate nil)

      (setq org-modules '(ol-bibtex
                          org-crypt
                          ol-gnus
                          org-id
                          ol-info
                          org-habit
                          org-protocol))

      (require 'org-habit)

      (my-org//setup-agenda)
      (my-org//setup-capture)
      (my-org//setup-export))))
