;;; packages.el --- my-gcal layer packages file for Spacemacs.  -*- lexical-binding: t -*-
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
