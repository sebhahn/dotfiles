;;; packages.el --- my-rexel layer packages file for Spacemacs.  -*- lexical-binding: t -*-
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

;; Rexel - a Rex multiplexer client for Emacs, built on Ghostel.
;; https://github.com/dakra/rexel
;;
;; Not on MELPA yet, so rexel and consult-rexel are installed from their git
;; repo.  ghostel and websocket come from MELPA.  ghostel builds a native
;; module with zig (see ghostel's build.zig); it must be installed for rexel
;; to run.

;;; Code:

(defconst my-rexel-packages
  ;; ghostel and websocket are not listed here: they are dependencies of
  ;; rexel (via its Package-Requires), so package.el installs them on its own.
  '((rexel :location (recipe
                      :fetcher github
                      :repo "dakra/rexel"
                      :files ("lisp/*.el")))
    (consult-rexel :location (recipe
                              :fetcher github
                              :repo "dakra/rexel"
                              :files ("extensions/consult-rexel/consult-rexel.el")))))

(defun my-rexel/init-rexel ()
  (use-package rexel
    :defer t
    :bind-keymap ("C-c C-r" . rexel-prefix-map)
    :custom
    ;; Show a session's focused block instead of asking what to show
    (rexel-attach-display 'focused)
    ;; In a project, M-x rexel uses the project's session
    (rexel-default-session-function #'rexel-project-session-label)
    ;; Keep the snappy default redraw settings (adaptive fps, 30 fps); the
    ;; native ghostel renderer handles animated programs like pi fine.
    ;; Buffer-locally (rexel-block-mode-hook) only suppress the extra
    ;; mode-line spinner, so plain ghostel buffers keep their own defaults.
    :hook (rexel-block-mode . (lambda ()
                                (setq-local ghostel-spinner-type nil))))
  ;; ghostel: keep TUI apps (btop, htop, yazi) snappy by skipping the
  ;; per-frame plain-text link scan of repainted regions.
  (with-eval-after-load 'ghostel
    (setq ghostel-enable-url-detection nil
          ghostel-enable-file-detection nil))
  ;; Dashboard of Rex blocks with their program status (pi sessions),
  ;; bound to SPC o R and C-c C-r D
  (add-to-list 'load-path
               (file-name-directory (or load-file-name buffer-file-name)))
  (require 'rexel-dashboard)
  (evilified-state-evilify-map rexel-dashboard-mode-map
    :mode rexel-dashboard-mode
    :bindings
    "g" 'rexel-dashboard-refresh)
  (spacemacs/set-leader-keys "oR" #'rexel-dashboard))

(defun my-rexel/init-consult-rexel ()
  (use-package consult-rexel
    ;; :bind would defer :config until a bound key is used
    :demand t
    :after (consult rexel)
    :bind (:map rexel-prefix-map
           ("r" . consult-rexel)
           ("t" . consult-rexel-tab))
    :config
    (consult-rexel-mode 1)
    (add-to-list 'project-switch-commands '(consult-rexel-project "Rexel") t)))

;;; packages.el ends here
