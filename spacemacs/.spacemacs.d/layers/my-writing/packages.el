;;; packages.el --- my-writing layer packages file for Spacemacs.  -*- lexical-binding: t -*-

;;; Commentary:

;; Centered layouts for writing prose.

;;; Code:

(defconst my-writing-packages
  '(visual-fill-column
    writeroom-mode))

(defun my-writing/init-visual-fill-column ()
  (use-package visual-fill-column
    :defer t))

(defun my-writing/post-init-writeroom-mode ()
  (setq writeroom-width 120)
  (setq writeroom-fullscreen-effect 'maximized))
