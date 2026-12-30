;;; funcs.el --- my-quarto layer functions file for Spacemacs.  -*- lexical-binding: t -*-

(defun my-quarto/render-pdf ()
  (interactive)
  (compile (concat "quarto render " (shell-quote-argument buffer-file-name) " --to pdf")))

(defun my-quarto/render-html ()
  (interactive)
  (compile (concat "quarto render " (shell-quote-argument buffer-file-name) " --to html")))
