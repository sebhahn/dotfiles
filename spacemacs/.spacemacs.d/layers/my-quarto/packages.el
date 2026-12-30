;;; packages.el --- my-quarto layer packages file for Spacemacs.  -*- lexical-binding: t -*-

;;; Code:

(defconst my-quarto-packages
  '(quarto-mode))

(defun my-quarto/init-quarto-mode ()
  (use-package quarto-mode
    :mode (("\\.Rmd\\'" . poly-quarto-mode)
           ("\\.qmd\\'" . poly-quarto-mode))
    :config
    (spacemacs/declare-prefix-for-mode 'markdown-mode "mr" "render")
    (spacemacs/set-leader-keys-for-major-mode 'markdown-mode
      "rp" #'my-quarto/render-pdf
      "rh" #'my-quarto/render-html)))
