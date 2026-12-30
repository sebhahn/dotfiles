;;; packages.el --- my-typst layer packages file for Spacemacs.  -*- lexical-binding: t -*-

;;; Code:

(defconst my-typst-packages
  '(typst-ts-mode))

(defun my-typst/init-typst-ts-mode ()
  (use-package typst-ts-mode
    :mode "\\.typ\\'"
    :init
    (require 'treesit nil t)
    (add-to-list 'treesit-language-source-alist
                 '(typst "https://github.com/uben0/tree-sitter-typst"))
    ;; tinymist language server (lsp-mode ships the client in lsp-typst.el)
    (add-hook 'typst-ts-mode-local-vars-hook #'lsp-deferred)
    (add-hook 'lsp-after-open-hook
              (lambda () (when (derived-mode-p 'typst-ts-mode) (my-typst-pin-main))))
    :config
    (setq typst-ts-math-script-display '(nil . nil))
    ;; sub/superscript faces ship at :height 0.85, shrinking the glyphs
    ;; independently of the raise above; keep them the same size as math text
    (set-face-attribute 'typst-ts-subscript-face nil :height 1.0)
    (set-face-attribute 'typst-ts-superscript-face nil :height 1.0)
    (setq typst-ts-preview-function
          (lambda (pdf)
            (when pdf
              (start-process "evince" nil "evince" pdf))))))
