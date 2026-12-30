;;; packages.el --- my-mermaid layer packages file for Spacemacs.  -*- lexical-binding: t -*-

;;; Code:

(defconst my-mermaid-packages
  '(ob-mermaid))

(defun my-mermaid/post-init-ob-mermaid ()
  ;; ob-mermaid is installed by the org layer (`org-enable-mermaid-support');
  ;; resolve the CLI when it loads.  Hard-coding a path breaks whenever the
  ;; node install moves; nil would also work (ob-mermaid falls back to
  ;; `executable-find' itself), but resolving here keeps the failure visible
  ;; in this file.
  (with-eval-after-load 'ob-mermaid
    (setq ob-mermaid-cli-path (executable-find "mmdc"))))
