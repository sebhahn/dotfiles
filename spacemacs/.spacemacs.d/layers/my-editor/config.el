;;; config.el --- my-editor layer configuration file for Spacemacs.  -*- lexical-binding: t -*-

;; Show the compilation buffer only briefly: bury its window a second after a
;; successful run, keep it around on failure so the errors stay visible.
;; Covers `SPC p c', `M-x compile' and `, c c' (typst-ts-compilation-mode
;; derives from compilation-mode).
(defvar my-editor-compilation-auto-close t
  "When non-nil, bury the compilation window after a successful run.
Toggle with `SPC t q'.")

(add-hook 'compilation-finish-functions
          #'my-editor/close-compilation-window-on-success)

(with-eval-after-load 'imenu
  (defalias 'imenu--truncate-items #'my-editor//imenu-truncate-items))
