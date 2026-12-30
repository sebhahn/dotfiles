;;; packages.el --- my-python layer packages file for Spacemacs.  -*- lexical-binding: t -*-

;;; Code:

(defconst my-python-packages
  '(python))

(defun my-python/post-init-python ()
  ;; NOTE: pet sets `python-shell-interpreter' to the project venv, but the
  ;; spacemacs python layer forces it back to an absolute system ipython3, so
  ;; pet alone does not win. The interpreter is pinned last (depth 90) via
  ;; `my-python/use-venv-interpreter'. Do not set the interpreter here.
  (add-hook 'python-mode-local-vars-hook #'my-python/use-venv-interpreter 90)
  ;; has to run before `spacemacs//python-setup-backend' starts lsp
  (add-hook 'python-mode-local-vars-hook #'my-python/pin-lsp-clients -10)

  (setq python-shell-prompt-detect-enabled nil
        python-shell-prompt-regexp ">>> "
        python-shell-prompt-block-regexp "\\.\\.\\. "
        python-shell-prompt-output-regexp "")

  (advice-add 'python-shell-completion-at-point :around
              (lambda (orig-fun &rest args)
                (condition-case nil
                    (apply orig-fun args)
                  (json-parse-error nil))))
  (add-hook 'compilation-start-hook #'my-python--save-start-time)

  (advice-add 'compilation-handle-exit :before
              #'my-python--guard-nil-start-time))
