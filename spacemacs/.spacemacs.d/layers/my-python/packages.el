;;; packages.el --- my-python layer packages file for Spacemacs.  -*- lexical-binding: t -*-

;;; Code:

(defconst my-python-packages
  '(python))

(defun my-python/post-init-python ()
  ;; the interpreter is pinned last (depth 90), do not set it here
  (add-hook 'python-mode-local-vars-hook #'my-python/use-venv-interpreter 90)
  (add-hook 'python-mode-local-vars-hook #'my-python/setup-dedicated-repl)
  (advice-add 'spacemacs/python-start-or-switch-repl :before #'my-python/refresh-venv)
  (advice-add 'spacemacs/python-execute-file :override #'my-python/compile-file)
  ;; has to run before `spacemacs//python-setup-backend' starts lsp
  (add-hook 'python-mode-local-vars-hook #'my-python/pin-lsp-clients -10)
  ;; has to run after the lsp layer has added its own jump handler
  (add-hook 'lsp-after-open-hook #'my-python/setup-jump-handler 90)

  ;; the tree-sitter variant needs the python grammar, which is not installed
  (setq python-pytest-use-treesit nil)

  ;; it changes the file on disk and reverts the buffer, unsaved edits are lost
  (advice-add 'spacemacs/python-remove-unused-imports :before
              (lambda (&rest _) (save-buffer))
              '((name . my-python/save-first)))

  (advice-add 'python-shell-completion-at-point :around
              (lambda (orig-fun &rest args)
                (condition-case nil
                    (apply orig-fun args)
                  (json-parse-error nil))))

  ;; `inferior-python-mode' in `spacemacs/python-execute-file' would wipe it,
  ;; and the end of the script then fails with an error
  (put 'compilation--start-time 'permanent-local t))
