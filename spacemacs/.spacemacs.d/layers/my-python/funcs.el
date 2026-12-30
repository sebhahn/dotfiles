;;; funcs.el --- my-python layer functions file for Spacemacs.  -*- lexical-binding: t -*-

(defun my-python/send-region-compilation (start end)
  "Send the region to the script running in *compilation*."
  (interactive "r")
  (let ((cur-window (selected-window)))
    (my-python/send-region-compilation-dbg start end)
    (select-window cur-window)))

(defun my-python/send-region-compilation-dbg (start end)
  "Send the region to the script running in *compilation* and go there."
  (interactive "r")
  (let ((text (string-trim-right (buffer-substring-no-properties start end) "\n+")))
    (unless (get-buffer-process "*compilation*")
      (user-error "No script is running in *compilation*"))
    (switch-to-buffer-other-window "*compilation*")
    (goto-char (point-max))
    (insert text)
    (comint-send-input)
    (evil-insert-state)))

(defvar my-python--last-cmd nil)
(defvar my-python--last-dir nil)

(defun my-python--rotate-compilation-buffer (_)
  "Rename existing *compilation* to *compilation-N* and return \"*compilation*\"."
  (when (get-buffer "*compilation*")
    (let ((n 2))
      (while (get-buffer (format "*compilation-%d*" n))
        (cl-incf n))
      (with-current-buffer (get-buffer "*compilation*")
        (rename-buffer (format "*compilation-%d*" n)))))
  "*compilation*")

(defun my-python--run-cmd (cmd)
  ;; `compile' does this, `compilation-start' does not
  (save-some-buffers (not compilation-ask-about-save)
                     compilation-save-buffers-predicate)
  (compilation-start cmd t #'my-python--rotate-compilation-buffer))

(defun my-python--file-command ()
  "Return the shell command that runs the current file."
  (unless buffer-file-name
    (user-error "This buffer is not visiting a file"))
  (my-python/refresh-venv)
  ;; without a venv the interpreter is the global ipython, which does not see
  ;; the system packages and whose tracebacks compilation-mode cannot parse
  (let ((python (if python-shell-virtualenv-root python-shell-interpreter "python3")))
    (format "%s %s"
            (shell-quote-argument
             (or (executable-find python)
                 (user-error "%s not found" python)))
            (shell-quote-argument (file-name-nondirectory buffer-file-name)))))

(defun my-python/python-execute-file ()
  "Execute a python script in a shell."
  (interactive)
  (let ((cmd (my-python--file-command)))
    (setq my-python--last-cmd cmd
          my-python--last-dir default-directory)
    (my-python--run-cmd cmd)))

(defun my-python/compile-file (arg)
  "Like `spacemacs/python-execute-file', with `my-python--file-command'.
With prefix ARG, edit the command first."
  (interactive "P")
  (let ((compile-command (my-python--file-command)))
    (if arg
        (call-interactively #'compile)
      (compile compile-command t)
      ;; the detection starts another python and blocks Emacs meanwhile
      (let ((python-shell-prompt-detect-enabled nil))
        (with-current-buffer "*compilation*"
          (inferior-python-mode))))
    ;; `compile' stores an edited command in `compile-command'
    (setq my-python--last-cmd compile-command
          my-python--last-dir default-directory)))

(defun my-python/rerun-last-file ()
  "Re-run the last python script, started with either execute command."
  (interactive)
  (if my-python--last-cmd
      (let ((default-directory my-python--last-dir))
        (my-python--run-cmd my-python--last-cmd))
    (user-error "No python file has been executed yet")))

;; The spacemacs python layer sets `python-shell-interpreter' to ipython3 if
;; there is one, and pet then looks for that name in the venv first and falls
;; back to the global one.  So in a venv without ipython the REPL and scripts
;; would run outside of it.  Pin the interpreter from pet's detected venv root
;; *last*, on `python-mode-local-vars-hook', so it survives both pet and the layer.
(defun my-python/use-venv-interpreter ()
  "Point `python-shell-interpreter' at the pet-detected venv python."
  (when (bound-and-true-p python-shell-virtualenv-root)
    (let ((py (expand-file-name "bin/python" python-shell-virtualenv-root)))
      (when (file-executable-p py)
        (setq-local python-shell-interpreter py
                    python-shell-interpreter-args "-i")))))

(defun my-python/refresh-venv (&rest _)
  "Pick up a venv that was created after the file was opened.
Pet caches that a project has none."
  (when (and (derived-mode-p 'python-mode)
             (not python-shell-virtualenv-root))
    (pet-cache-clear-project)
    (when-let* ((root (pet-virtualenv-root)))
      (setq-local python-shell-virtualenv-root root)
      (my-python/use-venv-interpreter))))

(defun my-python/setup-dedicated-repl ()
  "Use one REPL per project, and one per file outside of projects.
With `project' alone, `run-python' asks for a project outside of one."
  (setq-local python-shell-dedicated (if (project-current) 'project 'buffer)))

;; Pin the python lsp servers: pylsp and ty-ls both register with priority
;; -1, so without pinning the choice between them is arbitrary.  ty-ls is the
;; main server (type checking, completions, hover); ruff runs as add-on
;; server for linting/formatting.
(defun my-python/pin-lsp-clients ()
  "Use only ty and ruff as lsp servers in the current buffer."
  (setq-local lsp-enabled-clients '(ty-ls ruff)))

;; The lsp layer marks its jump handler as async, so `SPC m g g' counts it as
;; done even if it fails, and never tries the next handler.  Only count it as
;; done if a server can answer, so the jump still works when ty is down.
(defun my-python//lsp-definition-p ()
  "Non-nil if a connected lsp server can find definitions."
  (lsp-feature? "textDocument/definition"))

(defun my-python/setup-jump-handler ()
  "Let `spacemacs/jump-to-definition' fall back when no server can answer."
  (when (derived-mode-p 'python-mode)
    (setq spacemacs-jump-handlers
          (cons '(lsp-ui-peek-find-definitions :async my-python//lsp-definition-p)
                (seq-remove (lambda (handler)
                              (eq (car-safe handler) 'lsp-ui-peek-find-definitions))
                            spacemacs-jump-handlers)))))
