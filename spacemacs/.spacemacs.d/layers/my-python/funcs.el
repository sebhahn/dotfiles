;;; funcs.el --- my-python layer functions file for Spacemacs.  -*- lexical-binding: t -*-

(defun my-python/send-region-compilation(start end)
  (interactive "r")
  (let ((cur-window (selected-window)))
    (append-to-buffer (get-buffer "*compilation*") start end)
    (switch-to-buffer-other-window (get-buffer "*compilation*"))
    (evil-insert-state)
    (execute-kbd-macro (read-kbd-macro "DEL"))
    (execute-kbd-macro (read-kbd-macro "RET"))
    (select-window cur-window)))

(defun my-python/send-region-compilation-dbg(start end)
  (interactive "r")
  (append-to-buffer (get-buffer "*compilation*") start end)
  (switch-to-buffer-other-window (get-buffer "*compilation*"))
  (evil-insert-state)
  (execute-kbd-macro (read-kbd-macro "DEL"))
  (execute-kbd-macro (read-kbd-macro "RET")))

(defvar my-python--last-cmd nil)
(defvar my-python--last-dir nil)
(defvar my-python--last-compile-start-time nil)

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
  (let ((start-time (float-time))
        (buf (compilation-start cmd t #'my-python--rotate-compilation-buffer)))
    ;; compilation-start sets compilation--start-time inside itself, but the
    ;; variable can be nil when compilation-handle-exit fires (race: process
    ;; exits before Emacs finishes setting up the comint buffer).  Force-set it
    ;; here while still in the synchronous call stack (before the event loop
    ;; can fire the sentinel).
    (when (buffer-live-p buf)
      (with-current-buffer buf
        (setq compilation--start-time start-time)))
    buf))

(defun my-python/python-execute-file ()
  "Execute a python script in a shell."
  (interactive)
  (let ((cmd (format "%s %s"
                     (executable-find python-shell-interpreter)
                     (shell-quote-argument (file-name-nondirectory buffer-file-name)))))
    (setq my-python--last-cmd cmd
          my-python--last-dir default-directory)
    (my-python--run-cmd cmd)))

(defun my-python/rerun-last-file ()
  "Re-run the last python script executed via `my-python/python-execute-file'."
  (interactive)
  (if my-python--last-cmd
      (let ((default-directory my-python--last-dir))
        (my-python--run-cmd my-python--last-cmd))
    (user-error "No python file has been executed yet")))

;; The spacemacs python layer forces `python-shell-interpreter' to an absolute
;; system ipython3 (its :config runs `python-setup-shell' whenever the value
;; equals the standard value, which is "python3" in Emacs 30 -- so seeding the
;; default cannot win). pet honors absolute paths as-is, so the venv is never
;; used. Pin the interpreter from pet's detected venv root *last*, on
;; `python-mode-local-vars-hook', so it survives both pet and the layer.
(defun my-python/use-venv-interpreter ()
  "Point `python-shell-interpreter' at the pet-detected venv python."
  (when (bound-and-true-p python-shell-virtualenv-root)
    (let ((py (expand-file-name "bin/python" python-shell-virtualenv-root)))
      (when (file-executable-p py)
        (setq-local python-shell-interpreter py
                    python-shell-interpreter-args "-i")))))

;; Pin the python lsp servers: pylsp and ty-ls both register with priority
;; -1, so without pinning the choice between them is arbitrary.  ty-ls is the
;; main server (type checking, completions, hover); ruff runs as add-on
;; server for linting/formatting.
(defun my-python/pin-lsp-clients ()
  "Use only ty and ruff as lsp servers in the current buffer."
  (setq-local lsp-enabled-clients '(ty-ls ruff)))

;; compilation-start-hook fires inside compilation-start, in the compilation
;; buffer, after compilation--start-time is set but before compile returns.
;; Save to a plain global so kill-all-local-variables (called by
;; inferior-python-mode immediately after compile in spacemacs/python-execute-file)
;; cannot wipe it.
(defun my-python--save-start-time (_proc)
  (setq my-python--last-compile-start-time compilation--start-time))

;; Named advice: restore the real start time when it was wiped.
(defun my-python--guard-nil-start-time (&rest _)
  (unless compilation--start-time
    (setq compilation--start-time
          (or my-python--last-compile-start-time (float-time)))))
