;;; funcs.el --- my-editor layer functions file for Spacemacs.  -*- lexical-binding: t -*-

;; vterm: work around emacs-libvterm's broken icrnl detection with zsh.
;; `vterm-send-return' inspects `vterm--get-icrnl', which reports ICRNL as
;; on for zsh, so it sends LF -- but zsh only submits a line on CR.  Badly,
;; the physical Enter key and C-m can arrive as different events, so instead
;; of rebinding keys we override `vterm-send-return' itself: every binding
;; (RET, <return>, normal/insert state) eventually calls it.  Always send CR.
(defun my-editor/vterm-send-return-cr (&rest _)
  "Send Enter (CR) to libvterm, ignoring the icrnl branch."
  (interactive)
  (deactivate-mark)
  (when (and vterm--term vterm--process (process-live-p vterm--process))
    (process-send-string vterm--process "\C-m")))

(defun my-editor/close-compilation-window-on-success (buffer msg)
  "Bury BUFFER's window shortly after a successful compilation.
MSG is the exit message.  Does nothing when `my-editor-compilation-auto-close'
is nil.  Grep-like buffers are left alone, and so are comint ones, which
show the output of Python scripts."
  (when (and my-editor-compilation-auto-close
             (string-prefix-p "finished" msg)
             (buffer-live-p buffer)
             (with-current-buffer buffer (not (derived-mode-p 'grep-mode 'comint-mode))))
    (run-at-time
     1 nil
     (lambda (buf)
       ;; a new run may have started in the meantime
       (when (and (buffer-live-p buf) (not (get-buffer-process buf)))
         (when-let* ((win (get-buffer-window buf t)))
           (quit-window nil win))))
     buffer)))

;; `SPC s j' (consult-jump-in-buffer → consult-imenu) builds an imenu index
;; from an LSP buffer via `lsp--imenu-create-index'.  The categorized LSP index
;; nests every item one level deeper than the built-in Python parser, and
;; Emacs 31.1's native `imenu--truncate-items' runs `(length (car item))' on
;; each item without a `stringp' guard, so it errors with
;; `wrong-type-argument listp <pos>' as soon as an LSP server is active.
;; Override it with a guarded version.
(defun my-editor//imenu-truncate-items (menulist)
  "Truncate item strings in MENULIST to `imenu-max-item-length'.
Skips items whose car is not a string (the nested entries LSP imenu
produces) to avoid `wrong-type-argument listp <pos>'."
  (dolist (item menulist)
    (when (and (stringp (car item))
               (numberp imenu-max-item-length)
               (> (length (car item)) imenu-max-item-length))
      (setcar item (substring (car item) 0 imenu-max-item-length)))
    (when (imenu--subalist-p item)
      (my-editor//imenu-truncate-items (cdr item))))
  menulist)

;; Company only asks the first backend that has an answer, and lsp-mode puts
;; `company-capf' first, so snippets and words never show up next to the
;; language server's candidates.  Group them into one list instead.
;; `auto-completion-enable-snippets-in-popup' does not cover this backend.
(defun my-editor/company-snippets (command &optional arg &rest args)
  "Like `company-yasnippet', but offer nothing without a prefix.
Otherwise every snippet is listed after a dot.  COMMAND, ARG and ARGS are
those of a company backend."
  (interactive (list 'interactive))
  (unless (and (eq command 'candidates) (string-empty-p arg))
    (apply #'company-yasnippet command arg args)))

(defun my-editor/merge-lsp-completion ()
  "Show language server, snippet and word candidates in one popup."
  (when (bound-and-true-p lsp-completion-mode)
    (let ((merged '(company-capf :separate
                                 my-editor/company-snippets
                                 company-dabbrev-code
                                 company-dabbrev)))
      (setq-local company-backends
                  `(company-files
                    ,merged
                    ,@(seq-difference company-backends
                                      `(company-files company-capf ,merged)))))))

(defun my-editor/company-prefix-first (candidates)
  "Move CANDIDATES starting with the typed text before fuzzy matches.
Language servers return many fuzzy matches, which would bury the snippets
and words.  Also drops words that another backend offers already."
  (let ((seen (make-hash-table :test #'equal))
        (prefix (or company-prefix ""))
        exact fuzzy)
    (dolist (candidate candidates)
      (let ((snippet (get-text-property 0 'yas-template candidate)))
        (unless (and (not snippet) (gethash candidate seen))
          (unless snippet (puthash candidate t seen))
          (if (string-prefix-p prefix candidate t)
              (push candidate exact)
            (push candidate fuzzy)))))
    (nconc (nreverse exact) (nreverse fuzzy))))
