;;; funcs.el --- my-typst layer functions file for Spacemacs.  -*- lexical-binding: t -*-

(defun my-typst--main-file ()
  "Absolute path of `my-typst-main-file', or nil if unset."
  (when-let* ((main my-typst-main-file)
              (dir (locate-dominating-file default-directory ".dir-locals.el")))
    (expand-file-name main dir)))

(defun my-typst-pin-main ()
  "Pin tinymist to `my-typst-main-file'."
  (interactive)
  (when-let* ((main (my-typst--main-file)))
    (lsp-send-execute-command "tinymist.pinMain" (vector main))))

(defun my-typst-toggle-script-display ()
  "Toggle raised/lowered rendering of math super/subscripts."
  (interactive)
  (setq typst-ts-math-script-display
        (if (car typst-ts-math-script-display)
            '(nil . nil)
          '((raise -0.5) . (raise 0.5))))
  (font-lock-flush))

(defun my-typst-compile-main ()
  "Compile `my-typst-main-file' instead of the current file."
  (interactive)
  (if-let* ((main (my-typst--main-file)))
      (with-current-buffer (find-file-noselect main)
        (typst-ts-compile))
    (user-error "`my-typst-main-file' is not set for this project")))

(defun my-typst--target-buffer ()
  "Buffer of the main file if set, else the current buffer."
  (if-let* ((main (my-typst--main-file)))
      (find-file-noselect main)
    (current-buffer)))

(defun my-typst-preview ()
  "Preview the main file's PDF, or the current file's if no main is set."
  (interactive)
  ;; run from the target buffer: the PDF path is relative to its directory
  (with-current-buffer (my-typst--target-buffer)
    (typst-ts-preview)))

(defun my-typst-compile-and-preview ()
  "Compile and preview the main file, or the current file if no main is set."
  (interactive)
  (with-current-buffer (my-typst--target-buffer)
    (typst-ts-compile t)))

(defun my-typst-watch ()
  "Toggle watching the main file, or the current file if no main is set."
  (interactive)
  (with-current-buffer (my-typst--target-buffer)
    (typst-ts-watch-mode 'toggle)))
