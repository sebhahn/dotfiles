;;; funcs.el --- my-modeline layer functions file for Spacemacs.  -*- lexical-binding: t -*-

(defvar my-modeline--time-only-active nil
  "Non-nil while the modeline shows the time only.")
(defvar my-modeline--time-only-saved-alist nil
  "Saved `doom-modeline-mode-alist' while the time-only modeline is on.")
(defvar my-modeline--time-only-display-time nil
  "Previous state of `display-time-mode' while the time-only modeline is on.")

(defun my-modeline/toggle-time-only ()
  "Show only the time in the modeline; toggle back to the full modeline."
  (interactive)
  (if my-modeline--time-only-active
      (progn
        (setq doom-modeline-mode-alist my-modeline--time-only-saved-alist)
        (display-time-mode my-modeline--time-only-display-time)
        (doom-modeline-set-modeline 'main t)
        (dolist (buf (buffer-list))
          (with-current-buffer buf
            (or (doom-modeline-auto-set-modeline)
                (doom-modeline-set-modeline 'main))))
        (setq my-modeline--time-only-active nil))
    (setq my-modeline--time-only-saved-alist doom-modeline-mode-alist
          my-modeline--time-only-display-time (bound-and-true-p display-time-mode))
    ;; without this, switching major mode (magit, pdf, ...) would set the
    ;; buffer back to its special modeline while the time-only one is on
    (setq doom-modeline-mode-alist nil)
    ;; `display-time-mode' forces a modeline refresh every second, which
    ;; keeps the clock ticking; restore its previous state on toggle off
    (display-time-mode 1)
    (doom-modeline-set-modeline 'time-only t)
    (dolist (buf (buffer-list))
      (with-current-buffer buf
        (doom-modeline-set-modeline 'time-only)))
    (setq my-modeline--time-only-active t)))
