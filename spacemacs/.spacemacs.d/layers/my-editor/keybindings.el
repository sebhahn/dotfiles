;;; keybindings.el --- my-editor layer keybindings file for Spacemacs.  -*- lexical-binding: t -*-

(spacemacs|add-toggle compilation-auto-close
  :status my-editor-compilation-auto-close
  :on (setq my-editor-compilation-auto-close t)
  :off (setq my-editor-compilation-auto-close nil)
  :documentation "Bury the compilation window after a successful run."
  :evil-leader "tq")

;; SPC c c: prompt for a per-project compile command (make, task, anything)
;; and remember it per project. SPC c r (recompile) re-runs the last one.
(spacemacs/set-leader-keys "cc" #'projectile-compile-project)
