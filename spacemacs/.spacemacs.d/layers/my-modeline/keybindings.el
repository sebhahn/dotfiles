;;; keybindings.el --- my-modeline layer keybindings file for Spacemacs.  -*- lexical-binding: t -*-

;; modeline shortcuts
;; swap the defaults: SPC t m t toggles the modeline, SPC t m T the clock
(spacemacs/set-leader-keys
  "tmt" #'spacemacs/toggle-mode-line
  "tmT" #'spacemacs/toggle-display-time
  "tmo" #'my-modeline/toggle-time-only)
