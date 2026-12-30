;;; keybindings.el --- my-consult layer keybindings file for Spacemacs.  -*- lexical-binding: t -*-

(spacemacs/set-leader-keys
  "fz" #'consult-fd
  "jd" #'consult-dir
  "on" #'consult-notes
  "orF" #'consult-org-roam-file-find
  "orb" #'consult-org-roam-backlinks
  "or/" #'consult-org-roam-search)

(spacemacs/set-leader-keys-for-major-mode 'org-mode
  "rF" #'consult-org-roam-file-find
  "rB" #'consult-org-roam-backlinks
  "r/" #'consult-org-roam-search)
