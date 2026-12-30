;;; keybindings.el --- my-org-roam layer keybindings file for Spacemacs.  -*- lexical-binding: t -*-

;; Bound globally under `SPC o r' and in org-mode under `, r'

(my-org//bind-keys "r" "org-roam"
  '(("l" . org-roam-buffer-toggle)
    ("f" . org-roam-node-find)
    ("i" . org-roam-node-insert)
    ("I" . orb-insert-link)
    ("A" . orb-note-actions)
    ("g" . org-roam-graph)
    ("c" . org-roam-capture)))

(my-org//bind-keys "rd" "org-roam-dailies"
  '(("c" . org-roam-dailies-capture-today)
    ("p" . org-roam-dailies-goto-yesterday)
    ("." . org-roam-dailies-goto-today)
    ("n" . org-roam-dailies-goto-tomorrow)))

(my-org//bind-keys "rG" "org-roam-goto"
  '(("d" . org-roam-dailies-goto-date)
    ("p" . org-roam-dailies-goto-previous-note)
    ("n" . org-roam-dailies-goto-next-note)))

(my-org//bind-keys "rr" "org-roam-refs"
  '(("a" . org-roam-ref-add)
    ("f" . org-roam-ref-find)
    ("d" . org-roam-ref-remove)))

(my-org//bind-keys "rt" "org-roam-tags"
  '(("a" . org-roam-tag-add)
    ("d" . org-roam-tag-remove)))

(my-org//bind-keys "ra" "org-roam-aliases"
  '(("a" . org-roam-alias-add)
    ("d" . org-roam-alias-remove)))

;; Bound globally under `SPC o b' and in org-mode under `, r b'

(my-org//bind-keys "rb" "citar"
  '(("o" . citar-open)
    ("i" . citar-insert-citation)
    ("b" . citar-insert-bibtex)
    ("e" . citar-insert-edit)
    ("c" . citar-create-note)
    ("n" . citar-open-notes)
    ("N" . citar-open-note)
    ("f" . citar-open-files)
    ("r" . citar-org-roam-cited)
    ("a" . citar-org-roam-ref-add)
    ("d" . citar-dwim))
  "ob")

(spacemacs/set-leader-keys "obD" #'my-org-roam/doi-to-zotero)
