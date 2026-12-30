;;; keybindings.el --- my-org layer keybindings file for Spacemacs.  -*- lexical-binding: t -*-

;; Bound globally under `SPC o' and in org-mode under `,'

(my-org//bind-keys "l" "org-link"
  '(("s" . org-store-link)
    ("i" . org-insert-link)))

(my-org//bind-keys "j" "org-journal"
  '(("j" . org-journal-new-entry)
    ("k" . org-journal-new-scheduled-entry)
    ("s" . org-journal-search)
    ("n" . org-journal-next-entry)
    ("p" . org-journal-previous-entry)
    ("f" . org-journal-open-current-journal-file)))

(my-org//bind-keys "k" "org-clock"
  '(("i" . org-clock-in)
    ("o" . org-clock-out)
    ("c" . org-clock-cancel)
    ("e" . org-set-effort)
    ("m" . org-clock-modify-effort-estimate)
    ("g" . org-clock-goto)
    ("j" . org-clock-jump-to-current-clock)
    ("r" . org-clock-report)
    ("R" . org-resolve-clocks)
    ("d" . org-clock-mark-default-task)
    ("k" . org-clock-display)
    ("v" . org-clock-remove-overlays)
    ("l" . org-clock-in-last)))

;; Global only

(spacemacs/declare-prefix "oa" "org-agenda")
(spacemacs/set-leader-keys
  "m'" 'org-edit-src-exit
  "oo" 'org-agenda
  "oc" 'org-capture
  "osr" 'org-refile
  "osa" 'org-toggle-archive-tag
  "ojd" 'org-journal-display-entry
  "oTh" 'org-toggle-heading
  "oS" 'org-download-screenshot
  "oC" 'org-download-clipboard
  "oY" 'org-download-yank
  "oar" 'org-agenda-clockreport-mode
  "oas" 'org-agenda-sunrise-sunset
  "oat" 'spacemacs/org-agenda-transient-state/body
  "oak" 'org-agenda-show-clocking-issues
  "oan" 'org-agenda-next-line
  "oag" 'org-agenda-toggle-time-grid
  "oafr" 'org-agenda-filter-remove-all
  "oaft" 'org-agenda-filter-by-tag)

;; org-mode only

(spacemacs/declare-prefix-for-mode 'org-mode "i" "insert")
(spacemacs/set-leader-keys-for-major-mode 'org-mode
  "sr" 'org-refile
  "is" 'my-org/insert-subheading
  "it" 'my-org/insert-timestamp-below-heading
  "iT" 'my-org/insert-active-timestamp-below-heading
  "C-l" 'org-toggle-latex-fragment)

;; Agenda buffers

(spacemacs/set-leader-keys-for-major-mode 'org-agenda-mode
  "r" 'org-agenda-clockreport-mode
  "t" 'spacemacs/org-agenda-transient-state/body
  "k" 'org-agenda-show-clocking-issues
  "u" 'my-org/agenda-toggle-upcoming
  "w" 'my-org/agenda-toggle-week
  "n" 'org-agenda-forward-block
  "p" 'org-agenda-backward-block
  "f" 'org-agenda-filter-by-category
  "x" 'org-agenda-filter-remove-all
  "z" 'org-agenda-add-note
  "j" 'org-agenda-clock-goto
  "g" 'my/gcal-sync)
