;;; capture.el --- my-org layer capture templates for Spacemacs.  -*- lexical-binding: t -*-

;;; Commentary:

;; Capture templates and the functions they use.  Loaded from funcs.el.

;;; Code:

(defun my-org//capture-year-file ()
  "Return the path of the journal file of the current year."
  (my-org//agenda-file (format-time-string "%Y.org")))

(defun my-org/capture-journal-find-month ()
  "Find the month heading for a journal entry, creating it if absent."
  (let* ((journal-heading "* Journal")
         (month (format-time-string "%B"))
         (month-heading (format "** %s" month)))
    (goto-char (point-min))
    (if (re-search-forward journal-heading nil t)
        (unless (re-search-forward month-heading nil t)
          (goto-char (point-max))
          (insert (format "%s\n" month-heading)))
      (goto-char (point-max))
      (insert (format "%s\n%s\n" journal-heading month-heading)))
    (re-search-backward month-heading nil t))
  (point))

(defun my-org//setup-capture ()
  "Configure the capture templates."
  (let ((refile (my-org//agenda-file "refile.org"))
        (diary (my-org//agenda-file "diary.org")))
    (setq org-capture-templates
          `(("t" "todo+clock in" entry (file ,refile)
             "* TODO %?\n%U\n%a\n" :clock-in t :clock-resume t)
            ("T" "todo" entry (file ,refile)
             "* TODO %?\n%U\n%a\n")
            ("n" "note" entry (file ,refile)
             "* %? :NOTE:\n%U\n%a\n")
            ("r" "memo" entry (file ,refile)
             "* %? :MEMO:\n%U\n%a\n")
            ("h" "hsaf journal" entry (file+olp+datetree ,(my-org//agenda-file "hsaf.org") "Diary")
             "* %?\n%U\n")
            ("j" "journal+clock in" entry (file+olp+datetree ,diary)
             "* %?\n%U\n" :clock-in t :clock-resume t)
            ("J" "journal" entry (file+olp+datetree ,diary)
             "* %?\n%U\n")
            ("d" "all day journal" entry (file+olp+datetree ,diary)
             "* %?\n%t\n")
            ("y" "yearly-journal"
             entry
             (file+function
              my-org//capture-year-file
              my-org/capture-journal-find-month)
             "** %U\n %?")
            ("c" "add org contact" entry (file ,(my-org//agenda-file "contacts.org"))
             "* %(org-contacts-template-name)")
            ("m" "meeting" entry (file ,refile)
             "* %? :MEETING:\n%U" :clock-in t :clock-resume t)
            ("p" "phone call" entry (file ,refile)
             "* %? :PHONE:\n%U" :clock-in t :clock-resume t)
            ("a" "habit" entry (file ,refile)
             "* TODO %?\n%U\n%a\nSCHEDULED: %(format-time-string \"<%Y-%m-%d %a .+1d/3d>\")\n:PROPERTIES:\n:STYLE: habit\n:REPEAT_TO_STATE: TODO\n:END:\n")))))
