;;; agenda.el --- my-org layer agenda for Spacemacs.  -*- lexical-binding: t -*-

;;; Commentary:

;; Agenda settings, the custom agenda commands and the functions they use.
;; Loaded from funcs.el.

;;; Code:

(defun my-org/agenda-deadline-prefix ()
  "Return the deadline date of the entry at point as an agenda prefix."
  (let ((deadline (org-entry-get nil "DEADLINE")))
    (if deadline (format "%s: " (substring deadline 1 11)) "")))

(defun my-org/agenda-upcoming-entry (entry)
  "Return agenda line ENTRY laid out in columns for the upcoming events.
The columns are the date, left blank here, the time, the category and
the title, with the day count of a multi-day event after the title."
  (let* ((props (text-properties-at 0 entry))
         (title (substring entry (- (length entry)
                                    (length (plist-get props 'txt)))))
         (extra (plist-get props 'extra))
         (count (and (string-match "([0-9]+/[0-9]+)" extra)
                     (concat " " (match-string 0 extra))))
         (time (string-trim (plist-get props 'time) nil "\\.+")))
    (when count
      (let ((end (or (string-match org-tag-group-re title) (length title))))
        (setq title (concat (substring title 0 end)
                            (apply #'propertize count props)
                            (substring title end)))))
    (concat (apply #'propertize
                   (format "%16s%-14s%-8s" ""
                           (if (equal time "") "all day"
                             (replace-regexp-in-string
                              "\\b[0-9]:" "0\\&" time))
                           (plist-get props 'org-category))
                   props)
            title)))

(defun my-org/agenda-upcoming-day (date entries)
  "Return the agenda lines of DATE, a Gregorian date list, with its ENTRIES.
The last line holds a dash, for when there is no entry to show.  Every line
has the date as text property; `my-org/agenda-upcoming-show-dates' displays it."
  (let ((label (format-time-string
                "%a %d %b"
                (org-time-from-absolute
                 (calendar-absolute-from-gregorian date))))
        (org-agenda-sort-notime-is-late nil)) ; all-day events first
    (propertize
     (concat (when entries
               (concat (org-agenda-finalize-entries
                        (mapcar #'my-org/agenda-upcoming-entry entries) 'agenda)
                       "\n"))
             (make-string 16 ?\s)
             (propertize "-" 'face 'shadow))
     'my-org-upcoming-day
     (propertize label 'face (org-agenda-get-day-face date)))))

(defun my-org/agenda-upcoming-show-dates (&rest _)
  "Show the date of each upcoming day on its first visible line.
Hide the line with the dash on days with a visible entry.  This has to run
again whenever a filter hides or shows entries."
  (save-excursion
    (save-restriction
      (widen)
      (goto-char (point-min))
      (with-silent-modifications
        (let (shown)
          (while (not (eobp))
            (when-let* ((label (org-get-at-bol 'my-org-upcoming-day)))
              (let* ((bol (point))
                     (beg (+ bol 2))
                     (end (+ beg (length label)))
                     (first (not (equal label shown)))
                     (text (make-string (length label) ?\s)))
                (unless (org-get-at-bol 'org-hd-marker) ; the dash
                  (put-text-property (1- bol) (line-end-position) 'invisible
                                     (unless first 'org-filtered)))
                (when (and first (not (invisible-p bol)))
                  (setq text label
                        shown label))
                (unless (equal text (buffer-substring-no-properties beg end))
                  (goto-char beg)
                  (delete-region beg end)
                  (insert (apply #'propertize text (text-properties-at bol)))
                  (when (eq text label)
                    (put-text-property beg end 'face
                                       (get-text-property 0 'face label))))))
            (forward-line 1)))))))

(defvar my-org-agenda-show-upcoming t
  "Non-nil means `my-org/agenda-upcoming' shows its events.")

(defun my-org/agenda-toggle-upcoming ()
  "Show or hide the upcoming events in the agenda."
  (interactive nil org-agenda-mode)
  (setq my-org-agenda-show-upcoming (not my-org-agenda-show-upcoming))
  (org-agenda-redo)
  (message "Upcoming events %s"
           (if my-org-agenda-show-upcoming "shown" "hidden")))

(defun my-org/agenda-toggle-week ()
  "Switch the agenda between the day and the week view.
The week view starts with point on the day shown before.  Going back
shows the day at point, or today if point is not on a day."
  (interactive nil org-agenda-mode)
  (let ((goto-day (lambda (day)
                    (goto-char (or (text-property-any
                                    (point-min) (point-max) 'day day)
                                   (point-min))))))
    (if (eq org-agenda-current-span 'week)
        (progn
          (unless (eq (org-get-at-bol 'org-agenda-type) 'agenda)
            (funcall goto-day (org-today)))
          (org-agenda-day-view))
      (let ((day org-starting-day))
        ;; the span can only be changed from within the agenda block
        (goto-char (point-min))
        (org-agenda-week-view)
        (funcall goto-day day)))))

(defun my-org/agenda-upcoming (days)
  "Agenda block with the events of the DAYS days after the displayed one.
Events are grouped by day, with a blank line between the days; days
without events are listed too.
Events are entries with a plain active timestamp; deadlines and
scheduled tasks are left out.  An event over several days is listed
on each of them.
Insert nothing if the agenda block above does not show a single day or
if `my-org-agenda-show-upcoming' is nil."
  (when (and my-org-agenda-show-upcoming
             (eq org-agenda-current-span 'day))
    (org-compile-prefix-format 'agenda)
    (org-set-sorting-strategy 'agenda)
    (let ((files (org-agenda-files nil 'ifmode))
          (day org-starting-day)
          blocks)
      (dotimes (n days)
        (let ((date (calendar-gregorian-from-absolute (+ day n 1))))
          (push (my-org/agenda-upcoming-day
                 date
                 (mapcan (lambda (file)
                           (org-agenda-get-day-entries file date :timestamp))
                         files))
                blocks)))
      (org-agenda-prepare)
      (let ((start (point)))
        (insert (propertize (format "Upcoming events (next %d days)" days)
                            'face 'org-agenda-structure)
                "\n")
        (org-agenda-mark-header-line start)
        (insert (string-join (nreverse blocks) "\n\n") "\n")
        (add-text-properties start (point) '(org-agenda-type tags))))))

(defun my-org/agenda-ia-timestamp (&optional entry)
  "Return the inactive timestamp of the entry at point.
With agenda line ENTRY, return the timestamp of the entry it points to.
Return the empty string when there is none."
  (let ((marker (and entry (get-text-property 0 'org-marker entry))))
    (or (if marker
            (org-with-point-at marker (org-entry-get nil "TIMESTAMP_IA"))
          (org-entry-get nil "TIMESTAMP_IA"))
        "")))

(defun my-org/agenda-ia-timestamp-prefix ()
  "Return the inactive timestamp of the entry at point as an agenda prefix."
  (let ((timestamp (my-org/agenda-ia-timestamp)))
    (if (equal timestamp "") "            "
      (format "%s: " (substring timestamp 1 11)))))

(defun my-org/agenda-cmp-ia-timestamp (a b)
  "Compare agenda entries A and B by their inactive timestamps.
`ts-up' only sorts active timestamps, so reminders need this."
  (let ((ta (my-org/agenda-ia-timestamp a))
        (tb (my-org/agenda-ia-timestamp b)))
    (cond ((string< ta tb) -1)
          ((string< tb ta) +1))))

(defun my-org/agenda-block-header-p ()
  "Non-nil if the line at point is the header of a tags block.
These headers carry the `org-agenda-structure' face and, unlike
agenda day headers, no `day' text property."
  (and (not (get-text-property (point) 'day))
       (let ((face (get-text-property (point) 'face)))
         (if (listp face)
             (memq 'org-agenda-structure face)
           (eq 'org-agenda-structure face)))))

(defun my-org/agenda-section-start-p ()
  "Non-nil if the line at point starts a section: a date or a block header."
  (or (get-text-property (point) 'day)
      (my-org/agenda-block-header-p)))

(defun my-org/agenda-remove-empty-block-headers ()
  "Remove the headers of agenda blocks that contain no entries.
Tags blocks in a custom agenda view keep their headers when the
search matches nothing, cluttering the view.  Agenda day headers
are left alone: they carry a `day' text property that block
headers lack."
  (let ((inhibit-read-only t))
    (save-excursion
      (goto-char (point-min))
      (while (not (eobp))
        (if (and (my-org/agenda-block-header-p)
                 (save-excursion
                   (forward-line 1)
                   (or (eobp) (my-org/agenda-section-start-p))))
            (let ((start (point)))
              (forward-line 1)
              (delete-region start (point)))
          (forward-line 1))))))

;; Blocks of the custom agenda commands

(defconst my-org--memo-settings
  '((org-agenda-overriding-header "Reminders")
    (org-agenda-prefix-format "  %(my-org/agenda-ia-timestamp-prefix)")
    (org-tags-match-list-sublevels t)
    (org-agenda-cmp-user-defined #'my-org/agenda-cmp-ia-timestamp)
    (org-agenda-sorting-strategy '(user-defined-up)))
  "Agenda settings for a list of memos, sorted by inactive timestamp.")

(defconst my-org--short-prefix '((org-agenda-prefix-format "  %?-12t% s"))
  "Agenda setting for a prefix without the category.")

(defun my-org//agenda-day-block (log-items)
  "Return the agenda block of the day, logging LOG-ITEMS."
  `(agenda ""
           ((org-agenda-show-log t)
            (org-agenda-log-mode-items ',log-items))))

(defun my-org//agenda-refile-block (&optional settings)
  "Return the agenda block of entries to refile, with extra SETTINGS."
  `(tags "REFILE"
         ((org-agenda-overriding-header "Stuff to refile")
          ,@settings
          (org-tags-match-list-sublevels nil))))

(defun my-org//agenda-kanban-blocks (type match &optional settings)
  "Return one agenda block for each open todo keyword.
TYPE is the type of the blocks and MATCH a format string that turns the
keyword into their search.  SETTINGS are extra settings."
  (mapcar (lambda (state)
            `(,type ,(format match (car state))
                    ((org-agenda-overriding-header ,(cdr state))
                     (org-agenda-todo-list-sublevels nil)
                     ,@settings
                     (org-agenda-sorting-strategy '(priority-down)))))
          '(("TODO" . "Todo")
            ("INPR" . "In progress")
            ("WAIT" . "Waiting")
            ("HOLD" . "On hold"))))

(defun my-org//agenda-eisenhower-blocks ()
  "Return one agenda block for each priority of the projects."
  (mapcar (lambda (priority)
            `(tags-todo ,(format "+PRJ+PRIORITY=\"%s\"" (car priority))
                        ((org-agenda-overriding-header ,(cdr priority))
                         (org-agenda-todo-list-sublevels nil)
                         (org-agenda-sorting-strategy '(category-keep)))))
          '(("A" . "Urgent and Important (kitchen fire)")
            ("B" . "Important (find date, personally)")
            ("C" . "Urgent (interruptions, delegate)")
            ("D" . "Time waster"))))

(defun my-org//agenda-commands ()
  "Return the value for `org-agenda-custom-commands'."
  `(("N" "Notes" tags "NOTE"
     ((org-agenda-overriding-header "Notes")
      (org-tags-match-list-sublevels t)))
    ("r" "Reminders" tags "+MEMO" ,my-org--memo-settings)
    ("d" "Upcoming deadlines" tags-todo "DEADLINE<=\"<+1m>\""
     ((org-agenda-overriding-header "Upcoming deadlines")
      (org-agenda-todo-list-sublevels nil)
      (org-agenda-prefix-format "  %(my-org/agenda-deadline-prefix)")
      (org-agenda-sorting-strategy '(deadline-up))))
    ("w" "Weekly Review" agenda ""
     ((org-agenda-span 7)
      (org-deadline-warning-days 0)))
    ("e" "Eisenhower matrix"
     (,(my-org//agenda-day-block '(clock closed state))
      ,@(my-org//agenda-eisenhower-blocks)))
    ("h" "Habits" tags-todo "STYLE=\"habit\""
     ((org-agenda-overriding-header "Habits")
      (org-agenda-sorting-strategy '(todo-state-down effort-up category-keep))))
    ("t" "Kanban agenda (tasks only)"
     (,(my-org//agenda-day-block '(clock closed state))
      ,(my-org//agenda-refile-block)
      (tags "+MEMO" ,my-org--memo-settings)
      ,@(my-org//agenda-kanban-blocks 'tags "-PRJ/%s")))
    ("k" "Kanban agenda (projects only)"
     (,(my-org//agenda-day-block '(clock))
      (my-org/agenda-upcoming 7
                              ((org-agenda-prefix-format
                                "                %-14t%-8c% s")))
      (tags-todo "DEADLINE<=\"<+90d>\""
                 ((org-agenda-overriding-header "Deadlines (next 3 months)")
                  (org-agenda-todo-list-sublevels nil)
                  (org-agenda-prefix-format "  %(my-org/agenda-deadline-prefix)")
                  (org-agenda-sorting-strategy '(deadline-up))))
      ,(my-org//agenda-refile-block my-org--short-prefix)
      (tags "+MEMO" ,my-org--memo-settings)
      ,@(my-org//agenda-kanban-blocks 'tags "PRJ/%s" my-org--short-prefix)))
    ("K" "Kanban agenda (projects + tasks)"
     (,(my-org//agenda-day-block '(clock closed state))
      ,(my-org//agenda-refile-block)
      (tags "+MEMO" ,my-org--memo-settings)
      ,@(my-org//agenda-kanban-blocks 'todo "%s")))))

(defun my-org//setup-agenda ()
  "Configure the agenda and the calendar."
  (setq org-agenda-span 'day)
  (setq org-agenda-files (list (directory-file-name my-org-agenda-directory)))
  (setq org-agenda-persistent-filter t)
  (setq org-agenda-diary-file (my-org//agenda-file "diary.org"))
  (setq org-agenda-dim-blocked-tasks nil)
  (setq org-agenda-compact-blocks t)
  (setq org-agenda-todo-ignore-with-date nil)
  (setq org-agenda-todo-ignore-deadlines nil)
  (setq org-agenda-todo-ignore-scheduled nil)
  (setq org-agenda-todo-ignore-timestamp nil)
  (setq org-agenda-skip-deadline-if-done t)
  (setq org-agenda-skip-scheduled-if-done t)
  (setq org-agenda-skip-timestamp-if-done t)
  (setq org-agenda-restriction-lock-highlight-subtree nil)
  (setq org-agenda-text-search-extra-files '(agenda-archives))
  (setq org-agenda-repeating-timestamp-show-all t)
  (setq org-agenda-show-all-dates t)
  (setq org-agenda-sorting-strategy
        '((agenda habit-down time-up effort-up category-keep)
          (todo category-up effort-up)
          (tags category-up effort-up)
          (search category-up)))
  (setq org-agenda-start-on-weekday 1)
  (setq org-agenda-time-grid '((daily today)
                               (0800 1000 1200 1400 1600 1800 2000)
                               "......" "----------------"))
  (setq org-agenda-tags-column -102)
  (setq org-agenda-sticky t)
  (setq org-agenda-tags-todo-honor-ignore-options t)
  (setq org-agenda-clock-consistency-checks
        '(:max-duration "4:00"
                        :min-duration 0
                        :max-gap 0
                        :gap-ok-around ("1:00")))
  (setq org-agenda-clockreport-parameter-plist
        '(:link t :maxlevel 5 :fileskip0 t :compact t :narrow 80))

  (setq org-agenda-custom-commands (my-org//agenda-commands))

  (add-hook 'org-agenda-mode-hook
            (lambda () (hl-line-mode 1))
            'append)

  (add-hook 'org-agenda-finalize-hook #'my-org/agenda-remove-empty-block-headers)
  (add-hook 'org-agenda-finalize-hook #'my-org/agenda-upcoming-show-dates)
  (advice-add 'org-agenda-filter-apply :after #'my-org/agenda-upcoming-show-dates)

  (require 'holidays)
  (setq holiday-austria-holidays
        '((holiday-fixed  1  1 "Neujahr")
          (holiday-fixed  1  6 "Heilige Drei Könige")
          (holiday-easter-etc 1 "Ostermontag")
          (holiday-fixed  5  1 "Staatsfeiertag")
          (holiday-easter-etc 39 "Christi Himmelfahrt")
          (holiday-easter-etc 50 "Pfingstmontag")
          (holiday-easter-etc 60 "Fronleichnam")
          (holiday-fixed  8 15 "Mariä Himmelfahrt")
          (holiday-fixed 10 26 "Nationalfeiertag")
          (holiday-fixed 11  1 "Allerheiligen")
          (holiday-fixed 12  8 "Maria Empfängnis")
          (holiday-fixed 12 24 "Heilig Abend")
          (holiday-fixed 12 25 "Weihnachten")
          (holiday-fixed 12 26 "Stefanitag")))
  (setq holiday-local-holidays holiday-austria-holidays)
  (setq calendar-holidays (append holiday-local-holidays holiday-other-holidays)))
