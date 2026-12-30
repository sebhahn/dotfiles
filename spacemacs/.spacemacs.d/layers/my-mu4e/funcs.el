;;; funcs.el --- my-mu4e layer functions file for Spacemacs.  -*- lexical-binding: t -*-

;; ---------------------------------------------------------------------------
;; Fix replies to messages whose From/To/Cc/Reply-To display name is an
;; UNQUOTED string containing a comma (technically invalid per RFC 5322, e.g.
;; GitHub sending  `From: Mikolka-Flöry, Sebastian <seb@example.com>`).
;;
;; Emacs' message-reply (message.el) treats that comma as a recipient
;; separator and mangles the reply into e.g.  To: "Mikolka-Flöry" and
;; Cc: "Sebastian <...>, me@...".  Quoting the display name fixes it.
;; ---------------------------------------------------------------------------

(defun my-mu4e/fix-comma-name (addr)
  "Quote an unquoted display name that contains a comma in ADDR.
Leaves already-quoted names and comma-free names untouched."
  (let ((trimmed (string-trim addr))
        (addr-beg (string-match "<[^>]*>" addr)))
    (if (and addr-beg
             (> addr-beg 0)
             (not (eq ?\" (aref trimmed 0)))
             (string-match-p "," (substring addr 0 addr-beg)))
        (format "\"%s\" %s"
                (string-trim (substring addr 0 addr-beg))
                (string-trim (substring addr addr-beg)))
      addr)))

(defun my-mu4e/fix-reply-headers-in-place ()
  "Quote, in place, unquoted comma-containing display names in header lines.
Processes the From, Reply-To, To and Cc fields of the current buffer."
  (save-excursion
    (goto-char (point-min))
    (let ((end (save-excursion (re-search-forward "^$" nil t) (point))))
      (goto-char (point-min))
      (while (and (< (point) end)
                  (re-search-forward "^\\(From\\|Reply-To\\|To\\|Cc\\):[ \t]*" end t))
        (let ((mend (match-end 0))
              (eol (line-end-position)))
          (when (< mend eol)
            (let* ((val (string-trim (buffer-substring-no-properties mend eol)))
                   (new (my-mu4e/fix-comma-name val)))
              (when (not (string-equal new val))
                (delete-region mend eol)
                (insert " " new))))
          (goto-char (line-beginning-position 2)))))))

(defun my-mu4e/fix-message-reply-from (&rest _args)
  "Quote unquoted comma-containing display names before composing a reply."
  (my-mu4e/fix-reply-headers-in-place))

;; mu4e composes replies in a hidden draft buffer holding the decoded parent
;; message, so normalizing its headers pre-reply is safe/clean.
(advice-add 'message-reply :before #'my-mu4e/fix-message-reply-from)

;; ---------------------------------------------------------------------------
;; In `mu4e-view-mode', RET was bound to `browse-url-at-point', which replaces
;; the default `mu4e-scroll-up' and errors ("No URL at point") whenever the
;; cursor is not on a link.  Keep RET purely as a link-follow key: if there is
;; no URL under point, just say so instead of erroring (or scrolling).
;; ---------------------------------------------------------------------------

(defun my-mu4e/view-ret ()
  "Open the URL at point.
If there is no URL under the cursor, do nothing but report it via a
message instead of erroring."
  (interactive)
  (if (thing-at-point 'url)
      (browse-url-at-point)
    (mu4e-message "No URL at point")))

(defun my-mu4e/send-using-msmtp ()
  "Send the current message via msmtp asynchronously."
  (interactive)
  (let* ((to        (message-field-value "To"))
         (buf-content (replace-regexp-in-string
                       (concat "^" (regexp-quote mail-header-separator) "\n")
                       "\n"
                       (buffer-substring-no-properties
                        (point-min) (point-max)))))
    (message "Sending via msmtp to %s..." to)
    (async-start
     `(lambda ()
        (with-temp-buffer
          (insert ,buf-content)
          (set-buffer-multibyte nil)
          (let ((errbuf (generate-new-buffer " *msmtp-errors*")))
            (unwind-protect
                (let ((exit (call-process-region
                             (point-min) (point-max)
                             "/usr/bin/msmtp"
                             nil errbuf nil
                             "-t")))
                  (unless (eq exit 0)
                    (error "msmtp failed: %s"
                           (string-trim (with-current-buffer errbuf
                                          (buffer-string))))))
              (kill-buffer errbuf)))))
     `(lambda (&optional _ignore)
        (message "Sending via msmtp to %s...done" ,to)))))

(defun my-mu4e/view-in-browser (msg)
  "View the body of the message in a web browser."
  (interactive)
  (let ((html (mu4e-msg-field (mu4e-message-at-point t) :body-html))
        (tmpfile (make-temp-file "mu4e-" nil ".html")))
    (unless html
      (delete-file tmpfile)
      (error "No html part for this message"))
    (with-temp-file tmpfile
      (insert
       "<html>"
       "<head><meta http-equiv=\"content-type\""
       "content=\"text/html;charset=UTF-8\">"
       html))
    (browse-url (concat "file://" tmpfile))
    ;; Remove the temp file once the browser has had a chance to load it.
    (run-at-time 5 nil
                 (lambda (f) (ignore-errors (delete-file f)))
                 tmpfile)))

;; `mu4e~headers-defun-mark-for' is a private mu4e macro; define the two
;; commands directly via the public `mu4e-headers-mark-and-next' instead of
;; depending on mu4e internals.
(defun my-mu4e/mark-for-gtag ()
  (interactive)
  (mu4e-headers-mark-and-next 'gtag))

(defun my-mu4e/mark-for-rtag ()
  (interactive)
  (mu4e-headers-mark-and-next 'rtag))

(defun my-mu4e/mark-thread-read ()
  "Mark the thread at point as read."
  (interactive)
  (mu4e-headers-mark-thread nil '(read)))

;; mu4e and org-contacts both install an *exclusive* capf, so whichever
;; comes first wins outright and the other is never consulted.  Complete from
;; org-contacts only: it always carries a display name, so a bare-email
;; insertion is impossible, and it is a single hand-maintained source.
;;
;; org-contacts' own table is a *function* that pre-filters on the string it
;; was handed and then returns that list as-is, ignoring
;; `completion-regexp-list'.  Styles that narrow through that variable --
;; orderless, which compleseus uses -- therefore never filter it.  Hand over
;; a plain list instead, which the completion machinery filters itself.
(defun my-mu4e//display-name (addr)
  "Extract the display name from ADDR, a \"Name <email>\" or \"email\" string."
  (let* ((email-pos (string-match "<[^>]*>\\'" addr))
         (name (if email-pos (string-trim (substring addr 0 email-pos)) addr)))
    (if (and (> (length name) 1)
             (eq ?\" (aref name 0))
             (eq ?\" (aref name (1- (length name)))))
        (substring name 1 (1- (length name)))
      name)))

(defun my-mu4e//contacts-addresses ()
  "Return all `org-contacts' addresses as plain \"Name <email>\" strings.

Excludes group contacts (names starting with `g:'), since those are
meant to be inserted by `my-mu4e/insert-contacts-group' rather than
addressed individually (a group such as `g:scat' lists several emails, so
it would otherwise pollute completion)."
  (let ((completion-regexp-list nil))
    (seq-remove
     (lambda (a) (string-prefix-p "g:" (my-mu4e//display-name a)))
     (mapcar #'substring-no-properties
             ;; the empty prefix matches everything; reuses org-contacts'
             ;; ignore-property/link handling instead of re-deriving it.
             (all-completions "" (org-contacts-complete-name ""))))))

(defun my-mu4e//contact-field-p ()
  "Return non-nil if point is in a contact header field.
Uses the public `mail-abbrev-in-expansion-header-p'."
  (let ((mail-abbrev-mode-regexp
         "^\\(To\\|B?Cc\\|Reply-To\\|From\\|Sender\\):")
        (mail-header-separator mu4e--header-separator))
    (mail-abbrev-in-expansion-header-p)))

(defun my-mu4e//complete-contact-field ()
  "Complete addresses from `org-contacts' only, in contact header fields.
Hands over a plain list so orderless can filter it (org-contacts' own
collection function ignores `completion-regexp-list')."
  (when (my-mu4e//contact-field-p)
    (let ((end (point)))
      (save-excursion
        (re-search-backward "\\(\\`\\|[\n:,]\\)[ \t]*")
        (goto-char (match-end 0))
        (list (point) end (my-mu4e//contacts-addresses))))))

(defun my-mu4e//tab-without-completion ()
  "Run by `message-tab' when there is nothing to complete.
Only report it in contact header fields, indent as usual elsewhere."
  (if (my-mu4e//contact-field-p)
      (message "No matching contact")
    (indent-for-tab-command)))

(defun my-mu4e/insert-contacts-group ()
  "Prompt for an org-contacts group (g:-prefixed heading) and insert its addresses."
  (interactive)
  (let* ((all (org-contacts-db))
         (groups (cl-remove-if-not
                  (lambda (c) (string-prefix-p "g:" (car c)))
                  all))
         (name (completing-read "Group: " (mapcar #'car groups)))
         (entry (assoc name groups))
         ;; org-contacts-db entries are (name email props); the email property
         ;; list is the 3rd element.  Guarded against entry/layout changes so
         ;; a missing group doesn't error.
         (props (and entry (nth 2 entry)))
         (emails (and props
                      (cdr (assoc-string org-contacts-email-property props)))))
    (when emails (insert emails))))
