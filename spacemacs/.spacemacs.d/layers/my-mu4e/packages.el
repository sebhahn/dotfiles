;;; packages.el --- my-mu4e layer packages file for Spacemacs.  -*- lexical-binding: t -*-
;;
;; Copyright (c) 2012-2021 Sylvain Benner & Contributors
;;
;; Author: Sebastian Hahn <sebastian.hahn@gmail.com>
;; URL: https://github.com/syl20bnr/spacemacs
;;
;; This file is not part of GNU Emacs.
;;
;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Code:

(defconst my-mu4e-packages
  '((mu4e :location site)
    mu4e-alert
    (mml2015 :location built-in)
    org
    persp-mode
    window-purpose)
  )

(defun my-mu4e/init-mml2015 ()
  (use-package mml2015
    :defer t
    :config
    (setq mml2015-signers '("0E8EDF3B")
          mml2015-encrypt-to-self t)))

(defun my-mu4e/pre-init-org ()
  (if mu4e-org-link-support
      (with-eval-after-load 'org
        ;; This is a dirty hack due to mu(4e) 1.8.2 renaming mu4e-meta to
        ;; mu4e-config.  See also
        ;; https://github.com/djcb/mu/commit/cf0f72e4a48ac7029d7f6758b182d4bb559f8f49
        ;; and https://github.com/syl20bnr/spacemacs/issues/15618.  This code
        ;; used to simply read: (require 'mu4e-meta).  We now attempt to load
        ;; mu4e-config.  If this fails, load mu4e-meta.
        (when (or (require 'mu4e-config nil t)
                  (require 'mu4e-meta nil t))
          (if (version<= mu4e-mu-version "1.3.5")
              (require 'org-mu4e)
            (require 'mu4e-org))
          ;; We require mu4e due to an existing bug https://github.com/djcb/mu/issues/1829
          ;; Note that this bug prevents lazy-loading.
          (when (version<= mu4e-mu-version "1.4.15")
            (require 'mu4e)))))
  ;; NB: the old `mu4e-org-compose-support' branch bound "o" in
  ;; mu4e-compose-mode to `org-mu4e-compose-org-mode', which was removed from
  ;; mu4e in 1.12; mu4e-org.el no longer provides any compose-org function, so
  ;; the binding/autoload would error with "Cannot open load file: org-mu4e".
  )

(defun my-mu4e/post-init-window-purpose ()
  (let ((modes))
    (dolist (mode mu4e-list-modes)
      (push (cons mode 'mail) modes))
    (dolist (mode mu4e-view-modes)
      (push (cons mode 'mail-view) modes))
    (purpose-set-extension-configuration
     :mu4e-layer
     (purpose-conf :mode-purposes modes))))

(defun my-mu4e/post-init-persp-mode ()
  (spacemacs|define-custom-layout mu4e-spacemacs-layout-name
    :binding mu4e-spacemacs-layout-binding
    :body
    (progn
      (defun spacemacs-layouts/add-mu4e-buffer-to-persp ()
        (persp-add-buffer (current-buffer)
                          (persp-get-by-name
                           mu4e-spacemacs-layout-name)))
      (spacemacs/add-to-hooks 'spacemacs-layouts/add-mu4e-buffer-to-persp
                              '(mu4e-main-rendered-hook
                                mu4e-headers-mode-hook
                                mu4e-view-rendered-hook
                                mu4e-compose-mode-hook))
      (call-interactively 'mu4e)

      (define-advice mu4e--stop (:after nil kill-mu4e-layout-after-mu4e--stop)
        (when mu4e-spacemacs-kill-layout-on-exit
          (persp-kill mu4e-spacemacs-layout-name))))))

(defun my-mu4e/init-mu4e-alert ()
  (use-package mu4e-alert
    :defer t
    :init (with-eval-after-load 'mu4e
            (when mu4e-enable-notifications
              (mu4e-alert-enable-notifications))
            (when mu4e-enable-mode-line
              (mu4e-alert-enable-mode-line-display)))))

(defun my-mu4e/init-mu4e ()
  "Initialize my package"
  (use-package mu4e
    :commands (mu4e mu4e-compose-new)
    :init
    (global-set-key (kbd "C-x m") 'mu4e-compose-new)
    :config
    (setq mu4e-change-filenames-when-moving t)

    (setq send-mail-function 'my-mu4e/send-using-msmtp
          message-send-mail-function 'my-mu4e/send-using-msmtp)

    ;; setup main account
    (setq mu4e-sent-folder "/TU/Sent Items"
          mu4e-drafts-folder "/TU/Drafts")
    (setq message-signature-file "~/.signature"
          message-signature t)

    ;; save message to Sent Messages
    (setq mu4e-sent-messages-behavior 'sent)
    (setq mu4e-refile-folder
          (lambda (msg)
            (cond
             ((string-match "TU" (mu4e-message-field msg :maildir)) "/TU/Archive")
             ((mu4e-message-contact-field-matches msg :to "sebastian.hahn@geo.tuwien.ac.at") "/TU/Archive")
             (t  "/archive"))))

    (setq mu4e-trash-folder
          (lambda (msg)
            (cond
             ((string-match "TU" (mu4e-message-field msg :maildir)) "/TU/Deleted Items")
             (t  "/trash"))))

    ;; setup some handy shortcuts
    ;; you can quickly switch to your Inbox -- press ``ji''
    ;; then, when you want archive some messages, move them to
    ;; the 'All Mail' folder by pressing ``ma''.

    (setq mu4e-maildir-shortcuts
          '((:maildir "/TU/INBOX" :key ?x)
            (:maildir "/TU/Archive" :key ?a)
            (:maildir "/TU/Drafts" :key ?d)
            (:maildir "/TU/Sent Items" :key ?s)))

    ;; don't keep message buffers around
    (setq message-kill-buffer-on-exit t)
    (setq mu4e-use-fancy-chars t
          mu4e-headers-draft-mark     '("D" . " ")  ; draft
          mu4e-headers-new-mark       '("N" . " ")  ; new
          mu4e-headers-unread-mark    '("U" . " ")  ; unread
          mu4e-headers-personal-mark  '("p" . " ")   ; personal
          mu4e-headers-list-mark      '("l" . " ")  ; list
          mu4e-headers-seen-mark      '("S" . "")  ; seen
          mu4e-headers-attach-mark    '("A" . " ")  ; attach
          mu4e-headers-flagged-mark   '("F" . " ")  ; flagged
          mu4e-headers-replied-mark   '("R" . " ")  ; replied
          mu4e-headers-passed-mark    '("P" . " ")  ; passed
          mu4e-headers-encrypted-mark '("x" . " ")  ; encrypted
          mu4e-headers-trashed-mark   '("T" . " ")  ; trash
          mu4e-headers-signed-mark    '("s" . " ")) ; signed

    (add-to-list 'mu4e-view-actions
                 '("View in browser" . my-mu4e/view-in-browser) t)

    (setq mu4e-get-mail-command "mbsync tu")

    ;; update every 10 minutes
    (setq mu4e-update-interval (* 10 60))
    (setq mu4e-index-update-in-background t)

    (setq mu4e-attachment-dir "~/Downloads")

    ;; enable snippets in messages
    (add-hook 'mu4e-compose-mode-hook 'spacemacs/load-yasnippet)
    (add-hook 'mu4e-compose-mode-hook
              (lambda ()
                (local-set-key (kbd "<C-tab>") 'yas-expand)
                (setq-local show-trailing-whitespace nil)))
    (add-hook 'mu4e-view-rendered-hook 'visual-line-mode)

    ;; set fields to show in headers view
    (setq mu4e-headers-fields '((:human-date . 12)
                                (:flags . 6)
                                (:from-or-to . 22)
                                (:subject)))

    (setq mu4e-headers-date-format "%Y-%m-%d")

    (setq message-citation-line-format "\n\nOn %a, %d %b %Y at %R, %f wrote:\n"
          message-citation-line-function 'message-insert-formatted-citation-line)

    (setq mu4e-hide-index-messages t)
    (setq mu4e-modeline-all-read '("R:" . "\U000f01f0 "))

    ;; add new bookmarks

    (add-to-list 'mu4e-bookmarks '(:name "Flagged messages" :query "flag:flagged" :key ?f))
    (add-to-list 'mu4e-bookmarks '(:name "Big messages" :query "size:5M..500M" :key ?b))
    (add-to-list 'mu4e-bookmarks '(:name "Today's send messages" :query "date:today..now AND from:sebastian.hahn@geo.tuwien.ac.at" :key ?s))

    (add-to-list 'mu4e-marks
                 '(gtag
                   :char       "g"
                   :prompt     "gtag"
                   :ask-target (lambda () (read-string "tag: "))
                   :action     (lambda (docid msg target)
                                 (mu4e-action-retag-message msg (concat "+" target)))))

    (add-to-list 'mu4e-marks
                 '(rtag
                   :char       "r"
                   :prompt     "rtag"
                   :ask-target (lambda () (read-string "remove tag: "))
                   :action     (lambda (docid msg target)
                                 (mu4e-action-retag-message msg (concat "-" target)))))

    (define-key mu4e-headers-mode-map (kbd "g") 'my-mu4e/mark-for-gtag)
    (define-key mu4e-headers-mode-map (kbd "e") 'my-mu4e/mark-for-rtag)

    (require 'org)
    (require 'org-contacts)

    (setq mu4e-org-contacts-file (my-org//agenda-file "contacts.org"))
    (add-to-list 'mu4e-headers-actions
                 '("org-contact-add" . mu4e-action-add-org-contact) t)
    (add-to-list 'mu4e-view-actions
                 '("org-contact-add" . mu4e-action-add-org-contact) t)

    ;; Run LAST on `mu4e-compose-mode-hook' (add-hook's 4th arg is DEPTH, not
    ;; APPEND, and a 5th non-nil arg would make it buffer-local, so depth 90
    ;; alone gives "append, run last", globally).  org-contacts installs
    ;; `org-contacts-message-complete-function' on both `message-mode-hook' and
    ;; its own `mu4e-compose-mode-hook' entry, and mu4e adds its own exclusive
    ;; completion in the mode body.  Running after all of them lets us strip both
    ;; and install the org-only function; otherwise org-contacts' exclusive
    ;; function wins and our plain-list table is never consulted.
    (add-hook 'mu4e-compose-mode-hook
              (lambda ()
                (setq-local completion-styles
                            (remove 'substring completion-styles))
                (remove-hook 'completion-at-point-functions
                             #'mu4e--compose-complete-contact-field t)
                (remove-hook 'completion-at-point-functions
                             #'org-contacts-message-complete-function t)
                (add-hook 'completion-at-point-functions
                          #'my-mu4e//complete-contact-field -10 t)
                (setq-local message-tab-body-function
                            #'my-mu4e//tab-without-completion))
              90)

    ;; from http://www.djcbsoftware.nl/code/mu/mu4e/Attaching-files-with-dired.html
    (require 'gnus-dired)
    ;; gnus-dired's built-in `gnus-dired-mail-buffers' only special-cases
    ;; `message-user-agent' and `gnus-user-agent'; for `mu4e-user-agent' it falls
    ;; back to plain `mail-mode' buffers and would miss mu4e-compose buffers
    ;; (which derive from message-mode).  Advise it instead of redefining it, so
    ;; gnus-dired's own logic still applies to the other modes.
    (with-eval-after-load 'gnus-dired
      (advice-add 'gnus-dired-mail-buffers :around
                  (lambda (orig)
                    (if (eq gnus-dired-mail-mode 'mu4e-user-agent)
                        (progn (require 'message) (message-buffers))
                      (funcall orig)))))

    (setq gnus-dired-mail-mode 'mu4e-user-agent)
    (add-hook 'dired-mode-hook 'turn-on-gnus-dired-mode)

    ;; set mu4e as default
    (setq mail-user-agent 'mu4e-user-agent)

    ;; spacemacs stuff
    (evilified-state-evilify-map mu4e-main-mode-map
      :mode mu4e-main-mode
      :bindings
      (kbd "j") 'mu4e-search-maildir
      (kbd "C-j") 'next-line
      (kbd "C-k") 'previous-line)

    (evilified-state-evilify-map mu4e-headers-mode-map
      :mode mu4e-headers-mode
      :bindings
      (kbd "C-j") 'mu4e-headers-next
      (kbd "C-k") 'mu4e-headers-prev
      (kbd "J") 'my-mu4e/mark-thread-read)

    (evilified-state-evilify-map mu4e-view-mode-map
      :mode mu4e-view-mode
      :bindings
      (kbd "J") 'my-mu4e/mark-thread-read
      (kbd "gu") 'mu4e-view-go-to-url
      (kbd "RET") 'my-mu4e/view-ret
      (kbd "x") 'mu4e-mark-execute-all
      (kbd "C-j") 'mu4e-headers-next
      (kbd "C-k") 'mu4e-headers-prev)

    (with-eval-after-load "mm-decode"
      (add-to-list 'mm-discouraged-alternatives "text/html")
      (add-to-list 'mm-discouraged-alternatives "text/richtext"))

    (setq shr-color-visible-luminance-min 80)

    (setq gnus-unbuttonized-mime-types nil)

    (setq mu4e-search-include-related nil)

    (setq mu4e-read-option-use-builtin nil
          mu4e-completing-read-function 'completing-read
          mu4e-compose-complete-only-personal t
          mu4e-compose-complete-only-after "2024-01-01")
    )
  )
