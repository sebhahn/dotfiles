;;; packages.el --- my-modeline layer packages file for Spacemacs.  -*- lexical-binding: t -*-

;;; Code:

(defconst my-modeline-packages
  '(doom-modeline))

(defun my-modeline/post-init-doom-modeline ()
  (setq doom-modeline-bar-width 3
        doom-modeline-height 25
        doom-modeline-major-mode-icon t
        doom-modeline-buffer-file-name-style 'auto
        doom-modeline-buffer-state-icon t
        doom-modeline-minor-modes nil
        doom-modeline-enable-word-count t
        doom-modeline-modal-icon t
        doom-modeline-github nil
        doom-modeline-gnus nil
        doom-modeline-irc nil
        doom-modeline-lsp t
        doom-modeline-indent-info nil
        doom-modeline-check 'full)

  (setq doom-modeline-env-version nil)

  ;; fancy git icon
  (advice-add 'vc-mode-line :after
              (lambda (&rest _)
                (when (stringp vc-mode)
                  (let ((gitlogo (replace-regexp-in-string "^ Git." " Ⱶ " vc-mode)))
                    (setq vc-mode gitlogo)))))

  ;; SPC t m o: reduce the modeline to the time only, toggle again to restore.
  ;; Own segment (no icon, no load average), rendered via
  ;; `format-time-string' so it does not depend on `display-time-string'.
  (doom-modeline-def-segment my-time-only
    "Time-only modeline segment, e.g. 10:45 PM."
    (when (doom-modeline--segment-visible 'my-time-only)
      (propertize (format-time-string "%I:%M %p")
                  'face (doom-modeline-face 'doom-modeline-time))))
  ;; keep it visible in inactive windows (it is a break clock after all)
  (add-to-list 'doom-modeline-always-visible-segments 'my-time-only)
  ;; the " " on the left is required: with an empty left side the format
  ;; list starts with nil and `format-mode-line' drops the right-align
  ;; padding doom-modeline inserts, so the time would render on the left;
  ;; the trailing spaces on the right are the margin to the window edge
  (doom-modeline-def-modeline 'time-only
    '(" ")
    '(my-time-only "  ")))
