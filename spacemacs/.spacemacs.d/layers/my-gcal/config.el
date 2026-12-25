;;; config.el --- my-gcal layer configuration file for Spacemacs.  -*- lexical-binding: t -*-

(defvar my/gcal-url-file "~/.config/gcal/url"
  "File with one calendar per line.")

(defvar my/gcal-org-file "~/ownCloud/org/roam/areas/agenda/gcal.org"
  "Generated org file with the appointments.")

(defvar my/gcal-sync-interval (* 15 60)
  "Seconds between two syncs.")
