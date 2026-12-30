;;; packages.el --- my-org-roam layer packages file for Spacemacs.  -*- lexical-binding: t -*-

;;; Code:

(defconst my-org-roam-packages
  '(org-roam
    org-roam-bibtex
    (biblio :location elpa)
    citar
    citar-embark
    citar-org-roam))

(defun my-org-roam/init-org-roam ()
  ;; not autoloaded by the package
  (autoload 'org-roam-dailies-goto-next-note "org-roam-dailies" nil t)
  (autoload 'org-roam-dailies-goto-previous-note "org-roam-dailies" nil t)
  (use-package org-roam
    :after (org)
    :custom
    (org-roam-directory my-org-directory)
    (org-roam-dailies-directory (concat my-org-directory "areas/daily/"))
    :config
    (spacemacs|hide-lighter org-roam-mode)
    (when org-enable-roam-protocol
      (require 'org-roam-protocol))

    (setq org-roam-mode-sections
          (list #'org-roam-backlinks-section
                #'org-roam-reflinks-section))

    (setq org-roam-completion-everywhere t)
    (setq org-roam-file-extensions '("org"))
    (setq org-roam-db-node-include-function
          (lambda () (not (member "ATTACH" (org-get-tags)))))

    (setq org-roam-capture-templates
          `(("d" "default" plain "%?"
             :if-new (file+head "${slug}.org" "#+title: ${title}\n")
             :unnarrowed t)
            ("n" "literature note" plain "%?"
             :target
             (file+head ,(concat my-org-roam-notes-directory "${citar-citekey}.org") "#+title: ${title}\n\n")
             :unnarrowed t)))
    (when (file-directory-p org-roam-directory)
      (run-with-idle-timer 3 nil #'org-roam-db-autosync-mode))))

(defun my-org-roam/init-org-roam-bibtex ()
  (use-package org-roam-bibtex
    :after org-roam
    :bind (:map org-mode-map
                (("C-c n a" . orb-note-actions)))
    :config
    (org-roam-bibtex-mode 1)
    (setq orb-insert-link-description "citation")))

(defun my-org-roam/init-citar ()
  (use-package citar
    :after org
    :commands (citar-insert-edit citar-create-note)
    :custom
    (org-cite-global-bibliography (list my-org-roam-bibliography))
    (org-cite-insert-processor 'citar)
    (org-cite-follow-processor 'citar)
    (org-cite-activate-processor 'citar)
    (citar-bibliography org-cite-global-bibliography)
    (citar-notes-paths (list my-org-roam-notes-directory))
    (citar-library-paths '("~/ownCloud/areas/research/publications/"))
    (citar-file-note-extensions '("org"))
    (citar-at-point-function 'embark-act)
    (citar-indicators (list citar-indicator-files
                            citar-indicator-notes))
    ;; optional: org-cite-insert is also bound to C-c C-x C-@
    :bind
    (:map org-mode-map
          :package org ("C-c b" . #'org-cite-insert))
    :hook
    (LaTeX-mode . citar-capf-setup)
    (org-mode . citar-capf-setup)
    :config
    (add-to-list 'citar-file-open-functions '("pdf" . (lambda (fpath) (start-process "zathura" "*zathura*" "/usr/bin/zathura" fpath))))))

(defun my-org-roam/init-citar-embark ()
  (use-package citar-embark
    :after citar embark
    :no-require
    :config (citar-embark-mode)))

(defun my-org-roam/init-citar-org-roam ()
  ;; not autoloaded by the package, and :after delays the use-package form
  (autoload 'citar-org-roam-cited "citar-org-roam" nil t)
  (autoload 'citar-org-roam-ref-add "citar-org-roam" nil t)
  (use-package citar-org-roam
    :after (citar org-roam)
    :config (citar-org-roam-mode)
    :custom
    (citar-org-roam-note-title-template "${title}")
    (citar-org-roam-capture-template-key "n")))
