;;; packages.el --- my-consult layer packages file for Spacemacs.  -*- lexical-binding: t -*-

;;; Code:

(defconst my-consult-packages
  '(consult-notes
    consult-org-roam
    consult-dir
    embark
    vertico))

(defun my-consult/post-init-vertico ()
  (with-eval-after-load 'vertico
    (setq vertico-sort-function #'vertico-sort-history-alpha)
    (require 'vertico-multiform)
    (vertico-multiform-mode)
    (setq vertico-multiform-categories
          '((file (vertico-sort-function . vertico-sort-alpha))))))

(defun my-consult/init-consult-dir ()
  (use-package consult-dir
    :ensure t
    :bind (:map vertico-map
           ("C-x C-d" . consult-dir)
           ("C-x C-j" . consult-dir-jump-file)))
  )

(defun my-consult/post-init-embark ()
  (global-set-key (kbd "C-.") 'embark-act)
  (spacemacs/set-leader-keys "oe" 'embark-act))

(defun my-consult/init-consult-notes ()
  (use-package consult-notes
    :defer t
    :config
    (consult-notes-org-roam-mode 1)))

(defun my-consult/init-consult-org-roam()
  (use-package consult-org-roam
    :ensure t
    :after org-roam
    :custom
    (consult-org-roam-grep-func #'consult-ripgrep)
    :config
    (consult-org-roam-mode 1)))
