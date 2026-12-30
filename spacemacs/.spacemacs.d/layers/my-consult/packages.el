;;; packages.el --- my-consult layer packages file for Spacemacs.  -*- lexical-binding: t -*-

;;; Code:

(defconst my-consult-packages
  '(consult-company
    consult-notes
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

(defun my-consult/init-consult-company()
  (use-package consult-company
    :ensure t
    :defer t
    :config
    (define-key company-mode-map [remap completion-at-point] #'consult-company)))

(defun my-consult/init-consult-notes ()
  (use-package consult-notes
    :after org-roam
    :config
    (consult-notes-org-roam-mode 1)
    (spacemacs/set-leader-keys "on" #'consult-notes)))

(defun my-consult/init-consult-org-roam()
  (use-package consult-org-roam
    :ensure t
    :after org-roam
    :custom
    (consult-org-roam-grep-func #'consult-ripgrep)
    :config
    (consult-org-roam-mode 1)
    (spacemacs/set-leader-keys
      "orF" 'consult-org-roam-file-find
      "orb" 'consult-org-roam-backlinks
      "or/" 'consult-org-roam-search)
    (spacemacs/set-leader-keys-for-major-mode 'org-mode
      "rF" 'consult-org-roam-file-find
      "rB" 'consult-org-roam-backlinks
      "r/" 'consult-org-roam-search)))
