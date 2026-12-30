;;; packages.el --- my-editor layer packages file for Spacemacs.  -*- lexical-binding: t -*-

;;; Commentary:

;; General editing tweaks: evil motions, snippets, vterm, compilation and imenu.

;;; Code:

(defconst my-editor-packages
  '(evil
    vterm
    yasnippet))

(defun my-editor/post-init-evil ()
  ;; Make evil-mode up/down operate in screen lines instead of logical lines
  (define-key evil-normal-state-map "j" 'evil-next-visual-line)
  (define-key evil-normal-state-map "k" 'evil-previous-visual-line)

  ;; Also in visual mode
  (define-key evil-visual-state-map "j" 'evil-next-visual-line)
  (define-key evil-visual-state-map "k" 'evil-previous-visual-line)

  (advice-add 'evil-goto-line :after (lambda (&rest _) (recenter))))

(defun my-editor/post-init-vterm ()
  (with-eval-after-load 'vterm
    (advice-add 'vterm-send-return :override #'my-editor/vterm-send-return-cr)))

(defun my-editor/post-init-yasnippet ()
  (define-key yas-minor-mode-map (kbd "<C-tab>") 'yas-expand)

  ;; enable fundamental-mode snippets for all modes
  (add-hook 'yas-minor-mode-hook
            (lambda () (yas-activate-extra-mode 'fundamental-mode)))

  (when (file-directory-p "~/Nextcloud/resources/emacs/snippets")
    (add-to-list 'yas-snippet-dirs "~/Nextcloud/resources/emacs/snippets")))
