;;; packages.el --- my-gptel layer packages file for Spacemacs.  -*- lexical-binding: t -*-

;;; Code:

(defconst my-gptel-packages
  '(gptel gptel-magit))

(defun my-gptel/post-init-gptel ()
  (with-eval-after-load 'gptel
    (my-gptel//anthropic-backend)
    (my-gptel//datalab-backend "datalab")
    (add-hook 'gptel-post-response-functions
              #'my-gptel//goto-prompt-after-response)
    (setq gptel-include-reasoning nil
          gptel-backend (my-gptel//geoforge-backend "geoforge")
          gptel-model 'inkling)))

(defun my-gptel/init-gptel-magit ()
  (use-package gptel-magit
    :after magit
    :config
    (setq gptel-magit-commit-prompt my-gptel-commit-prompt)
    (setq gptel-magit-backend
          (my-gptel//geoforge-backend "geoforge-nothink"
                                      :request-params '(:reasoning_effort "none")))
    (advice-add 'gptel-magit--generate :override
                #'my-gptel//generate-commit-message)
    (gptel-magit-install)))
