;;; config.el --- my-typst layer configuration file for Spacemacs.  -*- lexical-binding: t -*-

;; Pin tinymist to the project's main file, so included files see the
;; bibliography and bindings of the root document. Set per project in
;; .dir-locals.el: ((typst-ts-mode . ((my-typst-main-file . "main.typ"))))
;; (projectResolution "lockDatabase" does not work: lsp-mode's config push
;; after startup makes tinymist drop it.)
(defvar-local my-typst-main-file nil
  "Main Typst file, relative to the .dir-locals.el that sets it.")
(put 'my-typst-main-file 'safe-local-variable #'stringp)
