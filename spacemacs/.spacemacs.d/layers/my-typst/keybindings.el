;;; keybindings.el --- my-typst layer keybindings file for Spacemacs.  -*- lexical-binding: t -*-

(spacemacs/declare-prefix-for-mode 'typst-ts-mode "mc" "compile")
(spacemacs/declare-prefix-for-mode 'typst-ts-mode "ms" "search")
(spacemacs/set-leader-keys-for-major-mode 'typst-ts-mode
  "cm" #'my-typst-compile-main
  "o"  #'typst-ts-mc-open-at-point
  "'"  #'typst-ts-edit-indirect
  "ss" #'typst-ts-mc-search-typst-symbol
  "sp" #'typst-ts-mc-search-package
  "P"  #'my-typst-pin-main
  "cc" #'typst-ts-compile
  "cp" #'my-typst-compile-and-preview
  "w"  #'my-typst-watch
  "p"  #'my-typst-preview
  "v"  #'my-typst-preview
  "ts" #'my-typst-toggle-script-display)
