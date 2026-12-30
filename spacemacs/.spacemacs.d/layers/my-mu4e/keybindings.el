;;; keybindings.el --- my-mu4e layer keybindings file for Spacemacs.  -*- lexical-binding: t -*-

(spacemacs/set-leader-keys "om" 'mu4e)

(spacemacs/set-leader-keys-for-major-mode 'mu4e-compose-mode
  "t" 'message-goto-to
  "m" 'message-goto-body
  "b" 'message-goto-bcc
  "c" 'message-goto-cc
  "u" 'message-goto-subject
  "d" 'message-kill-buffer
  "w" 'message-dont-send         ; saves as draft
  "x" 'message-send-and-exit
  "f" 'mml-attach-file
  "e" 'mml-secure-message-encrypt-pgpmime
  "s" 'mml-secure-message-sign-pgpmime
  "g" 'my-mu4e/insert-contacts-group)
