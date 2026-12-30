;;; keybindings.el --- my-pi layer keybindings file for Spacemacs. -*- lexical-binding: t; -*-

;;; Code:

;; `$' is Spacemacs' "AI" prefix (used by the llm-client, openai and
;; claude-code layers).  pi fits under it as `SPC $ p'.
(spacemacs/declare-prefix "$" "AI")
(spacemacs/declare-prefix "$p" "pi")

(spacemacs/set-leader-keys
  "$pj" 'pi-start                     ; start a new pi RPC session
  "$ps" 'pi-send-prompt               ; send a prompt
  "$pa" 'pi-abort                     ; abort current run
  "$pn" 'pi-new-session               ; start a fresh pi session
  "$pc" 'pi-compact                   ; compact context
  "$pm" 'pi-select-model              ; pick the active model
  "$pM" 'pi-cycle-model               ; cycle active model
  "$pt" 'pi-set-thinking-level        ; pick the thinking level
  "$pT" 'pi-toggle-thinking           ; show/hide thinking text
  "$pp" 'pi-bash                      ; run a bash command through pi
  "$pg" 'pi-refresh                   ; refresh session state
  "$pb" 'pi-switch-to-buffer          ; switch between pi sessions
  "$pq" 'pi-quit                      ; quit current pi session
  "$pr" 'pi-resume-session            ; resume a saved session
  "$pf" 'pi-fork-session              ; fork from an earlier prompt
  "$pR" 'pi-rename-session            ; name the session
  "$pe" 'pi-export-html               ; export session to HTML
  "$px" 'pi-insert-region             ; put region into the pi prompt
  "$pX" 'pi-insert-file               ; put a file reference into the prompt
  "$pi" 'pi-attach-image              ; attach an image to the next prompt
)

;; Major-mode bindings inside a pi session buffer (`,' in normal state).
(spacemacs/set-leader-keys-for-major-mode 'pi-mode
  "," 'pi-send                        ; send the bottom prompt
  "a" 'pi-abort
  "n" 'pi-new-session
  "c" 'pi-compact
  "m" 'pi-select-model
  "M" 'pi-cycle-model
  "t" 'pi-set-thinking-level
  "T" 'pi-toggle-thinking
  "p" 'pi-bash
  "g" 'pi-refresh
  "b" 'pi-switch-to-buffer
  "q" 'pi-quit
  "F" 'pi-send-follow-up              ; queue prompt until pi finishes
  "r" 'pi-resume-session
  "f" 'pi-fork-session
  "R" 'pi-rename-session
  "e" 'pi-export-html
  "X" 'pi-insert-file
  "i" 'pi-attach-image)

;;; keybindings.el ends here
