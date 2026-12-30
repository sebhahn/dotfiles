;;; funcs.el --- my-gptel layer functions file for Spacemacs.  -*- lexical-binding: t -*-

(defun my-gptel//datalab-backend (name &rest params)
  "Register the datalab Open WebUI endpoint as NAME, with extra PARAMS."
  (apply #'gptel-make-openai name
         :host "aqueduct.ai.datalab.tuwien.ac.at"
         :endpoint "/v1/chat/completions"
         :stream t
         :models '(deepseek-v4-vision-exp-284b coding)
         :key (lambda ()
                (or (auth-source-pick-first-password :host "datalab")
                    (user-error "No auth-source entry for host \"datalab\"")))
         params))

(defun my-gptel//geoforge-backend (name &rest params)
  "Register the geoforge Open WebUI endpoint as NAME, with extra PARAMS."
  (apply #'gptel-make-openai name
         :host "forge.geo.tuwien.ac.at"
         :endpoint "/api/v1/chat/completions"
         :stream t
         :models '(inkling)
         :key (lambda ()
                (or (auth-source-pick-first-password :host "geoforge")
                    (user-error "No auth-source entry for host \"geoforge\"")))
         params))

(defun my-gptel//anthropic-backend ()
  "Register the Anthropic API as a gptel backend, keyed from auth-source.
Models are left to gptel's own maintained list."
  (gptel-make-anthropic "anthropic"
    :stream t
    :key (lambda ()
           (or (auth-source-pick-first-password :host "anthropic")
               (user-error "No auth-source entry for host \"anthropic\"")))))

(defun my-gptel//goto-prompt-after-response (_beg _end)
  "Move point to the fresh prompt line after a response is inserted.
gptel inserts responses at a marker inside `save-excursion', so point
normally stays put -- right for `gptel-send' on a region in code or a
commit message, but not for a chat buffer.  Hence the `gptel-mode'
guard.  Assumes the conversation is at the end of the buffer, which is
the case unless you sent from a point above earlier turns."
  (when (bound-and-true-p gptel-mode)
    (goto-char (point-max))))

(defun my-gptel//staged-diff ()
  "Return the staged diff minus files matching `my-gptel-diff-exclude-regexps'.
Filters the staged file list and diffs only the rest, since magit's
`--literal-pathspecs' rules out `:(exclude)' pathspec magic.  The diff
is prefixed with a `--stat' summary and capped at
`my-gptel-diff-max-chars'."
  (let ((files (seq-remove
                (lambda (f)
                  (seq-some (lambda (re) (string-match-p re f))
                            my-gptel-diff-exclude-regexps))
                (magit-git-items "diff" "--cached" "--name-only" "-z"))))
    (if (null files)
        ""
      (let ((stat (apply #'magit-git-output "diff" "--cached" "--stat" "--" files))
            (diff (apply #'magit-git-output "diff" "--cached" "--" files)))
        (concat stat "\n\n"
                (if (> (length diff) my-gptel-diff-max-chars)
                    (concat (substring diff 0 my-gptel-diff-max-chars)
                            "\n[diff truncated]")
                  diff))))))

(defun my-gptel//generate-commit-message (callback)
  "Replacement for `gptel-magit--generate' that drops excluded files.
With nothing (or only lockfiles) staged, gptel-magit would send a blank
prompt, get a 400 from the gateway, then crash on the nil response.
Fail with a clear message instead, and don't format a failed response."
  (let ((diff (my-gptel//staged-diff)))
    (when (string-empty-p diff)
      (user-error "No staged changes to summarize - stage files first (magit: s)"))
    (gptel-magit--request diff
      :system gptel-magit-commit-prompt
      :context nil
      :callback (lambda (response info)
                  (if (stringp response)
                      (funcall callback (gptel-magit--format-commit-message response))
                    (message "gptel-magit failed: %s"
                             (or (plist-get info :error)
                                 (format "no text in the response (%s, stop reason: %s%s)"
                                         (plist-get info :status)
                                         (plist-get info :stop-reason)
                                         (if (plist-get info :reasoning)
                                             ", only reasoning" "")))))))))
