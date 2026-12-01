;;; packages.el --- my-gptel layer packages file for Spacemacs.  -*- lexical-binding: t -*-
;;
;; Copyright (c) 2012-2021 Sylvain Benner & Contributors
;;
;; Author: Sebastian Hahn <sebastian.hahn@gmail.com>
;; URL: https://github.com/syl20bnr/spacemacs
;;
;; This file is not part of GNU Emacs.
;;
;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Code:

(defconst my-gptel-packages
  '(gptel gptel-magit))

;; Fallback default. The prompt actually used is set via the layer's
;; `:variables' in .spacemacs: (my-gptel :variables my-gptel-commit-prompt ...)
(defconst my-gptel--default-commit-prompt
  "You are an expert programmer writing a commit message.
You went over every file diff that was changed in it.

First Determine the best label for the diffs.

Here are the [label]s you can choose from:
- feat: A commit of the type feat introduces a new feature to the codebase (a new feature for the user, not a new feature for build script)
- fix: A commit of the type fix patches a bug in your codebase (a bug fix for the user, not a fix to a build script)
- docs: Changes to the documentation
- style: Changes that do not affect the meaning of the code (white-space, formatting, missing semi-colons, etc.)
- refactor: A code change that neither fixes a bug nor adds a feature, eg. renaming a variable
- perf: A code change that improves performance
- test: Adding missing tests, correcting or refactoring existing tests
- chore: Updating libraries, copyrights or other repo setting, includes updating dependencies.
- build: Changes that affect the build system or external dependencies (example scopes: gulp, broccoli, npm)
- ci: Changes to our CI configuration files and scripts (example scopes: Travis, Circle, GitHub Actions)

Then summarize the commit into a single specific and cohesive theme.
Remember to write in only one line, no more than 50 characters.
Write your response using the imperative tense following the kernel git commit style guide.
Write a high level title.

Now write a commit message in the following template with no additional commentary or formatting:
[label]: [one line of summary]
")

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
  (defvar my-gptel-commit-prompt my-gptel--default-commit-prompt
    "Prompt used by gptel-magit to generate commit messages.
Override via the `:variables' of the my-gptel layer in .spacemacs.")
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

(defcustom my-gptel-diff-exclude-regexps '("\\.lock\\'")
  "Regexps for staged file paths to leave out of the commit-message diff.
Lockfiles carry no signal for a commit message but bloat the prompt
\(uv.lock alone can add thousands of lines)."
  :type '(repeat regexp)
  :group 'my-gptel)

(defcustom my-gptel-diff-max-chars 20000
  "Maximum number of diff characters sent to generate a commit message.
Longer diffs are truncated; a `--stat' summary of all files is always
sent first, so the model still sees the full scope of the change."
  :type 'integer
  :group 'my-gptel)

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
                    (message "gptel-magit failed: %s" (plist-get info :status)))))))
