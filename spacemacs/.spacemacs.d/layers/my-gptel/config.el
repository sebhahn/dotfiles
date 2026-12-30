;;; config.el --- my-gptel layer configuration file for Spacemacs.  -*- lexical-binding: t -*-

(defvar my-gptel-commit-prompt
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
"
  "Prompt used by gptel-magit to generate commit messages.")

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
