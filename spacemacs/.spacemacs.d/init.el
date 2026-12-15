;; -*- mode: emacs-lisp; lexical-binding: t -*-
;; This file is loaded by Spacemacs at startup.
;; It must be stored in your home directory.

(defun dotspacemacs/layers ()
  "Layer configuration:
This function should only modify configuration layer settings."
  (setq-default
   ;; Base distribution to use. This is a layer contained in the directory
   ;; `+distribution'. For now available distributions are `spacemacs-base'
   ;; or `spacemacs'. (default 'spacemacs)
   dotspacemacs-distribution 'spacemacs

   ;; Lazy installation of layers (i.e. layers are installed only when a file
   ;; with a supported type is opened). Possible values are `all', `unused'
   ;; and `nil'. `unused' will lazy install only unused layers (i.e. layers
   ;; not listed in variable `dotspacemacs-configuration-layers'), `all' will
   ;; lazy install any layer that support lazy installation even the layers
   ;; listed in `dotspacemacs-configuration-layers'. `nil' disable the lazy
   ;; installation feature and you have to explicitly list a layer in the
   ;; variable `dotspacemacs-configuration-layers' to install it.
   ;; (default 'unused)
   dotspacemacs-enable-lazy-installation 'unused

   ;; If non-nil then Spacemacs will ask for confirmation before installing
   ;; a layer lazily. (default t)
   dotspacemacs-ask-for-lazy-installation t

   ;; List of additional paths where to look for configuration layers.
   ;; Paths must have a trailing slash (i.e. `~/.mycontribs/')
   dotspacemacs-configuration-layer-path '("~/.spacemacs.d/layers/")

   ;; List of configuration layers to load.
   dotspacemacs-configuration-layers
   '(
     ansible
     (auto-completion
      :variables
      auto-completion-return-key-behavior 'complete
      auto-completion-tab-key-behavior 'cycle
      auto-completion-complete-with-key-sequence "jk"
      auto-completion-complete-with-key-sequence-delay 0.1
      auto-completion-minimum-prefix-length 3
      auto-completion-idle-delay 0.6
      auto-completion-private-snippets-directory nil
      auto-completion-enable-snippets-in-popup nil
      auto-completion-enable-help-tooltip nil
      auto-completion-use-company-box nil
      auto-completion-enable-sort-by-usage t
      :disabled-for org git)
     (bibtex
      :variables
      bibtex-enable-ebib-support t
      ebib-preload-bib-files '("~/ownCloud/areas/research/latex/zotero.bib")
      ebib-file-search-dirs '("~/ownCloud/areas/research/publications/")
      ebib-file-associations '(("pdf" . "zathura") ("ps" . "gv"))
      ebib-import-directory "~/ownCloud/areas/research/publications/")
     claude-code
     colors
     compleseus
     csv
     my-org
     (emacs-lisp
      :variables
      emacs-lisp-enable-flycheck t)
     (elfeed
      :variables
      rmh-elfeed-org-files (list "~/ownCloud/org/elfeed/elfeed.org")
      elfeed-db-directory "~/ownCloud/org/elfeed/db"
      elfeed-goodies/entry-pane-position 'bottom)
     ess
     git
     fasd
     html
     (latex
      :variables
      font-latex-fontify-script nil
      latex-enable-auto-fill nil
      latex-enable-folding t)
     (llm-client :variables
                 llm-client-enable-gptel t
                 llm-client-enable-gptel-agent nil
                 llm-client-enable-ellama nil)
     lsp
     lua
     json
     markdown
     mermaid
     my-mermaid
     multiple-cursors
     my-consult
     my-gptel
     my-mu4e
     my-television
     my-org-roam
     my-quarto
     my-typst
     my-fabric
     my-pi
     my-rexel
     my-writing-coach
     (org
      :packages
      (not org-roam)
      :variables
      org-enable-reveal-js-support t
      org-enable-org-journal-support t
      org-enable-org-contacts-support t
      org-enable-epub-support t)
     pandoc
     (plantuml
      :variables
      plantuml-jar-path "~/ownCloud/org/bin/plantuml.jar"
      plantuml-default-exec-mode 'jar)
     (python
      :variables
      python-backend 'lsp
      python-lsp-server 'ty
      python-formatter 'ruff
      python-virtualenv-management 'pet
      python-test-runner 'pytest)
     my-python
     search-engine
     (shell
      :variables
      shell-default-shell 'vterm
      shell-default-term-shell "/bin/zsh")
     shell-scripts
     spell-checking
     (syntax-checking
      :variables
      syntax-checking-enable-tooltips nil)
     toml
     tmux
     (version-control
      :variables
      version-control-diff-tool 'git-gutter
      version-control-global-margin t)
     xclipboard
     yaml
     )

   ;; List of additional packages that will be installed without being
   ;; wrapped in a layer. If you need some configuration for these
   ;; packages, then consider creating a layer. You can also put the
   ;; configuration in `dotspacemacs/user-config'.
   ;; To use a local version of a package, use the `:location' property:
   ;; '(your-package :location "~/path/to/your-package/")
   ;; Also include the dependencies as they will not be resolved automatically.
   dotspacemacs-additional-packages '(pdf-tools
                                      ob-mermaid
                                      exec-path-from-shell
                                      visual-fill-column
                                      circe
                                      ement)

   ;; A list of packages that cannot be updated.
   ;; The 2026 websocket from MELPA stops terminal echo in rexel
   dotspacemacs-frozen-packages '(websocket)

   ;; A list of packages that will not be installed and loaded.
   dotspacemacs-excluded-packages '(vi-tilde-fringe
                                    )

   ;; Defines the behaviour of Spacemacs when installing packages.
   ;; Possible values are `used-only', `used-but-keep-unused' and `all'.
   ;; `used-only' installs only explicitly used packages and deletes any unused
   ;; packages as well as their unused dependencies. `used-but-keep-unused'
   ;; installs only the used packages but won't delete unused ones. `all'
   ;; installs *all* packages supported by Spacemacs and never uninstalls them.
   ;; (default is `used-only')
   dotspacemacs-install-packages 'used-only))

(defun dotspacemacs/init ()
  "Initialization:
This function is called at the very beginning of Spacemacs startup,
before layer configuration.
It should only modify the values of Spacemacs settings."
  ;; This setq-default sexp is an exhaustive list of all the supported
  ;; spacemacs settings.
  (setq-default
   ;; Maximum allowed time in seconds to contact an ELPA repository.
   ;; (default 5)
   dotspacemacs-elpa-timeout 5

   ;; Set `gc-cons-threshold' and `gc-cons-percentage' when startup finishes.
   ;; This is an advanced option and should not be changed unless you suspect
   ;; performance issues due to garbage collection operations.
   ;; (default '(100000000 0.1))
   dotspacemacs-gc-cons '(100000000 0.1)

   ;; Set `read-process-output-max' when startup finishes.
   ;; This defines how much data is read from a foreign process.
   ;; Setting this >= 1 MB should increase performance for lsp servers
   ;; in emacs 27.
   ;; (default (* 1024 1024))
   dotspacemacs-read-process-output-max (* 1024 1024)

   ;; If non-nil then Spacelpa repository is the primary source to install
   ;; a locked version of packages. If nil then Spacemacs will install the
   ;; latest version of packages from MELPA. Spacelpa is currently in
   ;; experimental state please use only for testing purposes.
   ;; (default nil)
   dotspacemacs-use-spacelpa nil

   ;; If non-nil then verify the signature for downloaded Spacelpa archives.
   ;; (default t)
   dotspacemacs-verify-spacelpa-archives t

   ;; If non-nil then spacemacs will check for updates at startup
   ;; when the current branch is not `develop'. Note that checking for
   ;; new versions works via git commands, thus it calls GitHub services
   ;; whenever you start Emacs. (default nil)
   dotspacemacs-check-for-update nil

   ;; If non-nil, a form that evaluates to a package directory. For example, to
   ;; use different package directories for different Emacs versions, set this
   ;; to `emacs-version'. (default 'emacs-version)
   dotspacemacs-elpa-subdirectory 'emacs-version

   ;; One of `vim', `emacs' or `hybrid'.
   ;; `hybrid' is like `vim' except that `insert state' is replaced by the
   ;; `hybrid state' with `emacs' key bindings. The value can also be a list
   ;; with `:variables' keyword (similar to layers). Check the editing styles
   ;; section of the documentation for details on available variables.
   ;; (default 'vim)
   dotspacemacs-editing-style 'vim

   ;; If non-nil show the version string in the Spacemacs buffer. It will
   ;; appear as (spacemacs version)@(emacs version)
   ;; (default t)
   dotspacemacs-startup-buffer-show-version nil

   ;; Specify the startup banner. Default value is `official', it displays
   ;; the official spacemacs logo. An integer value is the index of text
   ;; banner, `random' chooses a random text banner in `core/banners'
   ;; directory. A string value must be a path to an image format supported
   ;; by your Emacs build.
   ;; If the value is nil then no banner is displayed. (default 'official)
   dotspacemacs-startup-banner 'official

   ;; Scale factor controls the scaling (size) of the startup banner. Default
   ;; value is `auto' for scaling the logo automatically to fit all buffer
   ;; contents, to a maximum of the full image height and a minimum of 3 line
   ;; heights. If set to a number (int or float) it is used as a constant
   ;; scaling factor for the default logo size.
   dotspacemacs-startup-banner-scale 'auto

   ;; List of items to show in startup buffer or an association list of
   ;; the form `(list-type . list-size)`. If nil then it is disabled.
   ;; Possible values for list-type are:
   ;; `recents' `recents-by-project' `bookmarks' `projects' `agenda' `todos'.
   ;; List sizes may be nil, in which case
   ;; `spacemacs-buffer-startup-lists-length' takes effect.
   ;; The exceptional case is `recents-by-project', where list-type must be a
   ;; pair of numbers, e.g. `(recents-by-project . (7 .  5))', where the first
   ;; number is the project limit and the second the limit on the recent files
   ;; within a project.
   dotspacemacs-startup-lists '((recents . 3)
                                (projects . 3))

   ;; True if the home buffer should respond to resize events. (default t)
   dotspacemacs-startup-buffer-responsive t

   ;; Show numbers before the startup list lines. (default t)
   dotspacemacs-show-startup-list-numbers t

   ;; The maximum delay in seconds between number key presses. (default 0.4)
   dotspacemacs-startup-buffer-multi-digit-delay 0.4

   ;; If non-nil, show file icons for entries and headings on Spacemacs home buffer.
   ;; This has no effect in terminal or if "nerd-icons" package or the font
   ;; is not installed. (default nil)
   dotspacemacs-startup-buffer-show-icons nil

   ;; Default major mode for a new empty buffer. Possible values are mode
   ;; names such as `text-mode'; and `nil' to use Fundamental mode.
   ;; (default `text-mode')
   dotspacemacs-new-empty-buffer-major-mode 'text-mode

   ;; Default major mode of the scratch buffer (default `text-mode')
   dotspacemacs-scratch-mode 'text-mode

   ;; If non-nil, *scratch* buffer will be persistent. Things you write down in
   ;; *scratch* buffer will be saved and restored automatically.
   dotspacemacs-scratch-buffer-persistent nil

   ;; If non-nil, `kill-buffer' on *scratch* buffer
   ;; will bury it instead of killing.
   dotspacemacs-scratch-buffer-unkillable nil

   ;; Initial message in the scratch buffer, such as "Welcome to Spacemacs!"
   ;; (default nil)
   dotspacemacs-initial-scratch-message nil

   ;; List of themes, the first of the list is loaded when spacemacs starts.
   ;; Press `SPC T n' to cycle to the next theme in the list (works great
   ;; with 2 themes variants, one dark and one light)
   dotspacemacs-themes '(atom-one-dark
                         spacemacs-dark)

   ;; Set the theme for the Spaceline. Supported themes are `spacemacs',
   ;; `all-the-icons', `custom', `doom', `vim-powerline' and `vanilla'. The
   ;; first three are spaceline themes. `doom' is the doom-emacs mode-line.
   ;; `vanilla' is default Emacs mode-line. `custom' is a user defined themes,
   ;; refer to the DOCUMENTATION.org for more info on how to create your own
   ;; spaceline theme. Value can be a symbol or list with additional properties.
   ;; (default '(spacemacs :separator wave :separator-scale 1.5))
   ;; dotspacemacs-mode-line-theme '(spacemacs :separator wave :separator-scale 1.5)
   ;; dotspacemacs-mode-line-theme '(spacemacs :separator alternate :separator-scale 0.9)
   dotspacemacs-mode-line-theme '(doom)

   ;; If non-nil the cursor color matches the state color in GUI Emacs.
   ;; (default t)
   dotspacemacs-colorize-cursor-according-to-state t

   ;; Default font or prioritized list of fonts. This setting has no effect when
   ;; running Emacs in terminal. The font set here will be used for `default' and
   ;; `fixed-pitch' faces. The `:size' can be specified as
   ;; a non-negative integer (pixel size), or a floating-point (point size).
   ;; Point size is recommended, because it's device independent. (default 10.0)
   dotspacemacs-default-font '("JetBrainsMono Nerd Font"
                               :size 11.0
                               :weight Medium
                               :width normal)

   ;; Default icons font, it can be `all-the-icons' or `nerd-icons'.
   dotspacemacs-default-icons-font 'nerd-icons

   ;; The leader key (default "SPC")
   dotspacemacs-leader-key "SPC"

   ;; The key used for Emacs commands `M-x' (after pressing on the leader key).
   ;; (default "SPC")
   dotspacemacs-emacs-command-key "SPC"

   ;; The key used for Vim Ex commands (default ":")
   dotspacemacs-ex-command-key ":"

   ;; The leader key accessible in `emacs state' and `insert state'
   ;; (default "M-m")
   dotspacemacs-emacs-leader-key "M-m"

   ;; Major mode leader key is a shortcut key which is the equivalent of
   ;; pressing `<leader> m`. Set it to `nil` to disable it. (default ",")
   dotspacemacs-major-mode-leader-key ","

   ;; Major mode leader key accessible in `emacs state' and `insert state'.
   ;; (default "C-M-m" for terminal mode, "M-<return>" for GUI mode).
   ;; Thus M-RET should work as leader key in both GUI and terminal modes.
   ;; C-M-m also should work in terminal mode, but not in GUI mode.
   dotspacemacs-major-mode-emacs-leader-key (if window-system "M-<return>" "C-M-m")

   ;; These variables control whether separate commands are bound in the GUI to
   ;; the key pairs `C-i', `TAB' and `C-m', `RET'.
   ;; Setting it to a non-nil value, allows for separate commands under `C-i'
   ;; and TAB or `C-m' and `RET'.
   ;; In the terminal, these pairs are generally indistinguishable, so this only
   ;; works in the GUI. (default nil)
   dotspacemacs-distinguish-gui-tab nil

   ;; Name of the default layout (default "Default")
   dotspacemacs-default-layout-name "Default"

   ;; If non-nil the default layout name is displayed in the mode-line.
   ;; (default nil)
   dotspacemacs-display-default-layout nil

   ;; If non-nil then the last auto saved layouts are resumed automatically upon
   ;; start. (default nil)
   dotspacemacs-auto-resume-layouts nil

   ;; If non-nil, auto-generate layout name when creating new layouts. Only has
   ;; effect when using the "jump to layout by number" commands. (default nil)
   dotspacemacs-auto-generate-layout-names nil

   ;; Size (in MB) above which spacemacs will prompt to open the large file
   ;; literally to avoid performance issues. Opening a file literally means that
   ;; no major mode or minor modes are active. (default is 1)
   dotspacemacs-large-file-size 5

   ;; Location where to auto-save files. Possible values are `original' to
   ;; auto-save the file in-place, `cache' to auto-save the file to another
   ;; file stored in the cache directory and `nil' to disable auto-saving.
   ;; (default 'cache)
   dotspacemacs-auto-save-file-location 'cache

   ;; Maximum number of rollback slots to keep in the cache. (default 5)
   dotspacemacs-max-rollback-slots 5

   ;; If non-nil, the paste transient-state is enabled. While enabled, after you
   ;; paste something, pressing `C-j' and `C-k' several times cycles through the
   ;; elements in the `kill-ring'. (default nil)
   dotspacemacs-enable-paste-transient-state nil

   ;; Which-key delay in seconds. The which-key buffer is the popup listing
   ;; the commands bound to the current keystroke sequence. (default 0.4)
   dotspacemacs-which-key-delay 0.8

   ;; Which-key frame position. Possible values are `right', `bottom' and
   ;; `right-then-bottom'. right-then-bottom tries to display the frame to the
   ;; right; if there is insufficient space it displays it at the bottom.
   ;; It is also possible to use a posframe with the following cons cell
   ;; `(posframe . position)' where position can be one of `center',
   ;; `top-center', `bottom-center', `top-left-corner', `top-right-corner',
   ;; `top-right-corner', `bottom-left-corner' or `bottom-right-corner'
   ;; (default 'bottom)
   dotspacemacs-which-key-position 'bottom

   ;; Control where `switch-to-buffer' displays the buffer. If nil,
   ;; `switch-to-buffer' displays the buffer in the current window even if
   ;; another same-purpose window is available. If non-nil, `switch-to-buffer'
   ;; displays the buffer in a same-purpose window even if the buffer can be
   ;; displayed in the current window. (default nil)
   dotspacemacs-switch-to-buffer-prefers-purpose nil

   ;; Make consecutive tab key presses after commands such as
   ;; `spacemacs/alternate-buffer' (SPC TAB) cycle through previous
   ;; buffers/windows/etc. Please see the option's docstring for more information.
   ;; Set the option to t in order to enable cycling for all current and
   ;; future cycling commands. Alternatively, choose a subset of the currently
   ;; supported commands: '(alternate-buffer alternate-window). (default nil)
   dotspacemacs-enable-cycling nil

   ;; Whether side windows (such as those created by treemacs or neotree)
   ;; are kept or minimized by `spacemacs/toggle-maximize-window' (SPC w m).
   ;; (default t)
   dotspacemacs-maximize-window-keep-side-windows t

   ;; If nil, no load-hints enabled. If t, enable the `load-hints' which will
   ;; put the most likely path on the top of `load-path' to reduce walking
   ;; through the whole `load-path'. It's an experimental feature to speedup
   ;; Spacemacs on Windows. Refer the FAQ.org "load-hints" session for details.
   dotspacemacs-enable-load-hints nil

   ;; If non-nil, enable the `package-quickstart' feature to avoid activating
   ;; all package autoloads one by one.
   ;; Requires building and maintaining a quickstart autoload file for all
   ;; installed packages.
   ;; Refer to the FAQ.org "package-quickstart" section for details.
   ;; (default nil)
   dotspacemacs-enable-package-quickstart nil

   ;; If non-nil a progress bar is displayed when spacemacs is loading. This
   ;; may increase the boot time on some systems and emacs builds, set it to
   ;; nil to boost the loading time. (default t)
   dotspacemacs-loading-progress-bar nil

   ;; If non-nil the frame is fullscreen when Emacs starts up. (default nil)
   ;; (Emacs 24.4+ only)
   dotspacemacs-fullscreen-at-startup nil

   ;; If non-nil `spacemacs/toggle-fullscreen' will not use native fullscreen.
   ;; Use to disable fullscreen animations in OSX. (default nil)
   dotspacemacs-fullscreen-use-non-native nil

   ;; If non-nil the frame is maximized when Emacs starts up.
   ;; Takes effect only if `dotspacemacs-fullscreen-at-startup' is nil.
   ;; (default nil) (Emacs 24.4+ only)
   dotspacemacs-maximized-at-startup nil

   ;; If non-nil the frame is undecorated when Emacs starts up. Combine this
   ;; variable with `dotspacemacs-maximized-at-startup' to obtain fullscreen
   ;; without external boxes. Also disables the internal border. (default nil)
   dotspacemacs-undecorated-at-startup nil

   ;; A value from the range (0..100), in increasing opacity, which describes
   ;; the transparency level of a frame when it's active or selected.
   ;; Transparency can be toggled through `toggle-transparency'. (default 90)
   dotspacemacs-active-transparency 90

   ;; A value from the range (0..100), in increasing opacity, which describes
   ;; the transparency level of a frame when it's inactive or deselected.
   ;; Transparency can be toggled through `toggle-transparency'. (default 90)
   dotspacemacs-inactive-transparency 90

   ;; A value from the range (0..100), in increasing opacity, which describes the
   ;; transparency level of a frame background when it's active or selected. Transparency
   ;; can be toggled through `toggle-background-transparency'. (default 90)
   dotspacemacs-background-transparency 90

   ;; If non-nil show the titles of transient states. (default t)
   dotspacemacs-show-transient-state-title t

   ;; If non-nil show the color guide hint for transient state keys. (default t)
   dotspacemacs-show-transient-state-color-guide t

   ;; If non-nil unicode symbols are displayed in the mode line.
   ;; If you use Emacs as a daemon and wants unicode characters only in GUI set
   ;; the value to quoted `display-graphic-p'. (default t)
   dotspacemacs-mode-line-unicode-symbols nil

   ;; If non-nil smooth scrolling (native-scrolling) is enabled. Smooth
   ;; scrolling overrides the default behavior of Emacs which recenters point
   ;; when it reaches the top or bottom of the screen. (default t)
   dotspacemacs-smooth-scrolling t

   ;; Show the scroll bar while scrolling. The auto hide time can be configured
   ;; by setting this variable to a number. (default t)
   dotspacemacs-scroll-bar-while-scrolling nil

   ;; Control line numbers activation.
   ;; If set to `t', `relative' or `visual' then line numbers are enabled in all
   ;; `prog-mode' and `text-mode' derivatives. If set to `relative', line
   ;; numbers are relative. If set to `visual', line numbers are also relative,
   ;; but only visual lines are counted. For example, folded lines will not be
   ;; counted and wrapped lines are counted as multiple lines.
   ;; This variable can also be set to a property list for finer control:
   ;; '(:relative nil
   ;;   :visual nil
   ;;   :disabled-for-modes dired-mode
   ;;                       doc-view-mode
   ;;                       markdown-mode
   ;;                       org-mode
   ;;                       pdf-view-mode
   ;;                       text-mode
   ;;   :size-limit-kb 1000)
   ;; When used in a plist, `visual' takes precedence over `relative'.
   ;; (default nil)
   dotspacemacs-line-numbers nil

   ;; Code folding method. Possible values are `evil', `origami' and `vimish'.
   ;; (default 'evil)
   dotspacemacs-folding-method 'evil

   ;; If non-nil and `dotspacemacs-activate-smartparens-mode' is also non-nil,
   ;; `smartparens-strict-mode' will be enabled in programming modes.
   ;; (default nil)
   dotspacemacs-smartparens-strict-mode nil

   ;; If non-nil smartparens-mode will be enabled in programming modes.
   ;; (default t)
   dotspacemacs-activate-smartparens-mode t

   ;; If non-nil pressing the closing parenthesis `)' key in insert mode passes
   ;; over any automatically added closing parenthesis, bracket, quote, etc...
   ;; This can be temporary disabled by pressing `C-q' before `)'.
   ;; Only effective when `dotspacemacs-activate-smartparens-mode' is non-nil.
   ;; Redundant when `smartparens-strict-mode' is enabled. (default nil)
   dotspacemacs-smart-closing-parenthesis nil

   ;; Select a scope to highlight delimiters. Possible values are `any',
   ;; `current', `all' or `nil'. Default is `all' (highlight any scope and
   ;; emphasis the current one). (default 'all)
   dotspacemacs-highlight-delimiters 'all

   ;; If non-nil, start an Emacs server if one is not already running.
   ;; (default nil)
   dotspacemacs-enable-server t

   ;; Set the emacs server socket location.
   ;; If nil, uses whatever the Emacs default is, otherwise a directory path
   ;; like \"~/.emacs.d/server\". It has no effect if
   ;; `dotspacemacs-enable-server' is nil.
   ;; (default nil)
   dotspacemacs-server-socket-dir nil

   ;; If non-nil, advise quit functions to keep server open when quitting.
   ;; (default nil)
   dotspacemacs-persistent-server nil

   ;; List of search tool executable names. Spacemacs uses the first installed
   ;; tool of the list. Supported tools are `rg', `ag', `ack' and `grep'.
   ;; (default '("rg" "ag" "ack" "grep"))
   dotspacemacs-search-tools '("rg" "ag" "ack" "grep")

   ;; The backend used for undo/redo functionality. Possible values are
   ;; `undo-redo', `undo-fu' and `undo-tree' see also `evil-undo-system'.
   ;; Note that saved undo history does not get transferred when changing
   ;; your undo system from or to undo-tree. (default `undo-redo')
   dotspacemacs-undo-system 'undo-redo

   ;; Format specification for setting the frame title.
   ;; %a - the `abbreviated-file-name', or `buffer-name'
   ;; %t - `projectile-project-name'
   ;; %I - `invocation-name'
   ;; %S - `system-name'
   ;; %U - contents of $USER
   ;; %b - buffer name
   ;; %f - visited file name
   ;; %F - frame name
   ;; %s - process status
   ;; %p - percent of buffer above top of window, or Top, Bot or All
   ;; %P - percent of buffer above bottom of window, perhaps plus Top, or Bot or All
   ;; %m - mode name
   ;; %n - Narrow if appropriate
   ;; %z - mnemonics of buffer, terminal, and keyboard coding systems
   ;; %Z - like %z, but including the end-of-line format
   ;; If nil then Spacemacs uses default `frame-title-format' to avoid
   ;; performance issues, instead of calculating the frame title by
   ;; `spacemacs/title-prepare' all the time.
   ;; (default "%I@%S")
   dotspacemacs-frame-title-format "%I"

   ;; Format specification for setting the icon title format
   ;; (default nil - same as frame-title-format)
   dotspacemacs-icon-title-format nil

   ;; Color highlight trailing whitespace in all prog-mode and text-mode derived
   ;; modes such as c++-mode, python-mode, emacs-lisp, html-mode, rst-mode etc.
   ;; (default t)
   dotspacemacs-show-trailing-whitespace t

   ;; Delete whitespace while saving buffer. Possible values are `all'
   ;; to aggressively delete empty line and long sequences of whitespace,
   ;; `trailing' to delete only the whitespace at end of lines, `changed' to
   ;; delete only whitespace for changed lines or `nil' to disable cleanup.
   ;; The variable `global-spacemacs-whitespace-cleanup-modes' controls
   ;; which major modes have whitespace cleanup enabled or disabled
   ;; by default.
   ;; (default nil)
   dotspacemacs-whitespace-cleanup nil

   ;; If non-nil activate `clean-aindent-mode' which tries to correct
   ;; virtual indentation of simple modes. This can interfere with mode specific
   ;; indent handling like has been reported for `go-mode'.
   ;; If it does deactivate it here.
   ;; (default t)
   dotspacemacs-use-clean-aindent-mode t

   ;; Accept SPC as y for prompts if non-nil. (default nil)
   dotspacemacs-use-SPC-as-y nil

   ;; If non-nil shift your number row to match the entered keyboard layout
   ;; (only in insert state). Currently supported keyboard layouts are:
   ;; `qwerty-us', `qwertz-de' and `querty-ca-fr'.
   ;; New layouts can be added in `spacemacs-editing' layer.
   ;; (default nil)
   dotspacemacs-swap-number-row nil

   ;; Either nil or a number of seconds. If non-nil zone out after the specified
   ;; number of seconds. (default nil)
   dotspacemacs-zone-out-when-idle nil

   ;; Run `spacemacs/prettify-org-buffer' when
   ;; visiting README.org files of Spacemacs.
   ;; (default nil)
   dotspacemacs-pretty-docs nil

   ;; If nil the home buffer shows the full path of agenda items
   ;; and todos. If non-nil only the file name is shown.
   dotspacemacs-home-shorten-agenda-source nil

   ;; If non-nil then byte-compile some of Spacemacs files.
   dotspacemacs-byte-compile nil))

(defun dotspacemacs/user-env ()
  "Environment variables setup.
This function defines the environment variables for your Emacs session. By
default it calls `spacemacs/load-spacemacs-env' which loads the environment
variables declared in `~/.spacemacs.env' or `~/.spacemacs.d/.spacemacs.env'.
See the header of this file for more information."
  (spacemacs/load-spacemacs-env)
  )

(defun dotspacemacs/user-init ()
  "Initialization for user code:
This function is called immediately after `dotspacemacs/init', before layer
configuration.
It is mostly for variables that should be set before packages are loaded.
If you are unsure, try setting them in `dotspacemacs/user-config' first."

  ;; (setq byte-compile-warnings '(cl-functions))
  (add-to-list 'custom-theme-load-path "~/.spacemacs.d/atom-one-dark-theme")

  ;; org-contacts 20260915 marks `(when org-contacts-capf-completing ...)' with
  ;; an `;;;###autoload' cookie, but its defcustom sits further down the same
  ;; file.  The generated autoloads file therefore reads the variable before it
  ;; exists and startup reports "Error loading autoloads: (void-variable
  ;; org-contacts-capf-completing)".  Defining it here, before package
  ;; autoloads are loaded, keeps the form harmless.  Set to t to let
  ;; org-contacts add its completion-at-point function to org-mode.
  (defvar org-contacts-capf-completing nil)

  (setq org-enable-roam-protocol t)

  (defun dotfiles/machine-location ()
    "Get the machine location. Either returns home or work at the moment"
    (let ((machines '(("shahn" . work)
                      ("project4" . work)
                      ("project5" . work)
                      ("project6" . work)
                      ("project9" . work)
                      ("project10" . work)
                      ("project12" . work)
                      ("project14" . work)
                      ("radar01" . work)
                      ("shahn-7490" . home))))
      (cdr (assoc (system-name) machines))))

  (setq browse-url-generic-program "~/bin/zen-browser"
        org-odt-data-dir (expand-file-name "org" data-directory))
  (add-to-list 'load-path "/usr/local/share/emacs/site-lisp/mu4e")
  (setq exec-path-from-shell-arguments '("-l"))

  ;; make sure customize stuff is written into different file
  (setq custom-file "~/.spacemacs.d/custom.el")
  (load custom-file 'noerror)
  )

(defun dotspacemacs/user-config ()
  "Configuration for user code:
This function is called at the very end of Spacemacs startup, after layer
configuration.
Put your configuration code here, except for variables that should be set
before packages are loaded."

  ;; Allow quicktile / tiling WMs to resize this frame to exact pixel sizes.
  ;; Without this, Emacs advertises a 9x21 pixel resize increment to the WM,
  ;; which snaps the frame (e.g. 1146px -> 1141px) and leaves a visible gap
  ;; between tiled windows.
  (setq frame-resize-pixelwise t)

  ;; Emacs 31+ warns when loading .el files that lack a lexical-binding cookie,
  ;; and company-statistics rewrites its cache file without one on every save,
  ;; so any cookie added by hand is lost.  Fix it at the source: re-insert the
  ;; cookie after each save so the warning never fires (instead of masking it
  ;; with `warning-suppress-types', which would hide other such warnings too).
  (with-eval-after-load 'company-statistics
    (defun my/company-statistics--add-lexbind-cookie ()
      "Prepend a `lexical-binding' cookie to the statistics cache file."
      (when (file-exists-p company-statistics-file)
        (with-temp-buffer
          (set-buffer-multibyte nil)
          (insert-file-contents company-statistics-file)
          (goto-char (point-min))
          (unless (re-search-forward "lexical-binding" nil t)
            (insert ";;; -*- lexical-binding: t -*-\n")
            (let ((coding-system-for-write 'binary))
              (write-region (point-min) (point-max) company-statistics-file))))))
    (advice-add 'company-statistics--save :after
                #'my/company-statistics--add-lexbind-cookie))

  ;; vterm: work around emacs-libvterm's broken icrnl detection with zsh.
  ;; `vterm-send-return' inspects `vterm--get-icrnl', which reports ICRNL as
  ;; on for zsh, so it sends LF -- but zsh only submits a line on CR.  Badly,
  ;; the physical Enter key and C-m can arrive as different events, so instead
  ;; of rebinding keys we override `vterm-send-return' itself: every binding
  ;; (RET, <return>, normal/insert state) eventually calls it.  Always send CR.
  (with-eval-after-load 'vterm
    (defun shahn/vterm-send-return-cr (&rest _)
      "Send Enter (CR) to libvterm, ignoring the icrnl branch."
      (interactive)
      (deactivate-mark)
      (when (and vterm--term vterm--process (process-live-p vterm--process))
        (process-send-string vterm--process "\C-m")))
    (advice-add 'vterm-send-return :override #'shahn/vterm-send-return-cr))

  ;; match the terminal's environment in desktop-launched GUI Emacs
  (when (require 'exec-path-from-shell nil t)
    (when (executable-find "zsh")
      (setq exec-path-from-shell-shell-name (executable-find "zsh")))
    (exec-path-from-shell-initialize))

  (setq user-full-name "Sebastian Hahn"
        user-mail-address "sebastian.hahn@geo.tuwien.ac.at")

  ;; dasel v3 changed its CLI; update pet's arguments to match
  (with-eval-after-load 'pet
    (setq pet-toml-to-json-program-arguments '("-i" "toml" "-o" "json")
          pet-yaml-to-json-program-arguments '("-i" "yaml" "-o" "json")))

  ;; The spacemacs python layer forces `python-shell-interpreter' to an absolute
  ;; system ipython3 (its :config runs `python-setup-shell' whenever the value
  ;; equals the standard value, which is "python3" in Emacs 30 -- so seeding the
  ;; default cannot win). pet honors absolute paths as-is, so the venv is never
  ;; used. Pin the interpreter from pet's detected venv root *last*, on
  ;; `python-mode-local-vars-hook', so it survives both pet and the layer.
  (defun my/python-use-venv-interpreter ()
    "Point `python-shell-interpreter' at the pet-detected venv python."
    (when (bound-and-true-p python-shell-virtualenv-root)
      (let ((py (expand-file-name "bin/python" python-shell-virtualenv-root)))
        (when (file-executable-p py)
          (setq-local python-shell-interpreter py
                      python-shell-interpreter-args "-i")))))
  (add-hook 'python-mode-local-vars-hook #'my/python-use-venv-interpreter 90)

  ;; Pin the python lsp servers: pylsp and ty-ls both register with priority
  ;; -1, so without pinning the choice between them is arbitrary.  ty-ls is the
  ;; main server (type checking, completions, hover); ruff runs as add-on
  ;; server for linting/formatting.
  (add-hook 'python-mode-local-vars-hook
            (lambda ()
              (setq-local lsp-enabled-clients '(ty-ls ruff))))

  (spacemacs|define-custom-layout "@agenda"
    :binding "s"
    :body
    (progn
      (org-agenda nil "k")
      (delete-other-windows)
      (split-window-right)
      (find-file
       (expand-file-name
        (format-time-string "%G-W%V.org")
        "~/ownCloud/org/roam/areas/agenda/journal/"))
      (ace-swap-window)))

  (spacemacs|define-custom-layout "@org-roam"
    :binding "r"
    :body
    (progn
      (find-file "~/ownCloud/org/roam/areas/agenda/refile.org")
      (split-window-right)
      (find-file
       (expand-file-name
        (format-time-string "%G-W%V.org")
        "~/ownCloud/org/roam/areas/agenda/journal/"))))

  ;; machine-local layouts & paths (not in version control)
  (let ((local (expand-file-name "local.el" "~/.spacemacs.d/")))
    (when (file-exists-p local)
      (load local)))

  (setq sp-highlight-pair-overlay nil
        sp-escape-quotes-after-insert nil
        sp-escape-wrapped-region nil)

  ;; disable all the space-doc stuff
  (setq spacemacs-space-doc-modificators nil)

  (define-key yas-minor-mode-map (kbd "<C-tab>") 'yas-expand)

  ;; enable fundamental-mode snippets for all modes
  (add-hook 'yas-minor-mode-hook
            (lambda () (yas-activate-extra-mode 'fundamental-mode)))

  (when (file-directory-p "~/Nextcloud/resources/emacs/snippets")
    (add-to-list 'yas-snippet-dirs "~/Nextcloud/resources/emacs/snippets"))

  (global-visual-line-mode t)

  ;; fancy git icon
  (advice-add 'vc-mode-line :after
              (lambda (&rest _)
                (when (stringp vc-mode)
                  (let ((gitlogo (replace-regexp-in-string "^ Git." " Ⱶ " vc-mode)))
                    (setq vc-mode gitlogo)))))

  (setq dired-listing-switches "-alhk")
  (setq delete-by-moving-to-trash nil)
  (setq wdired-allow-to-change-permissions t)

  ;; Show the compilation buffer only briefly: bury its window a second after a
  ;; successful run, keep it around on failure so the errors stay visible.
  ;; Covers `SPC p c', `M-x compile' and `, c c' (typst-ts-compilation-mode
  ;; derives from compilation-mode).
  (defvar my/compilation-auto-close t
    "When non-nil, bury the compilation window after a successful run.
Toggle with `SPC t q'.")

  (spacemacs|add-toggle compilation-auto-close
    :status my/compilation-auto-close
    :on (setq my/compilation-auto-close t)
    :off (setq my/compilation-auto-close nil)
    :documentation "Bury the compilation window after a successful run."
    :evil-leader "tq")

  (defun my/close-compilation-window-on-success (buffer msg)
    "Bury BUFFER's window shortly after a successful compilation.
MSG is the exit message.  Does nothing when `my/compilation-auto-close'
is nil.  Grep-like buffers are left alone."
    (when (and my/compilation-auto-close
               (string-prefix-p "finished" msg)
               (buffer-live-p buffer)
               (with-current-buffer buffer (not (derived-mode-p 'grep-mode))))
      (run-at-time
       1 nil
       (lambda (buf)
         (when (buffer-live-p buf)
           (when-let* ((win (get-buffer-window buf t)))
             (quit-window nil win))))
       buffer)))
  (add-hook 'compilation-finish-functions
            #'my/close-compilation-window-on-success)

  ;; Make evil-mode up/down operate in screen lines instead of logical lines
  (define-key evil-normal-state-map "j" 'evil-next-visual-line)
  (define-key evil-normal-state-map "k" 'evil-previous-visual-line)

  ;; Also in visual mode
  (define-key evil-visual-state-map "j" 'evil-next-visual-line)
  (define-key evil-visual-state-map "k" 'evil-previous-visual-line)

  (setq doc-view-resolution 300)
  (setq vc-follow-symlinks t)

  ;; set default browser
  (setq browse-url-browser-function 'browse-url-generic)
  (setq-default persp-auto-save-opt 0)

  ;; remove windmove-mode, shadows org bindings
  (windmove-mode 0)

  (setq writeroom-width 120)
  (setq writeroom-fullscreen-effect 'maximized)

  ;; remove, handled by modeline
  (setq anzu-cons-mode-line-p nil)

  (setq doom-modeline-bar-width 3
        doom-modeline-height 25
        doom-modeline-major-mode-icon t
        doom-modeline-buffer-file-name-style 'auto
        doom-modeline-buffer-state-icon t
        doom-modeline-minor-modes nil
        doom-modeline-enable-word-count t
        doom-modeline-modal-icon t
        doom-modeline-github nil
        doom-modeline-gnus nil
        doom-modeline-irc nil
        doom-modeline-lsp t
        doom-modeline-indent-info nil
        doom-modeline-checker-simple-format nil)

  (setq doom-modeline-env-enable-python nil)
  (setq mu4e-modeline-all-read '("R:" . "\U000f01f0 "))

  ;; modeline shortcuts
  ;; swap the defaults: SPC t m t toggles the modeline, SPC t m T the clock
  (spacemacs/set-leader-keys
    "tmt" #'spacemacs/toggle-mode-line
    "tmT" #'spacemacs/toggle-display-time)

  ;; SPC t m o: reduce the modeline to the time only, toggle again to restore.
  ;; Own segment (no icon, no load average), rendered via
  ;; `format-time-string' so it does not depend on `display-time-string'.
  (doom-modeline-def-segment my-time-only
    "Time-only modeline segment, e.g. 10:45 PM."
    (when (doom-modeline--segment-visible 'my-time-only)
      (propertize (format-time-string "%I:%M %p")
                  'face (doom-modeline-face 'doom-modeline-time))))
  ;; keep it visible in inactive windows (it is a break clock after all)
  (add-to-list 'doom-modeline-always-visible-segments 'my-time-only)
  ;; the " " on the left is required: with an empty left side the format
  ;; list starts with nil and `format-mode-line' drops the right-align
  ;; padding doom-modeline inserts, so the time would render on the left;
  ;; the trailing spaces on the right are the margin to the window edge
  (doom-modeline-def-modeline 'time-only
    '(" ")
    '(my-time-only "  "))

  (defvar my/time-only-modeline-active nil
    "Non-nil while the modeline shows the time only.")
  (defvar my/time-only--saved-alist nil
    "Saved `doom-modeline-mode-alist' while the time-only modeline is on.")
  (defvar my/time-only--display-time nil
    "Previous state of `display-time-mode' while the time-only modeline is on.")

  (defun my/toggle-time-only-modeline ()
    "Show only the time in the modeline; toggle back to the full modeline."
    (interactive)
    (if my/time-only-modeline-active
        (progn
          (setq doom-modeline-mode-alist my/time-only--saved-alist)
          (display-time-mode my/time-only--display-time)
          (doom-modeline-set-modeline 'main t)
          (dolist (buf (buffer-list))
            (with-current-buffer buf
              (or (doom-modeline-auto-set-modeline)
                  (doom-modeline-set-modeline 'main))))
          (setq my/time-only-modeline-active nil))
      (setq my/time-only--saved-alist doom-modeline-mode-alist
            my/time-only--display-time (bound-and-true-p display-time-mode))
      ;; without this, switching major mode (magit, pdf, ...) would set the
      ;; buffer back to its special modeline while the time-only one is on
      (setq doom-modeline-mode-alist nil)
      ;; `display-time-mode' forces a modeline refresh every second, which
      ;; keeps the clock ticking; restore its previous state on toggle off
      (display-time-mode 1)
      (doom-modeline-set-modeline 'time-only t)
      (dolist (buf (buffer-list))
        (with-current-buffer buf
          (doom-modeline-set-modeline 'time-only)))
      (setq my/time-only-modeline-active t)))

  (spacemacs/set-leader-keys "tmo" #'my/toggle-time-only-modeline)

  ;; org-agenda-kill can't be auto-evilified from C-k (conflicts with evil)
  (with-eval-after-load 'org-agenda
    (evil-define-key 'evilified org-agenda-mode-map
      (kbd "K") 'org-agenda-kill))

  (setq persp-kill-foreign-buffer-behaviour nil)

  (setq python-shell-prompt-detect-enabled nil
        python-shell-prompt-regexp ">>> "
        python-shell-prompt-block-regexp "\\.\\.\\. "
        python-shell-prompt-output-regexp "")
  (with-eval-after-load 'markdown-mode
    (setq markdown-fontify-code-blocks-natively t
          markdown-enable-math t))

  ;; ghostel: keep TUI apps (btop, htop, yazi) snappy by skipping the
  ;; per-frame plain-text link scan of repainted regions.
  (with-eval-after-load 'ghostel
    (setq ghostel-enable-url-detection nil
          ghostel-enable-file-detection nil))

  (spacemacs/set-leader-keys "jd" 'consult-dir)

  (add-hook 'spacemacs-post-user-config-hook
            (lambda () (select-frame-set-input-focus (selected-frame))))

  (advice-add 'evil-goto-line :after (lambda (&rest _) (recenter)))

  (with-eval-after-load 'vertico
    (setq vertico-sort-function #'vertico-sort-history-alpha)
    (require 'vertico-multiform)
    (vertico-multiform-mode)
    (setq vertico-multiform-categories
          '((file (vertico-sort-function . vertico-sort-alpha)))))

  ;; SPC c c: prompt for a per-project compile command (make, task, anything)
  ;; and remember it per project. SPC c r (recompile) re-runs the last one.
  (spacemacs/set-leader-keys "cc" #'projectile-compile-project)

  ;; Centered writing layout: larger font, centered text, fixed visible width.
  ;; SPC w c w is scale 2 / 80 columns, SPC w c W scale 1 / 100; add further
  ;; presets by wrapping `my/writing-layout-toggle' in a command of its own.
  ;;
  ;; `visual-fill-column-adjust-for-text-scale' has to be off here: on Emacs 29+
  ;; `window-width' already reports remapped columns, so leaving it on applies
  ;; the text scale a second time and the visible width drifts with the frame
  ;; (61 columns in a 120-column frame, 98 in a 300-column one). With it off,
  ;; WIDTH is exactly the visible column count.
  (defvar-local my/writing-layout--saved nil
    "Pre-toggle state to restore, or nil when the writing layout is off.")

  (defvar-local my/writing-layout--active nil
    "(SCALE . WIDTH) currently applied by `my/writing-layout-toggle'.")

  (defun my/writing-layout-toggle (scale width &optional force)
    "Toggle a centered writing layout in the current buffer.
SCALE is a `text-scale-set' amount, WIDTH the visible column count.
Called again with the same SCALE and WIDTH this turns the layout off;
called with different ones it switches preset, still restoring the
original buffer state when eventually turned off.  Non-nil FORCE always
turns it on."
    (require 'face-remap)              ; defines `text-scale-mode-amount'
    (require 'visual-fill-column)      ; its vars must be buffer-local before setq
    (if (and my/writing-layout--saved
             (not force)
             (equal my/writing-layout--active (cons scale width)))
        (let ((state my/writing-layout--saved))
          (setq my/writing-layout--saved nil
                my/writing-layout--active nil)
          (text-scale-set (nth 0 state))
          (setq visual-fill-column-width (nth 1 state)
                visual-fill-column-center-text (nth 2 state))
          (kill-local-variable 'visual-fill-column-adjust-for-text-scale)
          (visual-fill-column-mode (if (nth 3 state) 1 -1))
          (visual-line-mode (if (nth 4 state) 1 -1)))
      (unless my/writing-layout--saved  ; keep the pre-toggle state across re-runs
        (setq my/writing-layout--saved
              (list text-scale-mode-amount
                    visual-fill-column-width
                    visual-fill-column-center-text
                    (bound-and-true-p visual-fill-column-mode)
                    (bound-and-true-p visual-line-mode))))
      (setq my/writing-layout--active (cons scale width))
      (text-scale-set scale)
      (setq-local visual-fill-column-adjust-for-text-scale nil)
      (setq visual-fill-column-width width
            visual-fill-column-center-text t)
      (visual-line-mode 1)
      (visual-fill-column-mode 1)))

  (defun my/writing-layout (&optional arg)
    "Toggle the centered writing layout at text scale 2 and 80 columns.
With prefix ARG, force it on."
    (interactive "P")
    (my/writing-layout-toggle 2 80 arg))

  (defun my/writing-layout-wide (&optional arg)
    "Toggle the centered writing layout at text scale 1 and 100 columns.
With prefix ARG, force it on."
    (interactive "P")
    (my/writing-layout-toggle 1 100 arg))

  (spacemacs/set-leader-keys
    "wcw" #'my/writing-layout-wide
    "wcW" #'my/writing-layout)

  ;; `SPC s j' (consult-jump-in-buffer → consult-imenu) builds an imenu index
  ;; from an LSP buffer via `lsp--imenu-create-index'.  The categorized LSP index
  ;; nests every item one level deeper than the built-in Python parser, and
  ;; Emacs 30.2's native `imenu--truncate-items' runs `(length (car item))' on
  ;; each item without a `stringp' guard, so it errors with
  ;; `wrong-type-argument listp <pos>' as soon as an LSP server is active.
  ;; Override it with a guarded version.
  (defun my/imenu--truncate-items (menulist)
    "Truncate item strings in MENULIST to `imenu-max-item-length'.
Skips items whose car is not a string (the nested entries LSP imenu
produces) to avoid `wrong-type-argument listp <pos>'."
    (dolist (item menulist)
      (when (and (stringp (car item))
                 (numberp imenu-max-item-length)
                 (> (length (car item)) imenu-max-item-length))
        (setcar item (substring (car item) 0 imenu-max-item-length)))
      (when (imenu--subalist-p item)
        (my/imenu--truncate-items (cdr item))))
    menulist)
  (defalias 'imenu--truncate-items #'my/imenu--truncate-items)

  )


;; Do not write anything past this comment. This is where Emacs will
;; auto-generate custom variable definitions.
