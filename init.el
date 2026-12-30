;; -*- lexical-binding: t; -*-

(when (version< emacs-version "31.1")
  (error "Emacs version 31.1 or later required"))

;; Add a local path for non-package.el themes.
(when (boundp 'custom-theme-load-path)
  (add-to-list 'custom-theme-load-path (expand-file-name "themes"  user-emacs-directory)))

;; Move customizer stuff to another file so it doesn't clog up this
;; one.
(setopt custom-file (expand-file-name "custom.el" user-emacs-directory))
(load custom-file 'noerror)

;; Backups, go hide!
(defconst my/backup-directory (expand-file-name "backups" user-emacs-directory))
(unless (file-directory-p my/backup-directory)
  (make-directory my/backup-directory))
(setopt backup-directory-alist `((".*" . ,my/backup-directory))
        delete-old-versions t
        version-control t)

;; Auto-saves, go hide too!
(defconst my/auto-save-directory (expand-file-name "autosaves" user-emacs-directory))
(unless (file-directory-p my/auto-save-directory)
  (make-directory my/auto-save-directory))
(setopt auto-save-file-name-transforms
        `((".*" ,my/auto-save-directory t)))

;; Make my own local lisp directory
(defconst my/lisp-directory (expand-file-name "lisp" user-emacs-directory))
(unless (file-directory-p my/lisp-directory)
  (make-directory my/lisp-directory))
(add-to-list 'load-path my/lisp-directory)

;; package.el
(require 'package)
(setopt package-archives
        '(("gnu" . "https://elpa.gnu.org/packages/")
          ("nongnu" . "https://elpa.nongnu.org/nongnu/")
          ("melpa" . "https://snapshots.melpa.org/packages/"))
	package-archive-priorities
        '(("gnu" . 99)
          ("nongnu" . 80)
          ("melpa" . 50)))

;; Have use-package default to downloading the package if it doesn't
;; exist.  This can still be overridden on a package-specific basis
;; with ":ensure nil"
(setopt use-package-always-ensure t)

(unless (package-installed-p 'gnu-elpa-keyring-update)
  (unless package-archive-contents
    (package-refresh-contents))
  (package-install 'gnu-elpa-keyring-update))

;; Use ibuffer
(bind-key "C-x C-b" #'ibuffer)

;;;; EXTRA KEYMAPPINGS (default)
(when (eq system-type 'darwin)
  (bind-key [home] #'beginning-of-line)
  (bind-key [end] #'end-of-line)
  (bind-key "M-RET" #'toggle-frame-fullscreen)
  ;; It's really easy to accidentally trigger these when using a
  ;; trackpad and some do silly things like zoom.  Others just give
  ;; really annoying warnings.
  (dolist (key '("C-<wheel-left>" "C-<wheel-right>" "C-<wheel-up>"
                 "C-<wheel-down>" "<pinch>" "C-M-<wheel-up>"
                 "C-M-<wheel-down>" "C-M-<wheel-left>"
                 "C-M-<wheel-right>" "s-<wheel-up>" "s-<wheel-down>"
                 "s-<wheel-left>" "s-<wheel-right>"))
    (keymap-global-set key #'ignore)))

(cua-mode 1)
(bind-key "C-x r q" #'save-buffers-kill-emacs)
(bind-key "C-c r" #'revert-buffer)

(when (eq window-system 'ns)
  (use-package exec-path-from-shell
    :demand t
    :config
    (setopt exec-path-from-shell-variables
            '("PATH" "MANPATH" "NAME" "EMAIL" "SSH_AUTH_SOCK" "SSH_AGENT_PID"))
    (exec-path-from-shell-initialize)
    ;; Need to overwrite these manually since it's too late for
    ;; auto-assignment.
    (when-let* ((name (getenv "NAME")))
      (setq user-full-name name))
    (when-let* ((email (getenv "EMAIL")))
      (setq user-mail-address email))))

;; recentf-mode
(use-package recentf
  :demand t
  :custom
  (recentf-exclude '("/elpa/" ".recentf" "COMMIT_EDITMSG"))
  :config
  (recentf-mode 1)
  :bind ("C-x C-r" . recentf-open-files))

(use-package modus-themes
  :demand t
  :pin melpa
  :custom
  (modus-themes-italic-constructs t)
  (modus-themes-bold-constructs nil)
  :config
  (modus-themes-load-theme 'modus-vivendi))
  (with-eval-after-load 'tab-bar
    (setopt tab-bar-separator " "))

(use-package doom-modeline
  :custom
  (doom-modeline-project-name 'non-remote)
  (doom-modeline-indent-info t)
  :init (doom-modeline-mode 1))

(tab-bar-mode 1)
(setopt tab-bar-tab-hints t
        tab-bar-select-tab-modifiers '(meta))
(add-to-list 'tab-bar-format #'tab-bar-format-align-right t)

(tab-bar-history-mode 1)

(xterm-mouse-mode 1)
(delete-selection-mode 1)
(transient-mark-mode 1)
(context-menu-mode 1)
(mouse-shift-adjust-mode 1)
(global-hl-line-mode 1)
(setopt delete-selection-save-to-register nil)
(setopt enable-recursive-minibuffers t)
(setopt minibuffer-prompt-properties '(read-only t cursor-intangible t face minibuffer-prompt))

(setopt auto-revert-interval 1)
(setopt auto-revert-avoid-polling t)
(setopt auto-revert-check-vc-info t)
(global-auto-revert-mode 1)

;; Use block cursor for overwrite-mode
(setopt cursor-type 'bar)
(setopt xterm-update-cursor t)
(add-hook 'overwrite-mode-hook
          (lambda ()
            (setq cursor-type (if overwrite-mode 'box 'bar))))

;;; kkp support is built-in for Emacs 32
(when (version< emacs-version "32.0")
  (use-package kkp
    :hook (tty-setup . global-kkp-mode)))

(setopt xref-search-program 'ripgrep)
(setopt grep-command "rg -nS --no-heading ")
(setopt grep-use-null-device nil)

(use-package auth-source-1password
  :custom
  (auth-source-1password-vault "Emacs")
  :config
  (auth-source-1password-enable))

(use-package rg
  :config
  (rg-enable-default-bindings))

;; Default to UTF-8
(set-language-environment "UTF-8")

(use-package helpful
  :bind
  (([remap describe-function] . helpful-callable)
   ([remap describe-command] . helpful-command)
   ([remap describe-variable] . helpful-variable)
   ([remap describe-key] . helpful-key)
   ("C-c C-d" . helpful-at-point)
   ("C-h F" . helpful-function)))

;;;; GIT STUFF

(use-package with-editor
  :hook ((shell-mode . with-editor-export-editor)
         (term-exec . with-editor-export-editor)
         (eshell-mode . with-editor-export-editor)
         (ghostel-pre-spawn . with-editor-export-editor))
  :init
  (shell-command-with-editor-mode 1))

(use-package magit
  :defer t
  :init
  (require 'git-commit))

(use-package magit-lfs
  :after magit
  :defer t)

(use-package magit-gh
  :after magit
  :defer t)

(use-package git-modes
  :defer t)

;;;; PROGRAMMING

(use-package treesit
  :defer t
  :ensure nil
  :when (treesit-available-p)
  :custom
  (treesit-auto-install-grammars 'ask)
  (treesit-enabled-modes t))

(use-package devicetree-ts-mode
  :after treesit
  :when (treesit-available-p)
  :defer t
  :init
  (add-to-list 'major-mode-remap-alist '(dts-mode . devicetree-ts-mode)))

(use-package treesit-fold
  :after treesit
  :when (treesit-available-p)
  :defer t)

;; I hate tabs.
(setopt indent-tabs-mode nil)

;; But Linus likes tabs, so monkey-patch the built-in "linux" style to
;; enable indent-tabs-mode.
(c-add-style "linux"
             (append (cdr (assoc "linux" c-style-alist))
                     '((indent-tabs-mode . t))))

;; A pretty good description of how most C/C++ code at Meraki is
;; formatted.
(c-add-style "meraki"
             '("stroustrup"
               (c-basic-offset . 4)
               (indent-tabs-mode . nil)))

(setopt c-default-style (quote ((java-mode . "java") (awk-mode . "awk") (other . "meraki"))))

(use-package editorconfig
  :pin gnu
  :init
  (editorconfig-mode))

(use-package eglot
  :pin gnu
  :hook ((python-mode python-ts-mode
          go-mode go-ts-mode
          c-mode c-ts-mode
          c++-mode c++-ts-mode
          yaml-mode yaml-ts-mode
          typescript-mode typescript-ts-mode
          js-mode js-ts-mode
          json-mode json-ts-mode
          dockerfile-mode dockerfile-ts-mode
          html-mode html-ts-mode
          mhtml-mode mhtml-ts-mode
          cmake-mode cmake-ts-mode
          css-mode css-ts-mode
          bitbake-mode
          markdown-mode markdown-ts-mode
          nxml-mode
          rust-mode rust-ts-mode
          toml-mode toml-ts-mode
          sh-mode bash-ts-mode) . eglot-ensure))

(use-package which-key
  :pin gnu
  :init
  (which-key-mode))

(use-package systemd :defer t)
(use-package docker :defer t)
(use-package polymode :defer t)
;; bitbake from MELPA isn't working because it depends on a polymode
;; version from the old MELPA repo.  Workaround is to pull it from vc
;; and include polymode explicitly.
(use-package bitbake
  :defer t
  :vc (:url "https://github.com/danielcmccarthy/bitbake-el.git" :rev :newest))
(use-package bazel :defer t)
(use-package meson-mode :defer t)
(use-package protobuf-mode :defer t)
(use-package ssh-config-mode :defer t)
(use-package terraform-mode :defer t)

(use-package jinja2-ts-mode
  :when (treesit-available-p)
  :defer t
  :vc (:url "https://github.com/cat-emacs/jinja2-ts-mode"))

(use-package go-template-ts-mode
  :when (treesit-available-p)
  :defer t
  :vc (:url "https://github.com/cat-emacs/go-template-ts-mode"))

;; Auto versioning doesn't seem to work with these.
(use-package poly-any-template
  :when (treesit-available-p)
  :vc (:url "https://github.com/cat-emacs/poly-any-template"
       :rev "v0.1.26"
       :lisp-dir "lisp/shared"))

(use-package poly-any-jinja2
  :when (treesit-available-p)
  :vc (:url "https://github.com/cat-emacs/poly-any-template"
       :rev "v0.1.26"
       :lisp-dir "lisp/jinja2")
  :demand t)

(use-package poly-any-go-template
  :when (treesit-available-p)
  :vc (:url "https://github.com/cat-emacs/poly-any-template"
       :rev "v0.1.26"
       :lisp-dir "lisp/go-template")
  :demand t)

;;;; TRAMP
(use-package tramp
  :pin gnu
  :custom
  (remote-file-name-inhibit-auto-save-visited t)
  (make-backup-files nil)
  (tramp-propagate-emacsclient-tramp t)
  :config
  (add-to-list 'tramp-remote-path "~/.local/bin"))

(use-package tramp-rpc
  :after tramp
  :custom
  (tramp-rpc-deploy-git-build-policy 'release)
  :vc (:url "https://github.com/ArthurHeymans/emacs-tramp-rpc"
            :rev :last-release
            :lisp-dir "lisp"))

(defun hostname (host)
  (car (split-string host "\\.")))

;;;; TERMINAL
(use-package ghostel
  :defer t
  :hook (eshell-mode . ghostel-eshell-visual-command-mode)
  :custom
  (ghostel-enable-osc52 t)
  (ghostel-module-auto-install 'download)
  :bind (:map ghostel-semi-char-mode-map
         ("C-s" . consult-line))
  :init
  (ghostel-compile-global-mode)
  (ghostel-shell-command-global-mode)
  (ghostel-comint-global-mode)
  (ghostel-status-indicator-mode))

;;;; MARKDOWN

(use-package markdown-ts-mode
  :pin gnu
  :mode ("\\.md\\'" "\\.mdx\\'" "\\.markdown\\'")
  :config
  (require 'markdown-ts-mode-x))

(add-hook 'prog-mode-hook (lambda ()
                            (display-line-numbers-mode 1)
                            (setq show-trailing-whitespace t)))

(use-package rainbow-delimiters :defer t)

(require 'project)
(use-package treemacs
  :config
  (treemacs-follow-mode t)
  (treemacs-project-follow-mode t)
  :bind (:map global-map
        ("M-0"       . treemacs-select-window)
        ("C-c t 1"   . treemacs-delete-other-windows)
        ("C-c t t"   . treemacs)
        ("C-c t d"   . treemacs-select-directory)
        ("C-c t B"   . treemacs-bookmark)
        ("C-c t C-t" . treemacs-find-file)
        ("C-c t M-t" . treemacs-find-tag)))

(use-package treemacs-magit
  :after (treemacs magit))

(use-package treemacs-tab-bar
  :after treemacs
  :config
  (treemacs-set-scope-type 'Tabs))

;;;; ICONS

(use-package nerd-icons
  :custom
  (nerd-icons-font-family "Symbols Nerd Font Mono")
  :config
  ;; Don't try to italicize icons
  (dolist (face (face-list))
    (when (string-prefix-p "nerd-icons-" (symbol-name face))
      (set-face-attribute face nil :slant 'normal)))
  (define-advice nerd-icons--icon-info (:filter-return (icon) no-italic)
    "Prevent nerd-icons from inheriting italic slant."
    (when (stringp icon)
      (add-face-text-property 0 (length icon) '(:slant normal) nil icon))
    icon)
  (add-to-list 'nerd-icons-mode-icon-alist '(ghostel-mode nerd-icons-devicon "nf-dev-terminal"))
  ;; Use nerd icons for glyphs in tab bar, with support for mouse-overs in GUI frames
  (with-eval-after-load 'tab-bar
    (setopt tab-bar-close-button (propertize
                                  (concat " " (nerd-icons-codicon "nf-cod-close" :height 0.6 :v-adjust 0.3) " ")
                                  'close-tab t)
            tab-bar-back-button (propertize
                                 (concat " " (nerd-icons-codicon "nf-cod-arrow_left" :height 0.8 :v-adjust 0.2) " ")
                                 'mouse-face '(:inherit tab-bar :box (:line-width (-1 . -1) :style released-button)))
            tab-bar-forward-button (propertize
                                 (concat " " (nerd-icons-codicon "nf-cod-arrow_right" :height 0.8 :v-adjust 0.2) " ")
                                 'mouse-face '(:inherit tab-bar :box (:line-width (-1 . -1) :style released-button)))
            tab-bar-new-button (propertize
                                 (concat " " (nerd-icons-codicon "nf-cod-add" :height 0.8 :v-adjust 0.2) " ")
                                 'mouse-face '(:inherit tab-bar :box (:line-width (-1 . -1) :style released-button))))))

(use-package treemacs-nerd-icons
  :after (treemacs nerd-icons)
  :config
  (treemacs-nerd-icons-config))

(use-package nerd-icons-dired
  :after nerd-icons
  :hook
  (dired-mode . nerd-icons-dired-mode))

(use-package nerd-icons-completion
  :after (vertico marginalia nerd-icons)
  :hook (marginalia-mode . nerd-icons-completion-marginalia-setup)
  :config
  (nerd-icons-completion-mode))

(use-package nerd-icons-corfu
  :after (corfu nerd-icons)
  :config
  (add-to-list 'corfu-margin-formatters #'nerd-icons-corfu-formatter))

(use-package nerd-icons-ibuffer
  :after nerd-icons
  :hook (ibuffer-mode . nerd-icons-ibuffer-mode))

(use-package tab-line-nerd-icons
  :after nerd-icons
  :config
  (tab-line-nerd-icons-global-mode))

;;;; MINAD STACK

;; 1. The UI: Replaces Ivy core
(use-package vertico
  :demand t
  :bind (:map vertico-map
              ("<prior>" . vertico-scroll-down)
              ("<next>" . vertico-scroll-up)
              ("<kp-prior>" . vertico-scroll-down)
              ("<kp-next>" . vertico-scroll-up))
  :custom
  (vertico-sort-function #'vertico-sort-history-alpha)
  :init
  (vertico-mode)
  :config
  ;; Make candidates clickable (vertico-mouse ships with vertico).
  (vertico-mouse-mode))

;; 2. The Search: Replaces Ivy fuzzy matching
(use-package orderless
  :custom
  (completion-styles '(orderless basic))
  (completion-category-overrides '((file (styles partial-completion))))
  (completion-pcm-leading-wildcard t))

;; 3. The Commands: Replaces Swiper and Counsel
;; Example configuration for Consult
(use-package consult
  ;; Replace bindings. Lazily loaded by `use-package'.
  :bind (;; C-c bindings in `mode-specific-map'
         ("C-c M-x" . consult-mode-command)
         ("C-c h" . consult-history)
         ("C-c k" . consult-kmacro)
         ("C-c m" . consult-man)
         ("C-c i" . consult-info)
         ([remap Info-search] . consult-info)
         ;; C-x bindings in `ctl-x-map'
         ("C-x M-:" . consult-complex-command)     ;; orig. repeat-complex-command
         ("C-x b" . consult-buffer)                ;; orig. switch-to-buffer
         ("C-x 4 b" . consult-buffer-other-window) ;; orig. switch-to-buffer-other-window
         ("C-x 5 b" . consult-buffer-other-frame)  ;; orig. switch-to-buffer-other-frame
         ("C-x t b" . consult-buffer-other-tab)    ;; orig. switch-to-buffer-other-tab
         ("C-x r b" . consult-bookmark)            ;; orig. bookmark-jump
         ("C-x p b" . consult-project-buffer)      ;; orig. project-switch-to-buffer
         ;; Custom M-# bindings for fast register access
         ("M-#" . consult-register-load)
         ("M-'" . consult-register-store)          ;; orig. abbrev-prefix-mark (unrelated)
         ("C-M-#" . consult-register)
         ;; Other custom bindings
         ("M-y" . consult-yank-pop)                ;; orig. yank-pop
         ("C-s" . consult-line)                    ;; orig. isearch-forward
         ;; M-g bindings in `goto-map'
         ("M-g e" . consult-compile-error)
         ("M-g r" . consult-grep-match)
         ("M-g f" . consult-flymake)               ;; Alternative: consult-flycheck
         ("M-g g" . consult-goto-line)             ;; orig. goto-line
         ("M-g M-g" . consult-goto-line)           ;; orig. goto-line
         ("M-g o" . consult-outline)               ;; Alternative: consult-org-heading
         ("M-g m" . consult-mark)
         ("M-g k" . consult-global-mark)
         ("M-g i" . consult-imenu)
         ("M-g I" . consult-imenu-multi)
         ;; M-s bindings in `search-map'
         ("M-s d" . consult-fd)
         ("M-s c" . consult-locate)
         ("M-s g" . consult-grep)
         ("M-s G" . consult-git-grep)
         ("M-s r" . consult-ripgrep)
         ("M-s l" . consult-line)
         ("M-s L" . consult-line-multi)
         ("M-s s" . isearch-forward)
         ("M-s k" . consult-keep-lines)
         ("M-s u" . consult-focus-lines)
         ;; Isearch integration
         ("M-s e" . consult-isearch-history)
         :map isearch-mode-map
         ("M-e" . consult-isearch-history)         ;; orig. isearch-edit-string
         ("M-s e" . consult-isearch-history)       ;; orig. isearch-edit-string
         ("M-s l" . consult-line)                  ;; needed by consult-line to detect isearch
         ("M-s L" . consult-line-multi)            ;; needed by consult-line to detect isearch
         ;; Minibuffer history
         :map minibuffer-local-map
         ("M-s" . consult-history)                 ;; orig. next-matching-history-element
         ("M-r" . consult-history))                ;; orig. previous-matching-history-element

  ;; The :init configuration is always executed (Not lazy)
  :init

  ;; Use Consult to select xref locations with preview
  (setopt xref-show-xrefs-function #'consult-xref
          xref-show-definitions-function #'consult-xref)

  ;; Configure other variables and modes in the :config section,
  ;; after lazily loading the package.
  :config

  ;; Optionally configure the narrowing key.
  ;; Both < and C-+ work reasonably well.
  (setopt consult-narrow-key "<") ;; "C-+"

  ;; Optionally make narrowing help available in the minibuffer.
  ;; You may want to use `embark-prefix-help-command' or which-key instead.
  ;; (keymap-set consult-narrow-map (concat consult-narrow-key " ?") #'consult-narrow-help)
  )

(use-package consult-gh
  :defer t
  :after consult)

(use-package consult-gh-embark
  :defer t
  :after consult-gh
  :config
  (consult-gh-embark-mode +1))

(use-package consult-gh-forge
  :defer t
  :after consult-gh
  :config
  (consult-gh-forge-mode +1))

(use-package consult-gh-nerd-icons
  :defer t
  :after (consult-gh nerd-icons)
  :config
  (consult-gh-nerd-icons-mode +1))

(use-package consult-magit
  :defer t
  :hook (magit-status-mode . consult-magit-record-repo)
  :init
  (bind-key "C-x C-g" #'consult-magit))

(use-package consult-ghostel
  :init
  (consult-ghostel-mode)
  :bind (("C-x m" . consult-ghostel)
         :map project-prefix-map
         ("m" . consult-ghostel-project)
         :map ghostel-semi-char-mode-map
         ("C-c h" . consult-ghostel-history)))


;; 4. Rich Meta-Information (Optional but highly recommended)
(use-package marginalia
  :init
  (marginalia-mode))

(use-package embark
  :demand t
  :custom
  (prefix-help-command #'embark-prefix-help-command)
  (eldoc-documentation-strategy #'eldoc-documentation-compose-eagerly)
  :bind
  (("C-." . embark-act)         ;; Replaces M-o from Ivy
   ("M-." . embark-dwim)        ;; "Do What I Mean" contextual action
   ("C-h B" . embark-bindings)) ;; Alternative to major-mode help

  :init
  (add-hook 'eldoc-documentation-functions #'embark-eldoc-first-target)

  ;; Add Embark to the mouse context menu.
  (add-hook 'context-menu-functions #'embark-context-menu 100)

  :config
  ;; Hide the mode line of the Embark live-reporting buffer
  (add-to-list 'display-buffer-alist
               '("\\*Embark Collect \\(Live\\|Completions\\)\\*"
                 (display-buffer-at-bottom)
                 (window-parameters (no-other-window . t))
                 (window-height . shrink-to-fit))))

;; Integrates Consult search buffers with Embark actions
(use-package embark-consult
  :hook
  (embark-collect-mode . consult-preview-at-point-mode))

(use-package embark-vc)

;; Corfu - modern completion UI that integrates with Vertico/Orderless
(use-package corfu
  :custom
  (corfu-auto t)
  (global-corfu-minibuffer nil)
  :init
  (global-corfu-mode)
  (corfu-mouse-mode)
  (corfu-popupinfo-mode)
  :config
  (keymap-unset corfu-map "RET"))

(use-package cape
  :bind ("C-c p" . cape-prefix-map)
  :init
  (add-hook 'completion-at-point-functions #'cape-dabbrev)
  (add-hook 'completion-at-point-functions #'cape-file)
  (add-hook 'completion-at-point-functions #'cape-elisp-block))

(use-package popper
  :demand t
  :bind (("C-`" . popper-toggle)
         ("M-`" . popper-cycle)
         ("C-M-`" . popper-toggle-type))
  :custom
  (popper-reference-buffers
   '("\\*Messages\\*"
     "\\*Warnings\\*"
     "Output\\*$"
     "\\*Async Shell Command\\*"
     help-mode
     compliation-mode
     vterm-mode))
  :config
  (popper-mode +1)
  (popper-echo-mode +1))

(use-package diff-hl
  :hook (magit-post-refresh . diff-hl-magit-post-refresh)
  :init
  (global-diff-hl-mode 1)
  :config
  (diff-hl-flydiff-mode 1))

;;;; UNIQUIFY
(require 'uniquify)
(setopt uniquify-buffer-name-style 'post-forward-angle-brackets)

;;;; FRAME AND WINDOW NAVIGATION

(windmove-default-keybindings 'meta)
(use-package ace-window
  :demand t
  :bind ("M-o" . ace-window)
  :custom
  ;; Jump to windows across all visible frames, replacing frame-tag.
  (aw-scope 'visible))

;;;; AI

(use-package ai-code
  :demand t
  :bind ("C-c i" . ai-code-menu)
  :config
  (ai-code-session-attention-mode 1)
  (with-eval-after-load 'magit
    (ai-code-magit-setup-transients)))

(use-package org
  :pin gnu
  :custom
  (org-replace-disputed-keys t)
  :bind (("C-c l" . org-store-link)
         ("C-c a" . org-agenda)
         ("C-c c" . org-capture)))

;;;; MISC

(setopt use-short-answers t)
(winner-mode 1)
(size-indication-mode 1)
(show-paren-mode 1)
(column-number-mode 1)
(setopt inhibit-startup-screen t)
(pixel-scroll-precision-mode 1)

;; Prefer horizontal split to vertical split.
(setopt split-height-threshold nil)
(setopt split-width-threshold 120)

(use-package hexl
  :ensure nil
  :commands (hexl-mode hexl-find-file hexlify-buffer)
  :custom
  (hexl-bits 8))

(defun close-and-kill-next-pane ()
  "If there are multiple windows, then close the other pane and kill the buffer in it also."
  (interactive)
  (other-window 1)
  (kill-this-buffer)
  (if (not (one-window-p))
      (delete-window)))

(bind-key "C-c x" #'close-and-kill-next-pane)

;; For GUI windows, try fonts
(defun my/set-preferred-font (frame)
  "Set the default font for FRAME if it is a graphical display"
  (with-selected-frame frame
    (when (display-graphic-p)
      (let ((font-name
             (cond
              ((member "JetBrainsMono Nerd Font" (font-family-list)) "JetBrainsMono Nerd Font-12")
              ((member "JetBrains Mono" (font-family-list)) "JetBrains Mono-12")
              ((member "Menlo" (font-family-list)) "Menlo-12")
              ((member "Cascadia Code" (font-family-list)) "Cascadia Code-12")
              ((member "DejaVu Sans Mono" (font-family-list)) "DejaVu Sans Mono-12")
              (t "Monospace-12"))))
        (set-frame-font font-name nil t)))))

(add-hook 'after-init-hook (lambda () (my/set-preferred-font (selected-frame))))
(add-hook 'after-make-frame-functions #'my/set-preferred-font)

(put 'downcase-region 'disabled nil)
(put 'upcase-region 'disabled nil)

;;;; MACOS GUI STUFF
(when (eq window-system 'ns)
  (use-package mac-pseudo-daemon
    :custom
    (confirm-kill-emacs #'yes-or-no-p)
    :config
    (mac-pseudo-daemon-mode 1))

  (when (getenv "EMACS_START_HIDDEN")
      (add-hook 'window-setup-hook (lambda () (ns-hide-emacs t))))

  (defun my/start-server-if-needed ()
    (require 'server)
    (unless (server-running-p)
      (server-start)))

  (add-hook 'emacs-startup-hook #'my/start-server-if-needed))

;;;; LOCAL SETUP
(load (expand-file-name "init-local.el" user-emacs-directory) 'noerror)

