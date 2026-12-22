;;; init.el --- Main configuration  -*- lexical-binding: t -*-

;;; Commentary:
;; early-init.el runs first. functions.el and configurations.el hold helper
;; functions and editor-wide settings; witan.el holds the witan LSP client.
;; Packages load on first use unless they say :demand.

;;; Code:

;; Redirect Custom to an untracked file so Emacs never writes API keys,
;; theme hashes, or other machine-specific data into the tracked init.el.
(setq custom-file (locate-user-emacs-file "custom.el"))
(load custom-file :noerror :nomessage)

(add-hook 'emacs-startup-hook
          (lambda () (setq gc-cons-threshold (* 64 1024 1024))))
(add-function :after after-focus-change-function
              (lambda () (unless (frame-focus-state) (garbage-collect))))

;;; Package management

(setq tls-checktrust t
      gnutls-verify-error t
      straight-check-for-modifications nil
      straight-use-package-by-default t
      use-package-always-defer t)

(defvar bootstrap-version)
(let ((bootstrap-file (locate-user-emacs-file "straight/repos/straight.el/bootstrap.el"))
      (bootstrap-version 7))
  (unless (file-exists-p bootstrap-file)
    (with-current-buffer
        (url-retrieve-synchronously
         "https://raw.githubusercontent.com/radian-software/straight.el/develop/install.el"
         'silent 'inhibit-cookies)
      (goto-char (point-max))
      (eval-print-last-sexp)))
  (load bootstrap-file nil 'nomessage))
(require 'use-package)

(setq epg-pinentry-mode 'loopback)

(load (locate-user-emacs-file "functions") nil :nomessage)
(load (locate-user-emacs-file "configurations") nil :nomessage)

;;; Appearance

(use-package ef-themes
  :demand t
  :init
  (ef-themes-take-over-modus-themes-mode 1)
  :bind (("<f5>" . modus-themes-rotate)
         ("C-<f5>" . modus-themes-select)
         ("M-<f5>" . modus-themes-load-random))
  :config
  (setq modus-themes-mixed-fonts t
        modus-themes-italic-constructs t
        modus-themes-variable-pitch-ui t
        modus-themes-to-toggle '(ef-symbiosis ef-trio-light))
  (modus-themes-load-theme 'ef-symbiosis))

(use-package delight
  :demand t
  :config
  (delight '((global-whitespace-mode nil "whitespace")
             (subword-mode nil "subword")
             (flyspell-mode nil "flyspell"))))

(use-package whitespace
  :straight nil
  :init
  (setq whitespace-line-column 150
        whitespace-style '(face trailing empty lines-tail tab-mark))
  :hook ((after-init . global-whitespace-mode)
         ((markdown-mode org-mode) . (lambda ()
                                       (setq-local whitespace-style
                                                   '(face trailing empty tab-mark))))))

(use-package which-key
  :straight nil
  :delight
  :hook (after-init . which-key-mode))

;;; Windows, buffers and completion

(use-package ace-window
  :bind ("C-x o" . ace-window)
  :config (setq aw-keys '(?a ?s ?d ?f ?g ?h ?j ?k ?l)
                aw-scope 'frame))

(use-package winner
  :straight nil
  :hook (after-init . winner-mode))

(use-package perspective
  :demand t
  :custom (persp-mode-prefix-key (kbd "C-z"))
  :bind (:map perspective-map
              ("c" . persp-switch)
              ("k" . persp-kill)
              ("d" . persp-remove-buffer))
  :init (setq persp-state-default-file (locate-user-emacs-file "perspective_state.el"))
  :config (persp-mode))

(use-package helm
  :demand t
  :delight helm-mode
  :bind (("M-x" . helm-M-x)
         ("C-x C-f" . helm-find-files)
         ("C-x b" . helm-buffers-list))
  :config
  (setq helm-M-x-fuzzy-match t
        helm-buffers-fuzzy-matching t
        helm-completion-style 'emacs
        helm-move-to-line-cycle-in-source nil
        completion-styles '(basic partial-completion emacs22 initials))
  (helm-mode)
  (helm-autoresize-mode 1))

(use-package company
  :delight
  :hook (after-init . global-company-mode)
  :bind ("C-." . company-complete)
  :config
  (setq company-idle-delay 2
        company-tooltip-idle-delay 0.5
        company-minimum-prefix-length 1
        company-frontends '(company-pseudo-tooltip-unless-just-one-frontend-with-delay
                            company-echo-metadata-frontend
                            company-preview-if-just-one-frontend)
        company-search-regexp-function 'company-search-flex-regexp
        company-tooltip-maximum-width 80))

(use-package company-box
  :hook (company-mode . company-box-mode))

(use-package undo-tree
  :delight
  :hook (after-init . global-undo-tree-mode)
  :config
  (setq undo-tree-auto-save-history t
        undo-tree-enable-undo-in-region t
        undo-tree-visualizer-diff t
        undo-tree-visualizer-timestamps t
        undo-tree-history-directory-alist
        `(("." . ,(locate-user-emacs-file "undo-tree/")))))

;;; Projects and search

(use-package projectile
  :hook (after-init . projectile-mode)
  :bind-keymap ("C-c p" . projectile-command-map)
  :init (setq projectile-completion-system 'helm
              projectile-mode-line-prefix ""))

(use-package helm-projectile
  :hook (projectile-mode . helm-projectile-on))

(use-package ag)
(use-package helm-ag)
(use-package wgrep-ag)

(use-package flycheck-projectile
  :after projectile
  :bind (:map projectile-command-map
              ("C-c" . flycheck-projectile-list-errors)))

(use-package wdired
  :straight nil
  :custom (wdired-allow-to-change-permissions t))

(use-package treemacs
  :bind (("M-0"       . treemacs-select-window)
         ("C-x t 1"   . treemacs-delete-other-windows)
         ("C-x t t"   . treemacs)
         ("C-x t d"   . treemacs-select-directory)
         ("C-x t B"   . treemacs-bookmark)
         ("C-x t C-t" . treemacs-find-file)
         ("C-x t M-t" . treemacs-find-tag))
  :config
  (setq treemacs-expand-after-init t
        treemacs-follow-after-init t
        treemacs-hide-dot-git-directory t
        treemacs-litter-directories '("/node_modules" "/.venv")
        treemacs-no-delete-other-windows t)
  (treemacs-follow-mode t)
  (treemacs-filewatch-mode t)
  (treemacs-fringe-indicator-mode 'always)
  (treemacs-git-mode 'deferred))

(use-package treemacs-projectile
  :after (treemacs projectile)
  :demand t)

(use-package treemacs-magit
  :after (treemacs magit)
  :demand t)

(use-package treemacs-perspective
  :after (treemacs perspective)
  :demand t
  :config (treemacs-set-scope-type 'Perspectives))

;;; Git

;; Idle-loaded rather than on first use, so that emacsclient buffers opened by
;; `git commit' get git-commit-mode.
(use-package magit
  :defer 2
  :bind ("C-x g" . magit-status))

(use-package magit-delta
  :hook (magit-mode . magit-delta-mode))

(use-package forge
  :after magit
  :demand t)

(use-package git-link)

;;; Agents (ACP)

(use-package shell-maker
  :straight (:type git :host github :repo "xenodium/shell-maker" :files ("*.el")))

(defun my/agent-shell-command-config (identifier name command &rest params)
  "Agent config for an ACP agent that agent-shell doesn't ship.
IDENTIFIER is its symbol, NAME its display name, and COMMAND with
PARAMS starts it on stdio."
  (let ((prompt (concat name "> ")))
    (agent-shell-make-agent-config
     :identifier identifier
     :mode-line-name name
     :buffer-name name
     :shell-prompt prompt
     :shell-prompt-regexp prompt
     :welcome-function #'agent-shell-welcome-message
     :client-maker (lambda (buffer)
                     (agent-shell--make-acp-client :command command
                                                   :command-params params
                                                   :context-buffer buffer)))))

(defun my/agent-shell-pax-config ()
  "Pydantic AI's Pax."
  (my/agent-shell-command-config 'pax "Pax" "pax" "acp"))

(defun my/agent-shell-witan-config ()
  "Claude Code started through witan, which adds /task, /project and /ready."
  (my/agent-shell-command-config 'witan "Witan" "witan" "acp" "--agent" "claude"))

(defun my/agent-shell-start (config-maker)
  "Return a command that opens a new shell for CONFIG-MAKER's agent."
  (lambda ()
    (interactive)
    (require 'agent-shell)
    (agent-shell--dwim :config (funcall config-maker) :new-shell t)))

(defun my/agent-shell-data-directory (subdir)
  "Keep SUBDIR out of the project, where agent-shell would edit .gitignore.
Worktrees go beside the checkout, in <checkout>.worktrees/."
  (let ((project (directory-file-name (expand-file-name (agent-shell-cwd)))))
    (if (equal subdir "worktrees")
        (concat project ".worktrees")
      (expand-file-name (concat (string-replace "/" "!" project) "/" subdir)
                        (locate-user-emacs-file "agent-shell/")))))

(defvar-keymap my/agent-map
  :doc "Coding agents."
  "a" #'agent-shell
  "n" #'agent-shell-new-shell
  "o" #'agent-shell-toggle
  "b" #'agent-shell-switch-buffer
  "s" #'agent-shell-send-dwim
  "S" #'agent-shell-send-region-to
  "f" #'agent-shell-send-file
  "e" #'agent-shell-prompt-compose
  "t" #'agent-shell-new-worktree-shell
  "R" #'agent-shell-restore-all-sessions
  "c" (cons "claude" (my/agent-shell-start 'agent-shell-anthropic-make-claude-code-config))
  "p" (cons "pi" (my/agent-shell-start 'agent-shell-pi-make-agent-config))
  "x" (cons "pax" (my/agent-shell-start 'my/agent-shell-pax-config))
  "w" (cons "witan" (my/agent-shell-start 'my/agent-shell-witan-config))
  "d" (cons "codex" (my/agent-shell-start 'agent-shell-openai-make-codex-config)))
(keymap-global-set "C-c a" my/agent-map)

;; The autoloads for `agent-shell-new-worktree-shell' and
;; `agent-shell-restore-all-sessions' load only these files, which call into
;; agent-shell without requiring it.
(dolist (feature '(agent-shell-worktree agent-shell-session-restore))
  (with-eval-after-load feature (require 'agent-shell)))

(use-package agent-shell
  :commands (agent-shell-switch-buffer agent-shell-send-dwim agent-shell-send-region-to
                                       agent-shell-send-file)
  :config
  (setq agent-shell-agent-configs '(agent-shell-anthropic-make-claude-code-config
                                    my/agent-shell-pax-config
                                    agent-shell-pi-make-agent-config
                                    my/agent-shell-witan-config
                                    agent-shell-openai-make-codex-config
                                    agent-shell-github-make-copilot-config)
        agent-shell-preferred-agent-config '(preselect . claude-code)
        agent-shell-dot-subdir-function #'my/agent-shell-data-directory))

;;; Tree-sitter

(use-package treesit
  :straight nil
  :init
  ;; Emacs asks before building a missing grammar (`treesit-auto-install-grammar').
  ;; To move an installed one to a new version: M-x treesit-install-language-grammar.
  (setq treesit-language-source-alist
        '(
          (bash . ("https://github.com/tree-sitter/tree-sitter-bash" "v0.25.1"))
          (css . ("https://github.com/tree-sitter/tree-sitter-css" "v0.25.0"))
          (javascript . ("https://github.com/tree-sitter/tree-sitter-javascript" "v0.25.0"))
          (json . ("https://github.com/tree-sitter/tree-sitter-json" "v0.24.8"))
          (python . ("https://github.com/tree-sitter/tree-sitter-python" "v0.25.0"))
          (toml . ("https://github.com/tree-sitter/tree-sitter-toml" "v0.5.1"))
          (tsx . ("https://github.com/tree-sitter/tree-sitter-typescript" "v0.23.2" "tsx/src"))
          (typescript . ("https://github.com/tree-sitter/tree-sitter-typescript" "v0.23.2" "typescript/src"))
          (yaml . ("https://github.com/ikatyang/tree-sitter-yaml" "v0.5.0"))
          ))
  (setopt treesit-enabled-modes
          '(bash-ts-mode css-ts-mode js-ts-mode json-ts-mode python-ts-mode
                         toml-ts-mode tsx-ts-mode typescript-ts-mode yaml-ts-mode)))

;;; Languages

(use-package editorconfig
  :straight nil
  :delight
  :hook (after-init . editorconfig-mode))

(use-package flycheck
  :delight
  :hook (after-init . global-flycheck-mode)
  :config (setq-default flycheck-disabled-checkers '(python-pycompile python-pylint)))

(use-package dockerfile-mode)
(use-package hcl-mode)
(use-package markdown-mode)

(use-package jinja2-mode
  :mode ("\\.j2\\'" "\\.jinja\\'"))

(use-package yaml-mode
  :commands yaml-indent-line
  :hook ((yaml-mode yaml-ts-mode)
         . (lambda ()
             (setq-local electric-indent-mode nil
                         indent-line-function #'yaml-indent-line))))

(use-package sops
  :straight (:type git :host github :repo "djgoku/sops")
  :hook (after-init . global-sops-mode))

;;; Language servers

(defun my/python-server-commands ()
  "Run the project's own ruff and ty when its .venv has them.
Otherwise the uv-installed ones on PATH are used."
  (when-let* ((root (locate-dominating-file default-directory ".venv")))
    (pcase-dolist (`(,variable ,tool) '((lsp-ruff-server-command "ruff")
                                        (lsp-python-ty-clients-server-command "ty")))
      (let ((program (expand-file-name (concat ".venv/bin/" tool) root)))
        (when (file-executable-p program)
          (set (make-local-variable variable) (list program "server")))))))

(use-package lsp-mode
  :delight
  :commands (lsp lsp-deferred)
  :hook (((python-base-mode yaml-mode yaml-ts-mode bash-ts-mode hcl-mode
                            js-ts-mode typescript-ts-mode tsx-ts-mode)
          . lsp-deferred))
  :init
  ;; Before lsp-deferred, which reads the commands.
  (add-hook 'python-base-mode-hook #'my/python-server-commands -50)
  (setq lsp-keymap-prefix "C-;"
        ;; Only these clients load and only these servers start. In a Python
        ;; buffer that is ty for types and navigation, ruff for linting and
        ;; formatting, and witan beside them.
        lsp-client-packages '(lsp-ruff lsp-python-ty lsp-javascript)
        lsp-enabled-clients '(ty-ls ruff tsgo witan)
        ;; TypeScript 7 has no tsserver; its compiler is the language server.
        lsp-clients-tsgo-path "tsc"
        ;; One ruff per project, so each uses the version it pins.
        lsp-ruff-multi-root nil
        lsp-auto-guess-root t
        lsp-auto-register-remote-clients nil
        lsp-file-watch-threshold 15000
        lsp-idle-delay 0.5
        lsp-keep-workspace-alive nil
        lsp-semantic-tokens-enable t
        lsp-warn-no-matched-clients nil
        read-process-output-max (* 1024 1024))
  :bind-keymap ("C-;" . lsp-command-map)
  :config
  (dolist (directory '("[/\\\\]\\.?venv\\'" "[/\\\\]\\.claude\\'"
                       "[/\\\\]\\.worktrees\\'" "[/\\\\]\\.ruff_cache\\'"))
    (add-to-list 'lsp-file-watch-ignored-directories directory))
  ;; lsp-mode's capability table lists these requests under other names, so it
  ;; sends them to every server in the buffer. ty is ready first, and ruff exits
  ;; when one arrives before its own handshake is done.
  (dolist (method '("textDocument/semanticTokens/full"
                    "textDocument/semanticTokens/full/delta"
                    "textDocument/semanticTokens/range"))
    (add-to-list 'lsp-method-requirements
                 (list method :capability :semanticTokensProvider)))
  (load (locate-user-emacs-file "witan") nil :nomessage))

(use-package lsp-ui
  :hook (lsp-mode . lsp-ui-mode)
  :bind (:map lsp-command-map
              ("G i" . lsp-ui-imenu)
              ("G d" . lsp-ui-doc-show)
              ("G h" . lsp-ui-doc-hide)
              ("G f" . lsp-ui-doc-focus-frame)
              ("G u" . lsp-ui-doc-unfocus-frame))
  :config
  (setq lsp-ui-doc-position 'at-point
        lsp-ui-doc-alignment 'frame
        lsp-ui-doc-max-height 40
        lsp-ui-doc-show-with-cursor nil
        lsp-ui-doc-include-signature t
        lsp-ui-sideline-update-mode "line"
        lsp-ui-sideline-show-code-actions t
        lsp-ui-sideline-diagnostic-max-line-length 120))

(provide 'init)
;;; init.el ends here
