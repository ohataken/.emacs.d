;;; -*- lexical-binding: t; -*-
(make-directory (locate-user-emacs-file "tmp") t)
(require 'package)
(add-to-list 'package-archives '("melpa" . "https://melpa.org/packages/") t)
(setopt use-package-always-ensure t)

(use-package vertico
  :config
  (vertico-mode t))

(use-package orderless
  :custom
  (completion-styles '(orderless basic))
  (completion-category-defaults nil)
  (completion-category-overrides '((file (styles partial-completion)))))

(use-package marginalia
  :config
  (marginalia-mode t))

(use-package consult
  :bind (("C-s" . consult-line)
         ("C-x b" . consult-buffer)
         ("M-y" . consult-yank-pop)
         ("M-g g" . consult-goto-line)
         ("M-g M-g" . consult-goto-line)
         ("M-g i" . consult-imenu)
         ("M-s r" . consult-ripgrep)))

(use-package consult-ghq)

(use-package consult-zoxide)

(use-package embark
  :bind ("C-." . embark-act))

(use-package embark-consult
  :after (embark consult))

(use-package magit
  :defer t
  :custom
  (magit-display-buffer-function #'magit-display-buffer-fullframe-status-v1))

(load-theme 'modus-vivendi t)

(use-package git-gutter
  :config
  (global-git-gutter-mode +1))

(use-package autorevert
  :ensure nil
  :config
  (global-auto-revert-mode t))

(use-package saveplace
  :ensure nil
  :custom
  (save-place-file (locate-user-emacs-file "tmp/places"))
  :config
  (save-place-mode 1))

(use-package recentf
  :ensure nil
  :custom
  (recentf-auto-cleanup 'never)
  (recentf-save-file (locate-user-emacs-file "tmp/recentf"))
  :config
  (recentf-mode))

(use-package savehist
  :ensure nil
  :custom
  (savehist-file (locate-user-emacs-file "tmp/savehist"))
  :config
  (savehist-mode 1))

(use-package transient
  :ensure nil
  :defer t
  :custom
  (transient-history-file (locate-user-emacs-file "tmp/transient-history.el")))

(use-package project
  :ensure nil
  :defer t
  :custom
  (project-list-file (locate-user-emacs-file "tmp/projects"))
  :config
  (add-to-list 'project-switch-commands '(magit-project-status "Magit" ?m) t))

(setq create-lockfiles nil)
(setq make-backup-files nil)
(setq auto-save-default nil)
(setq auto-save-list-file-prefix nil)
(setq confirm-kill-emacs 'y-or-n-p)
(setq debug-on-error t)
(setq use-short-answers t)
(setq custom-file (locate-user-emacs-file "tmp/custom.el"))
(load custom-file t t)
(setq scroll-conservatively 101)
(setq scroll-margin 1)
(setq js-indent-level 2)
(setq-default indent-tabs-mode nil)
(setq-default tab-width 2)
(setq-default truncate-lines t)
(setq inhibit-startup-screen t)
