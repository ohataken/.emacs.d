;;; -*- lexical-binding: t; -*-

(make-directory (locate-user-emacs-file "tmp") t)
(setopt custom-file (locate-user-emacs-file "tmp/custom.el"))
(load custom-file t t)
(require 'package)
(add-to-list 'package-archives '("melpa" . "https://melpa.org/packages/") t)
(setopt use-package-always-ensure t)
(setopt create-lockfiles nil)
(setopt make-backup-files nil)
(setopt auto-save-default nil)
(setopt auto-save-list-file-prefix nil)
(setopt confirm-kill-emacs 'y-or-n-p)
(setopt use-short-answers t)
(setopt scroll-conservatively 101)
(setopt scroll-margin 1)
(setopt indent-tabs-mode nil)
(setopt tab-width 2)
(setopt truncate-lines t)
(setopt inhibit-startup-screen t)
(setopt xterm-set-window-title t)
(setopt frame-title-format "%b")
(load-theme 'modus-vivendi t)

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
  (transient-history-file (locate-user-emacs-file "tmp/transient-history.el"))
  (transient-values-file (locate-user-emacs-file "tmp/transient-values.el"))
  (transient-levels-file (locate-user-emacs-file "tmp/transient-levels.el")))

(use-package project
  :ensure nil
  :defer t
  :custom
  (project-list-file (locate-user-emacs-file "tmp/projects"))
  :config
  (add-to-list 'project-switch-commands '(magit-project-status "Magit" ?m) t))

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
         ("M-y" . consult-yank-pop)))

(use-package consult-ghq
  :custom
  (consult-ghq-find-function #'dired)
  :config
  (defun consult-ghq-magit-status ()
    "Select a ghq repository with consult and open `magit-status' on it."
    (interactive)
    (let ((consult-ghq-switch-project-function #'magit-status))
      (consult-ghq-switch-project))))

(use-package consult-zoxide)

(use-package embark
  :bind ("C-." . embark-act))

(use-package embark-consult
  :after (embark consult))

(use-package magit
  :defer t
  :custom
  (magit-display-buffer-function #'magit-display-buffer-fullframe-status-v1))

(use-package git-gutter
  :config
  (global-git-gutter-mode +1))

(setopt debug-on-error t)
(setopt js-indent-level 2)
