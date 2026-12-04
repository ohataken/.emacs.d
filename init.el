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
  (completion-category-overrides '((file (styles partial-completion)))))

(use-package vertico-prescient
  :after vertico
  :custom
  (vertico-prescient-enable-filtering nil)
  (prescient-save-file (locate-user-emacs-file "tmp/prescient-save.el"))
  :config
  (vertico-prescient-mode t)
  (prescient-persist-mode t))

(use-package marginalia
  :config
  (marginalia-mode t))

(use-package consult
  :bind (("C-s" . consult-line)
         ("C-x b" . consult-buffer)))

(use-package consult-ghq)

(use-package embark
  :bind ("C-." . embark-act))

(use-package embark-consult
  :after (embark consult))

(use-package magit
  :init
  (setq magit-display-buffer-function #'magit-display-buffer-fullframe-status-v1))

(use-package dracula-theme
  :config
  (load-theme 'dracula t))

(use-package git-gutter
  :config
  (global-git-gutter-mode +1))

(setq create-lockfiles nil)
(setq make-backup-files nil)
(setq auto-save-default nil)
(setq auto-save-list-file-prefix nil)
(global-auto-revert-mode t)
(setq confirm-kill-emacs 'y-or-n-p)
(setq debug-on-error t)
(setq use-short-answers t)
(save-place-mode 1)
(setq custom-file (locate-user-emacs-file "tmp/custom.el"))
(setq recentf-auto-cleanup 'never)
(setq recentf-save-file (locate-user-emacs-file "tmp/recentf"))
(recentf-mode)
(setq transient-history-file (locate-user-emacs-file "tmp/transient-history.el"))
(setq save-place-file (locate-user-emacs-file "tmp/places"))
(setq project-list-file (locate-user-emacs-file "tmp/projects"))
(setq scroll-conservatively 101)
(setq scroll-margin 1)
(setq suggest-key-bindings t)
(setq js-indent-level 2)
(setq-default indent-tabs-mode nil)
(setq-default tab-width 2)
(setq-default truncate-lines t)
(setq inhibit-startup-screen t)
