;;; init.el --- Basic Emacs config -*- lexical-binding: t; -*-

;;; Commentary:
;; Built-in Emacs only, plus magit.  Keep it small.

;;; Code:

(setq user-full-name "Owain Lewis"
      user-mail-address "owain@owainlewis.com")

;; Startup and files
(setq inhibit-startup-screen t
      initial-scratch-message nil
      ring-bell-function #'ignore
      use-short-answers t
      require-final-newline t
      create-lockfiles nil
      make-backup-files nil
      auto-save-default nil
      custom-file (expand-file-name "custom.el" user-emacs-directory))

(setq-default indent-tabs-mode nil
              tab-width 2)

(add-hook 'before-save-hook #'delete-trailing-whitespace)

;; UI
(load-theme 'modus-vivendi t)
(blink-cursor-mode -1)
(column-number-mode 1)
(delete-selection-mode 1)
(electric-pair-mode 1)
(global-auto-revert-mode 1)
(global-display-line-numbers-mode 1)
(show-paren-mode 1)

;; Built-in completion (which-key needs Emacs 30+)
(fido-vertical-mode 1)
(which-key-mode 1)
(savehist-mode 1)
(recentf-mode 1)
(save-place-mode 1)

;; Development (built-in)
(add-hook 'prog-mode-hook #'flymake-mode)
(global-set-key (kbd "M-n") #'flymake-goto-next-error)
(global-set-key (kbd "M-p") #'flymake-goto-prev-error)
(global-set-key (kbd "C-c p") #'project-find-file)

;; Packages
(require 'package)
(add-to-list 'package-archives '("melpa" . "https://melpa.org/packages/") t)
(package-initialize)

(unless (package-installed-p 'magit)
  (package-refresh-contents)
  (package-install 'magit))
(global-set-key (kbd "C-c g") #'magit-status)

(when (file-exists-p custom-file)
  (load custom-file))

;;; init.el ends here
