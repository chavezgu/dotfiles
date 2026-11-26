;; -*- lexical-binding: t; -*-
;; Requires
(require 'uniquify)
(require 'ansi-color)

;; Modes
(fido-vertical-mode t)
(menu-bar-mode -1)
(save-place-mode 1)
(show-paren-mode 1)
(savehist-mode 1)
(electric-pair-mode 1)
(column-number-mode 1)
(when (fboundp 'tool-bar-mode)
  (tool-bar-mode -1))

;; Autoloads and aliases
(setopt use-short-answers t)

;; Define variables
(setq save-interprogram-paste-before-kill t
      apropos-do-all t
      mouse-yank-at-point t
      require-final-newline t
      load-prefer-newer t
      backup-by-copying t
      frame-inhibit-implied-resize t
      uniquify-buffer-name-style 'forward
      indent-tabs-mode nil
      ediff-window-setup-function 'ediff-setup-windows-plain
      find-file-visit-truename t
      make-backup-files nil
      fill-column 80
      inhibit-startup-message t)

;; Finnish keyboard things
(global-set-key (kbd "M-;") 'beginning-of-buffer)
(global-set-key (kbd "M-ö") 'comment-dwim)
(global-set-key (kbd "M-:") 'end-of-buffer)
(global-set-key (kbd "M-ä") 'eval-expression)
(global-set-key (kbd "C--") 'undo)
(global-set-key (kbd "M--") 'hippie-expand)
(global-set-key (kbd "M-\"") 'mark-word)

;; Better global keybindings
(global-set-key (kbd "C-x C-b") 'ibuffer)
(global-set-key (kbd "M-z") 'zap-up-to-char)
(global-set-key (kbd "C-s") 'isearch-forward-regexp)
(global-set-key (kbd "C-r") 'isearch-backward-regexp)
(global-set-key (kbd "C-M-s") 'isearch-forward)
(global-set-key (kbd "C-M-r") 'isearch-backward)
(global-set-key (kbd "C-x C-k") 'kill-region)
(global-set-key (kbd "C-c C-k") 'kill-region)
(global-set-key (kbd "M-o") 'other-window)
(global-set-key (kbd "M-å") 'rotate-windows)

;; org-mode things
(global-set-key (kbd "C-c l") #'org-store-link)
(global-set-key (kbd "C-c a") #'org-agenda)
(global-set-key (kbd "C-c c") #'org-capture)
(global-set-key (kbd "C-c b") #'org-switchb)

;; Org-mode spellchecking configuration
;; Disabled: enchant-2 needs AUR deps, and I rarely write Finnish. Revisit if that changes.
;; (setq ispell-program-name "enchant-2")
;; (setq ispell-dictionary "fi")

;; Let's have this back:
(custom-set-faces
 '(default ((t (:family "Cascadia Mono" :foundry "unknown" :slant normal :weight normal :height 140 :width normal)))))

;; Some weird compilation thing, that should be part of emacs
(add-hook 'compilation-filter-hook 'ansi-color-compilation-filter)

;; Tango dark is decent and it's part of emacs
(load-theme 'tango-dark)

;; Use ripgrep
(setq xref-search-program 'ripgrep)

;; Some selection thing
(setopt xterm-extra-capabilities '(setSelection))

;; tree-sitter
(setopt treesit-auto-install-grammar 'ask)
(setopt treesit-enabled-modes '(python-ts-mode c-ts-mode c++-ts-mode rust-ts-mode))
(setq treesit-language-source-alist
      '((python "https://github.com/tree-sitter/tree-sitter-python")
        (cpp "https://github.com/tree-sitter/tree-sitter-cpp")
        (c "https://github.com/tree-sitter/tree-sitter-c")
        (rust "https://github.com/tree-sitter/tree-sitter-rust")))
(add-to-list 'major-mode-remap-alist '(c++-mode . c++-ts-mode))
(add-to-list 'major-mode-remap-alist '(c-mode . c-ts-mode))
(add-to-list 'major-mode-remap-alist '(rust-mode . rust-ts-mode))

;; Eglot configuration
(use-package eglot
  :ensure nil
  :hook ((python-ts-mode . eglot-ensure)
         (c-ts-mode . eglot-ensure)
         (c++-ts-mode . eglot-ensure)
         (rust-ts-mode . eglot-ensure)))

;; Packages
(use-package org
  :defer t
  :config
  (setq org-default-notes-file (concat org-directory "/notes.org")))

;; Non-preinstalled. Let's keep this as small as possible
(use-package corfu
  :ensure t
  :init
  (global-corfu-mode))

(use-package magit
  :ensure t)
