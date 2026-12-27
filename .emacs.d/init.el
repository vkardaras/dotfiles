;;; init.el --- Vasilis init file -*- lexical-binding: t; -*-
;;
;;; Commentary:
;;; Vasilis' Emacs configuration
;;
;;; Code:

(setq custom-file (locate-user-emacs-file "custom.el"))
(load custom-file :no-error-if-file-is-missing)

;;; Set up the package manager

(require 'package)
(add-to-list 'package-archives '("melpa" . "https://melpa.org/packages/"))
(package-initialize)


(when (< emacs-major-version 29)
  (unless (package-installed-p 'use-package)
    (unless package-archive-contents
      (package-refresh-contents))
    (package-install 'use-package)))

(add-to-list 'display-buffer-alist
             '("\\`\\*\\(Warnings\\|Compile-Log\\)\\*\\'"
               (display-buffer-no-window)
               (allow-no-window . t)))

(require 'use-package-ensure)
(setq use-package-always-ensure t)
;;; Basic behaviour
;; Tab width
(setq-default tab-width 4)
(setq-default indent-tabs-mode nil)
(delete-selection-mode 1)    ;; You can select text and delete it by typing.

(electric-pair-mode 1)                   ; Turns on automatic parens pairing
(global-auto-revert-mode t)              ; Automatically show changes if the file has changed
(recentf-mode 1)
;; Save what you enter into minibuffer prompts
(setq history-length 10)
(savehist-mode 1)
;; Sane defaults
(save-place-mode 1)
(global-display-line-numbers-mode 1)     ; Display line numbers
(setq display-line-numbers-type 'relative)
(dolist (mode '(vterm-mode-hook
                term-mode-hook))
  (add-hook mode (lambda () (display-line-numbers-mode 0))))
(global-visual-line-mode t)              ; Enable truncated lines
(setq inhibit-startup-screen t)
(setq backup-directory-alist '((".*" . "~/.local/share/Trash/files")))
(xterm-mouse-mode 1)
;; Maximize a window temporarilly
(winner-mode 1)

;; copy paste
(use-package clipetty
  :bind ("M-w" . clipetty-kill-ring-save))

;; Search and Replace
;; Display a counter showing the number of the current and the other
;; matches.  Place it before the prompt, though it can be after it.
(setq isearch-lazy-count t)
(setq lazy-count-prefix-format "(%s/%s) ")
(setq lazy-count-suffix-format nil)

;; Make regular Isearch interpret the empty space as a regular
;; expression that matches any character between the words you give
;; it.
(setq search-whitespace-regexp ".*?")

;; Fonts
;(add-to-list 'default-frame-alist '(font . "JetBrains Mono-11"))
(add-to-list 'default-frame-alist '(font . "JetBrainsMono Nerd Font"))
(set-face-attribute 'font-lock-comment-face nil
  :slant 'italic)
(set-face-attribute 'font-lock-keyword-face nil
  :slant 'italic)
(setq-default line-spacing 0.12)
(setq org-hide-emphasis-markers t)   

(use-package modus-themes
  :ensure t
  :config
  (load-theme 'modus-vivendi-tinted :no-confirm-loading))

(use-package rainbow-mode
  :hook (emacs-lisp-mode text-mode lisp-mode))

;; Remember to do M-x and run `nerd-icons-install-fonts' to get the
;; font files.  Then restart Emacs to see the effect.
(use-package nerd-icons
  :ensure t)

(use-package nerd-icons-completion
  :ensure t
  :after marginalia
  :config
  (add-hook 'marginalia-mode-hook #'nerd-icons-completion-marginalia-setup))

(use-package nerd-icons-corfu
  :ensure t
  :after corfu
  :config
  (add-to-list 'corfu-margin-formatters #'nerd-icons-corfu-formatter))

(use-package nerd-icons-dired
  :ensure t
  :hook
  (dired-mode . nerd-icons-dired-mode))

(use-package treemacs-nerd-icons
  :config
  (setq treemacs-project-follow-mode t)
  (treemacs-nerd-icons-config))
(treemacs-follow-mode t)
(treemacs-project-follow-mode t)

;;; Configure the minibuffer and completions 

(use-package vertico
  :ensure t
  :hook
  (after-init . vertico-mode)
  :config
  (add-hook 'rfn-eshadow-update-overlay-hook #'vertico-directory-tidy))

(use-package marginalia
  :ensure t
  :hook (after-init . marginalia-mode))

(use-package orderless
  :ensure t
  :config
  (setq completion-styles '(orderless partial-completion basic)
        completion-category-defaults nil
        completion-category-overrides nil))
;;  (completion-category-overrides '((file (styles partial-completion))))

(use-package consult)

(use-package embark
  :bind (("C-." . embark-act)
         :map minibuffer-local-map
         ("C-c C-c" . embark-collect)
         ("C-c C-e" . embark-export)))

(use-package embark-consult)

(use-package savehist
  :ensure nil ; it is built-in
  :hook (after-init . savehist-mode))

(use-package corfu
  :custom
  (corfu-auto t)
  (corfu-auto-delay 0.1)
  (corfu-popupinfo-delay '(0.5 . 0.5))
  (corfu-count 14)
  (corfu-scroll-margin 4)
  ;; Have Corfu wrap around when going up
  (corfu-cycle t)
  (corfu-preselect-first t)
  (corfu-quit-at-boundary 'separator)
  ;; Enable Corfu only for certain modes. See also `global-corfu-modes'.
  ;; :hook ((prog-mode . corfu-mode)
  ;;        (shell-mode . corfu-mode)
  ;;        (eshell-mode . corfu-mode))
  :init
  (global-corfu-mode)
  (corfu-history-mode)
  ;; Allow Corfu to show help text next to suggested completion
  (corfu-popupinfo-mode)
  :config
  (add-hook 'eshell-mode-hook (lambda ()
				(setq-local corfu-auto nil
					    corfu-quit-at-boundary t
					    corfu-quit-no-match t)
				(corfu-mode))))

(use-package cape
  :demand t
  :init
  ;; Add `completion-at-point-functions', used by `completion-at-point'.
  (add-hook 'completion-at-point-functions #'cape-dabbrev)
  (add-hook 'completion-at-point-functions #'cape-file)
  (add-hook 'completion-at-point-functions #'cape-elisp-block))


;;; The file manager (Dired)

(use-package dired
  :ensure nil
  :commands (dired)
  :hook
  ((dired-mode . dired-hide-details-mode)
   (dired-mode . hl-line-mode))
  :config
  (setq dired-recursive-copies 'always)
  (setq dired-recursive-deletes 'always)
  (setq delete-by-moving-to-trash t)
  (setq dired-dwim-target t)
  (setq dired-guess-shell-alist-user
      '(("\\.\\(png\\|jpe?g\\|tiff\\)" "feh *" "xdg-open")
        ("\\.\\(mp[34]\\|m4a\\|ogg\\|flac\\|webm\\|mkv\\)" "mpv *" "xdg-open")
		(".*" "xdg-open"))))

(use-package dired-subtree
  :ensure t
  :after dired
  :bind
  ( :map dired-mode-map
    ("<tab>" . dired-subtree-toggle)
    ("TAB" . dired-subtree-toggle)
    ("<backtab>" . dired-subtree-remove)
    ("S-TAB" . dired-subtree-remove))
  :config
  (setq dired-subtree-use-backgrounds nil)
  ;; Refresh icons when inserting/removing subtree
  (defun my/nerd-icons-dired-refresh-after-subtree (&rest _)
    "Refresh `nerd-icons-dired` after expanding or collapsing subtrees."
    (when nerd-icons-dired-mode
      (nerd-icons-dired--refresh)))

  (advice-add 'dired-subtree-insert :after #'my/nerd-icons-dired-refresh-after-subtree)
  (advice-add 'dired-subtree-remove :after #'my/nerd-icons-dired-refresh-after-subtree))

(use-package dired-preview)

(use-package trashed
  :ensure t
  :commands (trashed)
  :config
  (setq trashed-action-confirmer 'y-or-n-p)
  (setq trashed-use-header-line t)
  (setq trashed-sort-key '("Date deleted" . t))
  (setq trashed-date-format "%Y-%m-%d %H:%M:%S"))

;; Verb
(use-package verb)

(add-to-list 'exec-path "/home/vasilis/.config/nvm/versions/node/v24.21.0/bin")
(setenv "PATH" (concat "/home/vasilis/.config/nvm/versions/node/v24.21.0/bin:" (getenv "PATH")))

;;; Spelling
;; flyspell
(dolist (hook '(text-mode-hook))
  (add-hook hook (lambda () (flyspell-mode 1))))
(dolist (hook '(change-log-mode-hook log-edit-mode-hook))
  (add-hook hook (lambda () (flyspell-mode -1))))

;; harper-ls
;; (use-package eglot
;;   :hook
;;   (text-mode . eglot-ensure)
;;   :config
;;   (add-to-list 'eglot-server-programs
;;                '(text-mode . ("harper-ls" "--stdio"))))

;; Vterm
(use-package vterm
  :ensure t
  :config
  (setq shell-file-name "/bin/zsh"
        vterm-max-scrollback 5000))

(use-package vterm-toggle
  :ensure t
  :after vterm
  :config
  (setq vterm-toggle-fullscreen-p nil)
  (setq vterm-toggle-scope 'project)
  (add-to-list 'display-buffer-alist
               '((lambda (buffer-or-name _)
                     (let ((buffer (get-buffer buffer-or-name)))
                       (with-current-buffer buffer
                         (or (equal major-mode 'vterm-mode)
                             (string-prefix-p vterm-buffer-name (buffer-name buffer))))))
                  (display-buffer-reuse-window display-buffer-at-bottom)
                  ;;(display-buffer-reuse-window display-buffer-in-direction)
                  ;;display-buffer-in-direction/direction/dedicated is added in emacs27
                  ;;(direction . bottom)
                  ;;(dedicated . t) ;dedicated is supported in emacs27
                  (reusable-frames . visible)
                  (window-height . 0.3))))

;; Terraform
(use-package terraform-mode
  :custom (terraform-indent-level 4)
  :config
  (defun my-terraform-mode-init ()
    (outline-minor-mode 1))
  (add-hook 'terraform-mode-hook 'my-terraform-mode-init))

;; kotlin
(use-package kotlin-mode
  :ensure t)

(add-hook 'kotlin-mode-hook #'eglot-ensure)

(let ((kotlin-bin (expand-file-name "~/.sdkman/candidates/kotlin/current/bin")))
  (add-to-list 'exec-path kotlin-bin)
  (setenv "PATH" (concat kotlin-bin ":" (getenv "PATH"))))

(with-eval-after-load 'eglot
  (add-to-list 'eglot-server-programs
               '((kotlin-mode kotlin-ts-mode) . ("kotlin-lsp" "--stdio"))))
(add-hook 'kotlin-mode-hook #'eglot-ensure)

;; python
(use-package python
  :ensure nil
  :custom
  (python-indent-offset 2))

(setq org-babel-python-command "python3")

(use-package yaml-mode)
(use-package groovy-mode)
(use-package dotenv-mode) ; unless installed from a package
(add-to-list 'auto-mode-alist '("\\.env\\..*\\'" . dotenv-mode)) ;; for optionally supporting additional file extensions such as `.env.test' with this major mode

(use-package markdown-mode
  :ensure t
  :mode ("README\\.md\\'" . gfm-mode)
  :init (setq markdown-command "multimarkdown")
  :bind (:map markdown-mode-map
         ("C-c C-e" . markdown-do)))
(setq markdown-command "/usr/bin/pandoc")

;; Latex
(use-package pdf-tools
  :config
  (pdf-tools-install))

(add-hook 'pdf-view-mode-hook #'pdf-view-roll-minor-mode)

(use-package tex
  :ensure nil
  :hook
  (LaTeX-mode . TeX-PDF-mode)
  (LaTeX-mode . turn-on-reftex)
  :config
  (setq TeX-auto-save t
        TeX-parse-self t
        TeX-source-correlate-mode t
        TeX-source-correlate-start-server t
        TeX-command-default "LatexMk")

  (add-to-list 'TeX-command-list
               '("LatexMk"
                 "latexmk -pdf -synctex=1 -interaction=nonstopmode %s"
                 TeX-run-TeX
                 nil
                 t))

  (setq TeX-view-program-selection
        '((output-pdf "PDF Tools"))))

(use-package auctex
  :ensure t
  :defer t)

;; Configure which key
(use-package which-key
  :init
    (which-key-mode 1)
  :config
  (setq which-key-side-window-location 'bottom
	  which-key-sort-order #'which-key-key-order-alpha
	  which-key-sort-uppercase-first nil
	  which-key-add-column-padding 1
	  which-key-max-display-columns nil
	  which-key-min-display-lines 6
	  which-key-side-window-slot -10
	  which-key-side-window-max-height 0.25
	  which-key-idle-delay 0.3
	  which-key-max-description-length 25
	  which-key-allow-imprecise-window-fit nil
	  which-key-separator " → " ))



;;; Org Mode
(use-package org
  :mode ("\\.org\\'" . org-mode)
  :config (define-key org-mode-map (kbd "C-c C-r") verb-command-map))
(require 'org-tempo)
(add-hook 'org-mode-hook (lambda ()
           (setq-local electric-pair-inhibit-predicate
                   `(lambda (c)
                      (if (char-equal c ?<) t (,electric-pair-inhibit-predicate c))))))
(add-hook 'org-mode-hook 'org-indent-mode)

(use-package org-modern
  :hook (after-init . global-org-modern-mode))

(use-package ob-mermaid)
(setq ob-mermaid-cli-path "mmdc")

(use-package ob-kotlin
  :ensure t)

;; images
(setq org-startup-with-inline-images t)
(setq org-image-actual-width nil)
;; (setq org-image-actual-width '(400))
;; (setq org-image-actual-width (/ (display-pixel-width) 2))

;; (use-package phscroll
;;   :hook (after-init . org-phscroll-mode)
;;   :config
;;   (setq org-startup-truncated nil))

;; eneble syntax highlighting
(setq org-src-fontify-natively t)

(setq org-src-lang-modes
      '(("typescript" . typescript-ts)
        ("json" . js-json)
        ("ts" . typescript-ts)
        ("tsx" . tsx-ts)))

;; Org babel
(org-babel-do-load-languages
 'org-babel-load-languages
 '((python . t)
   (js . t)
   (kotlin .t)
   (shell . t)))

(setq org-babel-default-header-args:python
      '((:results . "output")))
(setq org-babel-default-header-args:js
      '((:results . "output")))

(setq org-confirm-babel-evaluate nil)

(add-to-list 'load-path "~/.emacs.d/scripts/")

(require 'my-custom-functions)
(require 'keymaps)
(require 'programming)
