 ;; -*- lexical-binding: t; -*-
;;; init.el --- My emacs config -*- lexical-binding: t -*-

;;; Commentary: debian packages to install -> libtool-bin fzf cmake
;; debian apt command to run before evaluating the config file
;;
;; sudo apt update && sudo apt install -y git build-essential cmake libtool-bin libvterm-dev libpoppler-glib-dev libpoppler-private-dev zlib1g-dev libpng-dev imagemagick qrencode texlive-latex-recommended texlive-fonts-recommended texlive-latex-extra
;;
;; command to run for OpenBSD that installs dependencies
;;
;; doas pkg_add git cmake libtool libvterm poppler poppler-utils png ImageMagick qrencode autoconf%2.69 automake%1.15 texlive_base-2026 texlive_texmf-full-2026p0
;;
;; l-cli on github

;;; Code:

;; Initialize package system and add package archives
;; Melpa package repository
(require 'package)
(setq package-archives
      '(("gnu" . "https://elpa.gnu.org/packages/")
        ("melpa" . "https://melpa.org/packages/")))
(package-initialize)

;; Common Lisp
;; 1. Install SBCL (use package manager)
;; 2. Install QuickLisp
;; $ curl -o /tmp/ql.lisp http://beta.quicklisp.org/quicklisp.lisp
;; $ sbcl --no-sysinit --no-userinit --load /tmp/ql.lisp \
;;        --eval '(quicklisp-quickstart:install :path "~/.quicklisp")' \
;;       --eval '(ql:add-to-init-file)' \
;;       --quit
;; 3. Install Slime
;;  a. Run this below:
;;   $ sbcl --eval '(ql:quickload :quicklisp-slime-helper)' --quit
;;  b. Add this to init.el
;;   (load (expand-file-name "~/.quicklisp/slime-helper.el"))
;;   (setq inferior-lisp-program "sbcl")
(load (expand-file-name "~/.quicklisp/slime-helper.el"))
(setq inferior-lisp-program "sbcl")

;; EMACS SPECIFIC CONFIG

;; add custom written library directory
(add-to-list 'load-path (expand-file-name "~/emacs-config/lisp/"))

;; abbrev
(setq abbrev-file-name "~/.emacs.d/abbrev_defs")

;; font size
(set-face-attribute 'default nil :height 150)

;; org-mode
(org-babel-do-load-languages
 'org-babel-load-languages
 '((C . t)
   (sql . t)
   (haskell . t)))
(setq org-image-actual-width nil)

;; autocompletion on file searching in dired mode
(ido-mode 1)
(setq ido-show-dot-for-dired t) ;; enable entering current dir

;; Enable abbreviations (expandable macros basically)
(setq-default abbrev-mode t)

;; Remove annoying ass bell
(setq ring-bell-function 'ignore)

;; Remove tool-bar
(tool-bar-mode -1)
(menu-bar-mode -1)

;; Remove scrollbar
(scroll-bar-mode -1)

;; Add line number
(global-display-line-numbers-mode)

;; Set initial buffer to *scratch*
(setq initial-buffer-choice t)

;; USE-PACKAGES -------------------------

;; Ensure use-package is installed
;; Package manager
(unless (package-installed-p 'use-package)
  (package-refresh-contents)
  (package-install 'use-package))
(require 'use-package)

;; EMACS ESSENTIALS

;; Multiple cursor keybinds
(use-package multiple-cursors
  :ensure t
  :bind (("C-c n" . mc/mark-next-like-this)
	 ("C-c p" . mc/mark-previous-like-this)
	 ("C-c a" . mc/mark-all-like-this)))

(use-package magit
  :ensure t)
(setenv "GIT_AUTHOR_NAME" "WildSource")
(setenv "GIT_AUTHOR_EMAIL" "ilovetrap123@hotmail.com")
(setenv "GIT_COMMITTER_NAME" "WildSource")
(setenv "GIT_COMMITTER_EMAIL" "ilovetrap123@hotmail.com")

(use-package autothemer
  :ensure t)
(add-to-list 'custom-theme-load-path "~/.emacs.d/themes/")

(use-package vterm
  :ensure t)

(use-package consult
  :ensure t)

(use-package exec-path-from-shell
  :ensure t
  :init
  (setq exec-path-from-shell-arguments '("-i"))
  :config
  (exec-path-from-shell-initialize))

(use-package pdf-tools
  :ensure t
  :config
  (pdf-tools-install :no-query)
  (add-hook 'pdf-view-mode-hook (lambda () (display-line-numbers-mode -1))))

(use-package ivy-hoogle
  :ensure t
  :bind ("C-c h" . ivy-hoogle)
  :config
  (ivy-mode 1))

;; QUALITY OF LIFE
(use-package beacon
  :ensure t)
(beacon-mode 1)

;; M-x dionysos-fs-playlist
(use-package dionysos
  :ensure t)
(setq dionysos-backend 'vlc
      dionysos-notify-p t)

;; MAJOR MODES ---------------------------

(use-package eglot
  :ensure t
  :hook ((haskell-mode . eglot-ensure)
         (elm-mode . eglot-ensure))
  :config
  (setq eglot-confirm-server-edits nil))
(with-eval-after-load 'eglot
  (add-to-list 'eglot-server-programs
               '(elm-mode . ("elm-language-server" "--stdio"))))

(use-package web-mode
  :ensure t)

(use-package typescript-mode
  :ensure t)

(use-package angular-mode
  :ensure t)

(use-package haskell-mode
  :ensure t)

(use-package elm-mode
  :ensure t)

(use-package php-mode
  :ensure t)

(use-package markdown-mode
  :ensure t)

;; AESTHETICS  -----------------------

;; use-package with package.el:
(use-package dashboard
  :ensure t
  :config
  (dashboard-setup-startup-hook)
  (setq initial-buffer-choice 'dashboard-open))

(use-package nyan-mode
  :ensure t
  :config
  (nyan-mode 1))  ;; Enable nyan-mode

;; DERP ---------------------


;; CUSTOM ELISP PACKAGE DEPENDENCIES --------------

(use-package request
  :ensure t)

;; KEYBINDS -----------------

(global-set-key (kbd "C-c i") 'open-init)
(global-set-key (kbd "C-c h") 'ivy-hoogle)
(global-set-key (kbd "C-c t") 'toggle-switch-theme)
(global-set-key (kbd "C-c c") 'toggle-transparency)


;; CUSTOM COMMANDS ------------------------------------

(defun open-init ()
  (interactive)
  (find-file "~/emacs-config/init.el"))

;; transparency

(defun set-transparency (intensity)
  (setf (alist-get 'alpha-background default-frame-alist) intensity)
  (when (display-graphic-p)
    (set-frame-parameter nil 'alpha-background intensity)))

(defun automated-transparency ()
  "Enable transparency if on laptop otherwise, it's disabled"
  (interactive)
  (let* ((chassis (shell-command-to-string "echo $SHELL"))
	 (is-laptop (string-search "ksh" chassis)))
    (when is-laptop
      (enable-transparency)))) 

;; Takes a while to apply
(defun enable-transparency ()
  (interactive)
  (set-transparency 50)
  (setq transparency t)
  (message "Transparency enabled"))

;; Applies instantly
(defun disable-transparency ()
  (interactive)
  (set-transparency 100)
  (setq transparency nil)
  (message "Transparency disabled"))

(defcustom transparency nil
  "Represents if emacs is transparent or not"
  :type 'boolean)

(defun toggle-transparency ()
  (interactive)
  (if (symbol-value 'transparency)
      (disable-transparency)
    (enable-transparency)))

;; theme switch

(defcustom current-theme 'cyberpunk
  "Toggle between the automata and cyberpunk theme"
  :type 'symbol)

(defun set-automata-theme ()
  "Sets Emacs theme to automata"
  (load-theme 'automata t)
  (setq current-theme 'automata))

(defun set-cyberpunk-theme ()
  "Sets Emacs theme to cyberpunk"
  (load-theme 'cyberpunk t)
  (setq current-theme 'cyberpunk))

(defun toggle-switch-theme ()
  (interactive)
  (let* ((curr-theme (symbol-value 'current-theme)))
    (cond
     ((string-equal curr-theme "cyberpunk") (set-automata-theme))
     ((string-equal curr-theme "automata") (set-cyberpunk-theme)))))

;; STUFF TO RUN AND ENABLE
(automated-transparency)
(electric-pair-mode 1)

;; Load your theme — this should work if the file provides it
(set-cyberpunk-theme)


;; BELOW IS MANAGED BY EMACS ITSELF
(custom-set-variables
 ;; custom-set-variables was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 '(package-selected-packages
   '(angular-mode autothemer beacon consult dashboard dionysos elm-mode
		  exec-path-from-shell focus fzf haskell-mode
		  ivy-hoogle magit markdown-mode md4rd
		  multiple-cursors nyan-mode pdf-tools php-mode
		  request selectric-mode svelte-mode typescript-mode
		  vterm web-mode)))
(custom-set-faces
 ;; custom-set-faces was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 )
