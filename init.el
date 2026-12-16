;;; init.el --- Main init -*- lexical-binding: t -*-

;;; Commentary:

;;; Code:

(setq inhibit-startup-screen t)
(setq initial-scratch-message "")
(setq visible-bell t)

;; Ask before quitting — guards against accidental Cmd+Q (s-q) and C-x C-c.
(setq confirm-kill-emacs 'y-or-n-p)

(add-to-list 'load-path (expand-file-name "lisp" user-emacs-directory))

;; Package management — straight.el pins every package to a git SHA and
;; writes a lockfile (straight/versions/default.el) for reproducible installs.
;; Upgrades are manual (straight-pull-all + straight-freeze-versions), not
;; automatic, so a compromised MELPA recipe can't sneak in on next startup.
(defvar bootstrap-version)
(let ((bootstrap-file
       (expand-file-name
        "straight/repos/straight.el/bootstrap.el" user-emacs-directory))
      (bootstrap-version 7))
  (unless (file-exists-p bootstrap-file)
    (with-current-buffer
        (url-retrieve-synchronously
         "https://raw.githubusercontent.com/radian-software/straight.el/develop/install.el"
         'silent 'inhibit-cookies)
      (goto-char (point-max))
      (eval-print-last-sexp)))
  (load bootstrap-file nil 'nomessage))
(straight-use-package 'use-package)
(setq straight-use-package-by-default t)
(setq straight-built-in-pseudo-packages
      (append '(project xref) straight-built-in-pseudo-packages))

;; Auth
(setq auth-sources '("~/.authinfo"))

;; Modules
(require 'init-utils)
(require 'init-go)
(require 'init-c++)
(require 'init-org)
(require 'init-git)
(require 'init-rust)
(require 'init-zig)
(require 'init-scheme)
(require 'init-display)
(require 'init-eshell)
(require 'init-agent-shell)
(require 'init-keystroke-log)
(require 'init-focus-shield)
(require 'init-kube)
(require 'init-tatr)
(require 'init-jira)
(global-set-key (kbd "C-c z") #'my/focus-freeze)
(global-set-key (kbd "C-c Z") #'my/focus-thaw)

;; Org keybindings — global (work from anywhere)
(global-set-key (kbd "C-c a") #'org-agenda)
(global-set-key (kbd "C-c t") #'my/org-quick-task)
(global-set-key (kbd "C-c u") #'my/org-urgent-task)
(global-set-key (kbd "C-c s") #'my/org-standup)
(global-set-key (kbd "C-c m") #'my/org-meeting)
(global-set-key (kbd "C-c w") #'my/org-weekly-review)
(global-set-key (kbd "C-c R") #'my/org-capture-code-review)
(global-set-key (kbd "C-c D") #'my/org-capture-decision)
(global-set-key (kbd "C-c 1") #'my/org-one-on-one)
(global-set-key (kbd "C-c !") #'my/org-capture-incident)
(global-set-key (kbd "C-c T") #'my/org-timesheet)
(global-set-key (kbd "C-c E") #'my/org-energy-check)

;; Org keybindings — org-mode only (need cursor on a heading)
(with-eval-after-load 'org
  (define-key org-mode-map (kbd "C-c r") #'my/org-refile-to-today)
  (define-key org-mode-map (kbd "C-c d") #'my/org-done)
  (define-key org-mode-map (kbd "C-c i") #'my/org-start)
  (define-key org-mode-map (kbd "C-c p") #'my/org-pause)
  (define-key org-mode-map (kbd "C-c l") #'my/org-link-task)
  (define-key org-mode-map (kbd "C-c P") #'my/org-pomodoro)
  ;; Not C-c A: that is agent-shell everywhere, org buffers included.
  (define-key org-mode-map (kbd "C-c X") #'my/org-archive-done))

(with-eval-after-load 'org-agenda
  (define-key org-agenda-mode-map (kbd "C-c r") #'my/org-agenda-refile-to-today)
  (define-key org-agenda-mode-map (kbd "C-c d")
    (lambda () (interactive) (org-agenda-todo "DONE")))
  (define-key org-agenda-mode-map (kbd "C-c i")
    (lambda () (interactive) (org-agenda-todo "INPROCESS")))
  (define-key org-agenda-mode-map (kbd "C-c p")
    (lambda () (interactive) (org-agenda-todo "PAUSE"))))

(desktop-save-mode t)
(with-eval-after-load 'eglot
  (add-to-list 'desktop-minor-mode-table '(eglot--managed-mode nil)))

(require 'server)
(unless (server-running-p)
  (server-start))

(setq custom-file (expand-file-name "custom.el" user-emacs-directory))
(when (file-exists-p custom-file)
  (load custom-file))

(defalias 'list-buffers 'ibuffer)
(put 'upcase-region 'disabled nil)
(put 'downcase-region 'disabled nil)
(setq-default indent-tabs-mode nil)
(setq large-file-warning-threshold nil)
(setq project-vc-ignores '("vendor/" "node_modules/"))
(add-hook 'grep-mode-hook 'hl-line-mode)
(global-set-key (kbd "C-c c") 'compile)

(use-package exec-path-from-shell
  :if (memq window-system '(mac ns x))
  :config (exec-path-from-shell-initialize))

(setenv "USER" (user-real-login-name))

(setq user-full-name
      (with-temp-buffer
        (call-process "git" nil t nil "config" "--global" "user.name")
        (string-trim (buffer-string))))
(setq user-mail-address
      (with-temp-buffer
        (call-process "git" nil t nil "config" "--global" "user.email")
        (string-trim (buffer-string))))

(setq dired-use-ls-dired nil)
(windmove-default-keybindings 'meta)
(add-to-list 'image-types 'svg)

(savehist-mode 1)

;; Completion framework: vertico + orderless + marginalia + consult
(use-package vertico
  :init (vertico-mode))

(use-package orderless
  :custom
  (completion-styles '(orderless basic))
  (completion-category-overrides '((file (styles partial-completion)))))

(use-package marginalia
  :init (marginalia-mode))

(use-package consult
  :bind (("C-x b" . consult-buffer)
         ("M-g g" . consult-goto-line)
         ("M-s r" . consult-ripgrep)
         ("M-s l" . consult-line)))

;; Inline completion
(use-package corfu
  :custom
  (corfu-auto t)
  (corfu-auto-delay 0.2)
  (corfu-auto-prefix 2)
  :init (global-corfu-mode))

;; Tree-sitter
(setq treesit-font-lock-level 4)
(use-package treesit-auto
  :config
  (setq treesit-auto-install nil)
  (treesit-auto-add-to-auto-mode-alist 'all)
  (global-treesit-auto-mode)
  (run-with-idle-timer 2 nil
    (lambda ()
      (dolist (lang '(go c cpp rust zig python yaml toml json bash))
        (unless (treesit-language-available-p lang)
          (treesit-install-language-grammar lang))))))

;; Flymake (built-in)
(global-set-key (kbd "C-c e") 'flymake-goto-next-error)
(global-set-key (kbd "C-c o") 'flymake-goto-prev-error)

(setq trusted-content
      (list (file-name-as-directory
             (abbreviate-file-name (file-truename (locate-user-emacs-file "lisp/"))))))

(defun my/elisp-flymake-setup ()
  "Turn on Flymake in this config's own Emacs Lisp files.
Modules in lisp/ are byte-compiled; init.el gets checkdoc only, since
compiling it loads every module and the compile process would then
overwrite org-clock-save.el on exit."
  (when (and buffer-file-truename (trusted-content-p))
    (setq-local elisp-flymake-byte-compile-load-path load-path)
    (when (and user-init-file (file-equal-p buffer-file-truename user-init-file))
      (remove-hook 'flymake-diagnostic-functions #'elisp-flymake-byte-compile t))
    (flymake-mode)))
(add-hook 'emacs-lisp-mode-hook #'my/elisp-flymake-setup)

;; Eglot (built-in)
(with-eval-after-load 'eglot
  (define-key eglot-mode-map (kbd "C-c C-g") 'xref-find-definitions)
  (define-key eglot-mode-map (kbd "C-c C-r") 'xref-find-references)
  (define-key eglot-mode-map (kbd "C-c C-d") 'eldoc)
  (define-key eglot-mode-map (kbd "C-c C-a") 'eglot-code-actions)
  (define-key eglot-mode-map (kbd "C-c C-n") 'eglot-rename)
  (define-key eglot-mode-map (kbd "C-c C-f") 'xref-go-back)
  (define-key eglot-mode-map (kbd "C-c C-i") 'eglot-find-implementation)
  (push '((c++-mode c++-ts-mode c-mode c-ts-mode)
          "clangd" "--header-insertion=never")
        eglot-server-programs))

(setq eglot-events-buffer-config '(:size 0))

;; Force font-lock refresh after eglot connects (fixes missing syntax highlight)
(with-eval-after-load 'eglot
  (add-hook 'eglot-managed-mode-hook #'font-lock-ensure))

(setq-default eglot-workspace-configuration
              '(:gopls (:staticcheck t)
                :rust-analyzer (:check (:command "clippy"))))

;; Theme & Font
(use-package color-theme-sanityinc-solarized
  :config (load-theme 'sanityinc-solarized-light t))
(set-face-attribute 'default nil :font "Inconsolata" :height 180)

;; Locale
(require 'cyrillic-dvorak-programming)
(setq default-input-method "cyrillic-dvorak-programming")
(use-package reverse-im
  :config
  (reverse-im-activate "cyrillic-dvorak-programming")
  ;; reverse-im skips translations whose target char exists in the standard
  ;; layout (to avoid corrupting plain text input), so punctuation chords
  ;; on RussianWin (where physical / sends . and Shift+/ sends ,) aren't
  ;; auto-translated. Add them explicitly.
  (define-key function-key-map (kbd "C-.") (kbd "C-/"))
  (define-key function-key-map (kbd "C-,") (kbd "C-?")))

;; Misc
(use-package multiple-cursors
  :bind ("C-c C-*" . mc/mark-all-in-region-regexp))
(use-package dape
  :commands (dape dape-breakpoint-toggle)
  :config
  (setq dape-request-timeout 30))

;; External
(let ((f (expand-file-name "~/src/carp/lisp/agent.el")))
  (when (file-exists-p f) (load-file f)))

(let ((d (expand-file-name "~/src/eshboard")))
  (when (file-directory-p d)
    (add-to-list 'load-path d)
    (require 'eshboard nil t)
    (global-set-key (kbd "C-c k") #'eshboard)))

(defvar my/zmk-repo (expand-file-name (or (getenv "ZMK_REPO") "~/src/zmk-new_corne"))
  "Checkout of the eyelash_corne keymap repo; kbdtr.el lives in its kbdtr/.")

(let ((f (expand-file-name "kbdtr/kbdtr.el" my/zmk-repo)))
  (if (not (file-exists-p f))
      (display-warning 'kbdtr (format "%s is missing: no C-c K and C-c L" f))
    (load f nil t)
    (global-set-key (kbd "C-c K") #'kbdtr-find)
    (global-set-key (kbd "C-c L") #'kbdtr-layers)))

(add-hook 'emacs-startup-hook
          (lambda ()
            (message "Emacs ready in %.2f seconds with %d garbage collections."
                     (float-time (time-subtract after-init-time before-init-time))
                     gcs-done)
            (when (display-graphic-p)
              (run-with-idle-timer 1 nil (lambda () (org-agenda nil "d"))))))
;;; init.el ends here
