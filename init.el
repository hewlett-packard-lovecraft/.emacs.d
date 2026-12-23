;;; -*- lexical-binding: t; -*-
;;; init.el --- Howard's  config

;;; Commentary:
;; A basic config for editing Org files and LaTeX. Works on Windows.
;;
;;; Code:

(when custom-file
  (load custom-file 'noerror))

;; define custom functions early on so they still work if something breaks
(defun initel()
  "Open the Emacs init file for editing."
  (interactive)
  (find-file user-init-file))

(defun +elpaca-reload-package (package &optional allp)
  "Reload PACKAGE's features.
If ALLP is non-nil (interactively, with prefix), load all of its
features; otherwise only load ones that were already loaded.

This is useful to reload a package after upgrading it.  Since a
package may provide multiple features, to reload it properly
would require either restarting Emacs or manually unloading and
reloading each loaded feature.  This automates that process.

Note that this unloads all of the package's symbols before
reloading.  Any data stored in those symbols will be lost, so if
the package would normally save that data, e.g. when a mode is
deactivated or when Emacs exits, the user should do so before
using this command."
  (interactive
   (list (let ((elpaca-overriding-prompt "Reload package: "))
           (elpaca--read-queued))
         current-prefix-arg))
  ;; This finds features in the currently installed version of PACKAGE, so if
  ;; it provided other features in an older version, those are not unloaded.
  (when (yes-or-no-p (format "Unload all of %s's symbols and reload its features? " package))
    (let* ((package-name (symbol-name package))
           (package-dir (file-name-directory
                         (locate-file package-name load-path (get-load-suffixes))))
           (package-files (directory-files package-dir 'full (rx ".el" eos)))
           (package-features
            (cl-loop for file in package-files
                     when (with-temp-buffer
                            (insert-file-contents file)
                            (when (re-search-forward (rx bol "(provide" (1+ space)) nil t)
                              (goto-char (match-beginning 0))
                              (cadadr (read (current-buffer)))))
                     collect it)))
      (unless allp
        (setf package-features (seq-intersection package-features features)))
      (dolist (feature package-features)
        (ignore-errors
          ;; Ignore error in case it's not loaded.
          (unload-feature feature 'force)))
      (dolist (feature package-features)
        (require feature))
      (when package-features
        (message "Reloaded: %s" (mapconcat #'symbol-name package-features " "))))))


;; set settings before
(when (eq system-type 'windows-nt)
  (setq elpaca-queue-limit 12))


;; elpaca installer
(defvar elpaca-installer-version 0.12)
(defvar elpaca-directory (expand-file-name "elpaca/" user-emacs-directory))
(defvar elpaca-builds-directory (expand-file-name "builds/" elpaca-directory))
(defvar elpaca-sources-directory (expand-file-name "sources/" elpaca-directory))
(defvar elpaca-order '(elpaca :repo "https://github.com/progfolio/elpaca.git"
                              :ref nil :depth 1 :inherit ignore
                              :files (:defaults "elpaca-test.el" (:exclude "extensions"))
                              :build (:not elpaca-activate)))
(let* ((repo  (expand-file-name "elpaca/" elpaca-sources-directory))
       (build (expand-file-name "elpaca/" elpaca-builds-directory))
       (order (cdr elpaca-order))
       (default-directory repo))
  (add-to-list 'load-path (if (file-exists-p build) build repo))
  (unless (file-exists-p repo)
    (make-directory repo t)
    (when (<= emacs-major-version 28) (require 'subr-x))
    (condition-case-unless-debug err
        (if-let* ((buffer (pop-to-buffer-same-window "*elpaca-bootstrap*"))
                  ((zerop (apply #'call-process `("git" nil ,buffer t "clone"
                                                  ,@(when-let* ((depth (plist-get order :depth)))
                                                      (list (format "--depth=%d" depth) "--no-single-branch"))
                                                  ,(plist-get order :repo) ,repo))))
                  ((zerop (call-process "git" nil buffer t "checkout"
                                        (or (plist-get order :ref) "--"))))
                  (emacs (concat invocation-directory invocation-name))
                  ((zerop (call-process emacs nil buffer nil "-Q" "-L" "." "--batch"
                                        "--eval" "(byte-recompile-directory \".\" 0 'force)")))
                  ((require 'elpaca))
                  ((elpaca-generate-autoloads "elpaca" repo)))
            (progn (message "%s" (buffer-string)) (kill-buffer buffer))
          (error "%s" (with-current-buffer buffer (buffer-string))))
      ((error) (warn "%s" err) (delete-directory repo 'recursive))))
  (unless (require 'elpaca-autoloads nil t)
    (require 'elpaca)
    (elpaca-generate-autoloads "elpaca" repo)
    (let ((load-source-file-function nil)) (load "./elpaca-autoloads"))))
(add-hook 'after-init-hook #'elpaca-process-queues)
(elpaca `(,@elpaca-order))

;; end elpaca-installer
;; startup files

;; all windows stuff here
(when (eq system-type 'windows-nt)
  (elpaca-no-symlink-mode)

  (auto-revert-mode -1)

  (setq ;; shell stuff here
   w32-allow-system-shell t ; enables cmd.exe as shell
   ;; explicit-shell-file-name "C:/msys64/usr/bin/bash.exe"
   explicit-shell-file-name "C:\\Program Files\\Git\\bin\\bash.exe"
   shell-file-name explicit-shell-file-name)

  (setenv "SHELL" explicit-shell-file-name)

  (add-to-list 'exec-path "C:\\Program Files\\Git\\usr\\bin\\")
  ;; (add-to-list 'exec-path "C:/msys64/ucrt64/bin")
  ;; (add-to-list 'exec-path "C:/msys64/usr/bin")


  (setq save-interprogram-paste-before-kill 1 ; stop killing my clipboard, plz
                                        ; ghostscript on windows
                                        ; see https://www.emacswiki.org/emacs/docviewmode for details
        doc-view-ghostscript-program "c:/msys64/ucrt64/bin/gswin64c.exe"
                                        ; set curl location
        request-curl "c:/msys64/ucrt64/bin/curl.exe")
  (cond ((executable-find "aspell") ; spell-checking
         ;; (setq ispell-program-name "aspell")
         (setq ispell-extra-args '("--sug-mode=ultra" "--lang=en_CA")))))


(setq my/org-custom-file (expand-file-name "org.el" user-emacs-directory))

(add-hook 'elpaca-after-init-hook
          (lambda () (load my/org-custom-file 'noerror)))

;; load wsl, terminal file unless on Windows
;;

(unless (eq system-type 'windows-nt)
  ;; (setq my/wsl-t-custom-file (expand-file-name "wsl-t.el" user-emacs-directory))
  ;; (add-hook 'elpaca-after-init-hook (lambda () (load my/wsl-t-custom-file 'noerror)))
  ;; (setq my/customs-file (expand-file-name "customs.el" user-emacs-directory))
  ;; (add-hook 'elpaca-after-init-hook (lambda () (load my/customs-file 'noerror)))
  )


;; ;; use-package
;; Install use-package support
(elpaca elpaca-use-package
  ;; Enable use-package :ensure support for Elpaca.
  (elpaca-use-package-mode))


;;When installing a package used in the init file itself,
;;e.g. a package which adds a use-package key word,
;;use the :wait recipe keyword to block until that package is installed/configured.
;;For example:

;; Expands to: (elpaca evil (use-package evil :demand t))
;; (use-package evil :ensure t :demand t)

;;Turns off elpaca-use-package-mode current declaration
;;Note this will cause evaluate the declaration immediately. It is not deferred.
;;Useful for configuring built-in emacs features.

(use-package compat :ensure t)

(use-package benchmark-init :ensure t
  ;; :disabled
  :hook (elpaca-after-init-hook . benchmark-init/deactivate)
  :config
  ;; To disable collection of benchmark data after init is done.
  ;; (add-hook 'after-init-hook 'benchmark-init/deactivate)
  ;; (add-hook 'elpaca-after-init-hook 'benchmark-init/deactivate)
  )

;; ;; ;; emacs-builtins
(use-package emacs
  ;; global Emacs keybinds
  ;; :bind (("C->" . indent-rigidly-right-to-tab-stop)
  ;; ("C-<" . indent-rigidly-left-to-tab-stop))

  :custom
  ;; make sure C-a C-k deletes the whole line like dd in vim
  (kill-whole-line t)

  (mouse-drag-copy-region t)
  ;; ;; dape
  (window-sides-vertical t)

  ;; ;; corfu
  ;; TAB cycle if there are only few candidates
  (completion-cycle-threshold 5)
  (display-line-numbers-type 'relative)
  (column-number-mode 1)

  ;; Enable indentation+completion using the TAB key.
  ;; `completion-at-point' is often bound to M-TAB.
  (tab-always-indent 'complete)
  (tab-width 4)
  (indent-tabs-mode nil)

  ;; c/cpp
  (c-default-style "stroustrup")
  (c-basic-offset 4)

  ;; Emacs 30 and newer: Disable Ispell completion function.
  ;; Try `cape-dict' as an alternative.
  (text-mode-ispell-word-completion nil)

  ;; Hide commands in M-x which do not apply to the current mode.  Corfu
  ;; commands are hidden, since they are not used via M-x. This setting is
  ;; useful beyond Corfu.
  (read-extended-command-predicate #'command-completion-default-include-p)

  :config
  (setq mouse-drag-copy-region t)

  ;; emacs-fu: don t indent inside of C++ namespaces
  ;; http://brrian.tumblr.com/post/9018043954/emacs-fu-dont-indent-inside-of-c-namespaces
  (with-eval-after-load 'cc-mode
    (c-set-offset 'innamespace 0))

  ;; line numbers
  ;; (global-display-line-numbers-mode 1) # instead use hook
  (setq display-line-numbers-type 'relative)


  ;; autoreload buffers
  (unless (eq system-type 'windows-nt)
    (add-hook 'after-init-hook 'global-auto-revert-mode))


  ;; replace sound with flash
  (setq visible-bell t)

  ;; to disable all sounds including flash
  (setq ring-bell-function 'ignore)

  ;; other defaults https://www.patrickdelliott.com/emacs.d/
  (setq enable-recursive-minibuffers t)

  (setq backup-by-copying t)

  (setq sentence-end-double-space nil)

  (setq show-trailing-whitespace t) ;; self-explanatory

  (setq user-full-name "Hao Ming Xia ") ;; my details
  (setq user-mail-address "hx2314@nyu.edu")

  (defalias 'yes-or-no-p 'y-or-n-p) ;; life is too short

  (setq indent-tabs-mode nil) ;; no tabs

  ;; Keep backup and auto-save files in separate directories.
  (let ((backup-directory (expand-file-name "backups/" user-emacs-directory))
        (auto-save-directory (expand-file-name "auto-save/" user-emacs-directory)))
    (make-directory backup-directory t)
    (make-directory auto-save-directory t)
    (setq backup-directory-alist `((".*" . ,backup-directory))
          auto-save-file-name-transforms `((".*" ,auto-save-directory t))
          auto-save-list-file-prefix
          (expand-file-name ".saves-" auto-save-directory)))

  (setq create-lockfiles nil) ;; no need to create lockfiles

  ;; Use UTF-8 for file contents, with platform-native line endings for local
  ;; files: CRLF/DOS on Windows, LF/Unix otherwise
  ;; TRAMP files are forced to `utf-8-unix' in the TRAMP section below
  (setq-default buffer-file-coding-system
                (if (eq system-type 'windows-nt) 'utf-8-dos 'utf-8-unix))

  ;; On non-Windows platforms, use UTF-8 for terminal/font rendering and
  ;; keyboard input so CJK characters display and encode properly.  Do not
  ;; force UTF-8 on Windows (see
  ;; https://www.reddit.com/r/emacs/comments/siuvpu/comment/hvergqr/).
  (unless (eq system-type 'windows-nt)
    (set-charset-priority 'unicode)
    (set-language-environment "UTF-8")
    (prefer-coding-system 'utf-8-unix)
    (set-default-coding-systems 'utf-8-unix)
    (set-terminal-coding-system 'utf-8-unix)
    (set-keyboard-coding-system 'utf-8-unix)
    (set-selection-coding-system 'utf-8)
    (setq locale-coding-system 'utf-8))

  (setq custom-safe-themes t)            ; trust installed themes
  (setq enable-local-variables t)        ; prompt before applying unsafe local variables

  (setq delete-by-moving-to-trash t) ;; use trash-cli rather than rm when deleting files.
  (setq dired-mouse-drag-files t)                   ;; mouse support
  (setq mouse-drag-and-drop-region-cross-program t) ;; mouse suport

  ;; less noise when compiling elisp
  (setq byte-compile-warnings '(not free-vars unresolved noruntime lexical make-local))
  (setq native-comp-async-report-warnings-errors nil)
  (setq load-prefer-newer t)

  (show-paren-mode t)
  (put 'suspend-frame 'disabled t) ;; disable confusing suspend in GUI mode)

  ;; server stuff here
  (setq select-enable-clipboard t)
  (setq select-enable-primary t)

  ;; performance https://emacsredux.com/
  (setq-default bidi-display-reordering 'left-to-right
                bidi-paragraph-direction 'left-to-right)
  (setq bidi-inhibit-bpa t)

  (setq redisplay-skip-fontification-on-input t) ;; no syntax highlight when typing

  ;; disable cursor in non highlighted window
  (setq-default cursor-in-non-selected-windows nil)
  (setq highlight-nonselected-windows nil)

  ;; save (system) clipboard into kill ring before kill
  (setq save-interprogram-paste-before-kill t)

  (setq kill-do-not-save-duplicates t)

  (setq reb-re-syntax 'string)
  (setq ffap-machine-p-known 'reject)

  (setq window-combination-resize t)

  (setq help-window-select t)
  (setq set-mark-command-repeat-pop t)


  ;; non-daemon GUI settings (daemon handled by wsl-t.el)
  (when (daemonp) (menu-bar-mode -1)) ;; looks gross on lucid

  (defvar my/preferred-fonts
    (cond
     ((eq system-type 'windows-nt)
      '(("Iosevka NFM" . 12)
        ("Iosevka Charon Mono" . 12)
        ("Consolas" . 12)))
     ((and (eq system-type 'gnu/linux) (getenv "WSLENV"))
      '(("Iosevka Nerd Font Mono" . 12)
        ("Monospace" . 12)))
     ((eq system-type 'gnu/linux)
      '(("Iosevka Nerd Font Mono" . 14)
        ("Monospace" . 14))))
    "Font family and point size candidates for the current platform.")

  (defun my/first-available-font (fonts)
    "Return the font name for the first available family in FONTS."
    (cl-loop for (family . size) in fonts
             when (find-font (font-spec :family family))
             return (format "%s-%d" family size)))

  (when-let* ((font (my/first-available-font my/preferred-fonts)))
    (setf (alist-get 'font default-frame-alist) font)
    (when (display-graphic-p)
      (set-frame-font font nil (list (selected-frame)))))

  (when (eq system-type 'windows-nt)
    (setq scroll-step 1)
    (setq scroll-conservatively 101)
    (setq scroll-margin 0)
    (pixel-scroll-precision-mode 1)
    )

  (unless (eq system-type 'windows-nt)
    (xterm-mouse-mode 1))


  :hook (
         (after-save . executable-make-buffer-file-executable-if-script-p)
         (prog-mode . context-menu-mode)
         (conf-mode . context-menu-mode)
         (text-mode . context-menu-mode)
         ((conf-mode prog-mode) . display-line-numbers-mode)
         ((conf-mode prog-mode) . hl-line-mode)))




(use-package windmove
  :ensure nil
  :bind*  ;; star in :bind* which overrides any other bindings in other modes
  (("M-<left>" . windmove-left)
   ("M-<right>" . windmove-right)
   ("M-<up>" . windmove-up)
   ("M-<down>" . windmove-down))
  ;; :init
  ;; (windmove-default-keybindings)
  )


(use-package whitespace :ensure nil
  :diminish (global-whitespace-mode whitespace-mode) ; Hide from modeline
  :hook (
         ((prog-mode conf-mode) . whitespace-mode)
         (before-save . whitespace-cleanup)
         )
  :init
  (setq
   whitespace-style
   '(face ; viz via faces
     trailing ; trailing blanks visualized
     lines-tail ; lines beyond
                                        ; whitespace-line-column
     space-before-tab
     space-after-tab
     newline ; lines with only blanks
     indentation ; spaces used for indent
                                        ; when config wants tabs
     empty ; empty lines at beginning or end
     )
   whitespace-line-column 100 ; column at which
                                        ; whitespace-mode says the line is too long
   )

  )


(use-package paren-face :ensure t
  :disabled)


(use-package saveplace :ensure nil
  :config
  ;; restore the last cursor location of opened files
  (advice-add 'save-place-find-file-hook :after
              (lambda (&rest _)
                (when buffer-file-name (ignore-errors (recenter)))))
  :hook (elpaca-after-init . save-place-mode))

(use-package savehist
  :custom
  (savehist-additional-variables '(search-ring regexp-search-ring))
  :hook (elpaca-after-init . savehist-mode))

;; terminal copy
(use-package clipetty :ensure t
  :unless (eq system-type 'windows-nt)
  :hook (elpaca-after-init . global-clipetty-mode))

(use-package xclip :ensure t
  :unless (eq system-type 'windows-nt)
  ;; :config
  ;; (xclip-mode 1)
  :hook (tty-setup . xclip-mode))

;; gui get path from shell
;; (use-package exec-path-from-shell
;;   :ensure t
;;   :if (and (display-graphic-p) (memq window-system '(mac ns x)))
;;   :hook (elpaca-after-init . exec-path-from-shell-initialize))

(use-package electric
  :demand t
  :ensure nil
  ;; :custom
  ;; (electric-pair-preserve-balance nil)
  :init
  (electric-pair-mode +1) ;; automatically insert closing parens
  ) ;; more annoying than useful


(use-package timeclock :ensure nil
  :init
  (setq timeclock-mode-line-display t)
  )

(use-package diminish :ensure t)

(use-package desktop
  :ensure nil
  :disabled
  :hook
  (elpaca-after-init-hook
   . (lambda ()
       (desktop-save-mode 1) ; Enable the mode right before
       (let ((key "--no-desktop"))
         (when (member key command-line-args)
           (setq command-line-args (delete key command-line-args))
           (desktop-save-mode 0)))
       (when desktop-save-mode
         (desktop-read)
         (setq inhibit-startup-screen t)))))

(use-package avy :ensure t
  :bind (("C-'" . avy-goto-char-2)
         ("C-:" . avy-goto-char)
         ;; ("M-g l" . avy-goto-line) ;; consult-line
         ("M-g w" . avy-goto-word-1)
         ;; ("M-g e" . avy-goto-word 0) ;; conflicts with consult-compile-error
         ("M-s M-s" . avy-goto-char-timer)
         ( "C-c C-j" . avy-resume ))
  :init
  (with-eval-after-load 'isearch
    (keymap-set isearch-mode-map "C-'" #'avy-isearch))
  )

;; (use-package evil
;;   :demand t
;;   :ensure t
;;   :bind (("<escape>" . keyboard-escape-quit))
;;   :init
;;   (setq evil-respect-visual-line-mode t) ;; respect visual lines

;;   (setq evil-search-module 'isearch) ;; use emacs' built-in search functionality.
;;   ;; (setq evil-search-module 'evil-search) ;; allows for using cgn

;;   (setq evil-want-keybinding nil)
;;   (setq evil-want-minibuffer t)
;;   ;; no vim insert bindings
;;   (setq evil-disable-insert-state-bindings t)

;;   (setq evil-undo-system 'undo-redo) ;; built-in, C-r for redo and u for undo
;;   :config
;;   ;; set the initial state for some kinds of buffers.
;;   (evil-set-initial-state 'messages-buffer-mode 'normal)
;;   ;; (evil-set-initial-state 'dashboard-mode 'normal)
;;   ;; buffers in which I want to immediately start typing should be in 'insert' state by default.
;;   ;; (evil-set-initial-state 'eshell-mode 'insert)
;;   (evil-set-initial-state 'eat-mode 'emacs)
;;   (evil-set-initial-state 'magit-diff-mode 'insert)



;;   (with-eval-after-load 'evil-maps ; avoid conflict with corfu tooltip selection
;;     (define-key evil-insert-state-map (kbd "C-n") nil)
;;     (define-key evil-insert-state-map (kbd "C-p") nil))

;;   (evil-mode t))

;; ;;; Vim Bindings Everywhere else
;; (use-package evil-collection
;;   :ensure t
;;   :after evil
;;   :custom
;;   (evil-collection-setup-minibuffer t)
;;   (evil-want-integration t)
;;   (with-eval-after-load 'flymake (evil-collection-flymake-setup))
;;   :config(evil-collection-init))

;; ;; vim-commentary for Emacs
;; ;; (Use gcc to comment out a line, gc to comment out the target of a motion
;; ;; (for example, gcap to comment out a paragraph), gc in visual mode to comment out the selection etc.)

;; (use-package evil-commentary
;;   :ensure t
;;   :diminish
;;   :config (evil-commentary-mode +1))

;; (use-package evil-goggles
;;   :ensure t
;;   :config
;;   (evil-goggles-mode)

;;   ;; optionally use diff-mode's faces; as a result, deleted text
;;   ;; will be highlighed with `diff-removed` face which is typically
;;   ;; some red color (as defined by the color theme)
;;   ;; other faces such as `diff-added` will be used for other actions
;;   (evil-goggles-use-diff-faces))

;; ;; https://howardabrams.com/hamacs/ha-evil.html#orgf9898ca
;; (use-package evil-surround
;;   :ensure t
;;   :config
;;   (defun evil-surround-elisp ()
;;     (push '(?\` . ("`" . "'")) evil-surround-pairs-alist))
;;   (defun evil-surround-org ()
;;     (push '(?\" . (" " . " ")) evil-surround-pairs-alist)
;;     (push '(?\' . (" " . " ")) evil-surround-pairs-alist)
;;     (push '(?b . ("*" . "*")) evil-surround-pairs-alist)
;;     (push '(?* . ("*" . "*")) evil-surround-pairs-alist)
;;     (push '(?i . ("/" . "/")) evil-surround-pairs-alist)
;;     (push '(?/ . ("/" . "/")) evil-surround-pairs-alist)
;;     (push '(?= . ("=" . "=")) evil-surround-pairs-alist)
;;     (push '(?~ . ("~" . "~")) evil-surround-pairs-alist))

;;   (global-evil-surround-mode 1)

;;   :hook
;;   (org-mode . evil-surround-org)
;;   (emacs-lisp-mode . evil-surround-elisp))

;; (use-package evil-snipe :ensure t
;;   :hook (magit-mode-hook . turn-off-evil-snipe-override-mode)
;;   :general
;;   (general-def '(normal motion) ;; needs a special override for some reason
;;     "s" 'evil-snipe-s
;;     "S" 'evil-snipe-S)
;;   ;; (general-def '(normal motion) ;; needs a special override for some reason
;;   ;;   "s" 'evil-snipe-s
;;   ;;   "S" 'evil-snipe-S)

;;   :config
;;   (setq evil-snipe-scope 'whole-visible)
;;   (setq evil-snipe-smart-case t)
;;   (evil-snipe-mode +1)
;;   (evil-snipe-override-mode 1))

(use-package vundo
  :ensure t
  :bind ("C-x u" . vundo))

(use-package highlight-numbers
  :ensure t
  :hook (prog-mode . highlight-numbers-mode))

(use-package highlight-escape-sequences
  :ensure t
  :hook (prog-mode . hes-mode))

(use-package super-save
  :ensure t
  :defer t
  :config
  ;; automatically save buffers associated with files on buffer switch
  ;; and on windows switch
  ;; add integration with ace-window
  (add-to-list 'super-save-triggers 'ace-window)
  ;; (super-save-mode +1)
  :hook (elpaca-after-init
         . (lambda () (run-with-idle-timer 1 nil #'super-save-mode 1)))
  :diminish super-save-mode)

(use-package project :ensure nil
  :preface
  (defun my-vc-off-if-remote ()
    (if (file-remote-p (buffer-file-name))
        (setq-local vc-handled-backends nil)))
  :custom
  ;; (project-mode-line t)
  (vc-handled-backends '(Git))
  (project-vc-extra-root-markers '(".project" "go.mod"))

  :hook (find-file . my-vc-off-if-remote)
  ;; :general
  ;; ;; assign built-in project.el bindings a new prefix
  ;; (my/leader-keys "p" '(:keymap project-prefix-map :wk "project"))
  )



(use-package tab-bar :ensure nil
  :unless (eq system-type 'windows-nt)
  :custom
  (tab-bar-show 1)                      ;; hide bar if <= 1 tabs open
  (tab-bar-close-button-show nil)       ;; hide tab close / X button
  (tab-bar-new-tab-choice "*scratch*");; buffer to show in new tabs
  (tab-bar-tab-hints t)                 ;; show tab numbers
  (tab-bar-format '(tab-bar-format-tabs tab-bar-separator))
  (tab-bar-select-tab-modifiers '(meta)) ;; Alt + 1-9 to switch tabs
  (tab-bar-height 30)
  :custom-face
  (tab-bar ((t (:font "Iosevka NF" :height 100))))
  )


(use-package project-x
  :unless (eq system-type 'windows-nt)
  :ensure (:host github :repo "karthink/project-x")
  ;; :ensure t
  :after project
  :custom
  (project-x-local-identifier '(".project"))
  (project-x-auto-save-delay 5)
  (project-x-save-extra-buffers t)
  :config
  (setq project-prompter #'project-x--project-prompt)
  (project-x-mode 1)
  (project-x-tabs-mode 1)

  )

;; Basic Cheat Sheet for project-x
;; Since your project workflow and tabs are now unified under C-x p, here are the main keys you gain:
;;     C-x p p: Switch project (automatically creates or switches to the tab and restores window state)
;;     C-x p w: Save current window layout manually to the project
;;     C-x p J: Reload the last saved window layout for the current project
;;     C-x p r: Rename current session (automatically renames the active tab to match)
;;     C-x p l s: Save current layout as a named sub-layout (e.g. "debugging" or "review")
;;     C-x p l l: Switch between saved sub-layouts for the current project

;; (use-package project-x :ensure t
;;   ;; :ensure (:host github :repo "karthink/project-x")
;;   :config
;;   (setq project-x-local-identifier '(".project"))
;;   (setq project-x-save-interval 600)    ;Save project state every 10 min
;;   (project-x-mode 1))

;; Corfu for auto-completion
(use-package corfu
  :ensure t
  ;; Optional customizations
  :custom

  (corfu-cycle t)                ;; Enable cycling for `corfu-next/previous'
  (corfu-quit-at-boundary nil)   ;; Never quit at completion boundary
  (corfu-quit-no-match nil)      ;; Never quit, even if there is no match
  ;; (corfu-preview-current nil)    ;; Disable current candidate preview
  (corfu-preselect 'prompt)      ;; Preselect the prompt
  (corfu-on-exact-match 'insert) ;; Configure handling of exact matches

  ;; Enable Corfu only for certain modes. See also `global-corfu-modes'.
  ;; :hook ((prog-mode . corfu-mode)
  ;;        (shell-mode . corfu-mode)
  ;;        (eshell-mode . corfu-mode))

  :init
  ;; Recommended: Enable Corfu globally.  Recommended since many modes provide
  ;; Capfs and Dabbrev can be used globally (M-/).  See also the customization
  ;; variable `global-corfu-modes' to exclude certain modes.
  (global-corfu-mode)

  ;; Enable optional extension modes:
  (corfu-history-mode)
  (corfu-popupinfo-mode)

  :config
  (setq corfu-auto t
        corfu-auto-delay 0.1
        corfu-auto-trigger "." ;; Custom trigger characters
        corfu-quit-no-match 'separator) ;; or t
  (setq corfu-popupinfo-delay (cons nil 1.0))

  ;; https://github.com/minad/corfu/wiki#configuring-corfu-for-eglot
  (setq completion-category-overrides '((eglot (styles orderless))
                                        (eglot-capf (styles orderless))))

  ;; desync
  (advice-add 'eglot-completion-at-point :around #'cape-wrap-buster)
  (advice-add 'eglot-completion-at-point :around #'cape-wrap-noninterruptible)
  )

(use-package cape
  :ensure t
  ;; Bind prefix keymap providing all Cape commands under a mnemonic key.
  ;; Press C-c p ? to for help.
  :bind ("C-c p" . cape-prefix-map) ;; Alternative key: M-<tab>, M-p, M-+
  ;; Alternatively bind Cape commands individually.
  ;; :bind (("C-c p d" . cape-dabbrev)
  ;;        ("C-c p h" . cape-history)
  ;;        ("C-c p f" . cape-file)
  ;;        ...)
  :init
  ;; Add to the global default value of `completion-at-point-functions' which is
  ;; used by `completion-at-point'.  The order of the functions matters, the
  ;; first function returning a result wins.  Note that the list of buffer-local
  ;; completion functions takes precedence over the global list.
  (add-hook 'completion-at-point-functions #'cape-dabbrev)
  (add-hook 'completion-at-point-functions #'cape-file)
  (add-hook 'completion-at-point-functions #'cape-elisp-block)
  ;; (add-hook 'completion-at-point-functions #'cape-history)
  ;; ...
  )


;; Use Dabbrev with Corfu!
(use-package dabbrev
  ;; Swap M-/ and C-M-/
  :bind (("M-/" . dabbrev-completion)
         ("C-M-/" . dabbrev-expand))
  :config
  (add-to-list 'dabbrev-ignored-buffer-regexps "\\` ")
  (add-to-list 'dabbrev-ignored-buffer-modes 'authinfo-mode)
  (add-to-list 'dabbrev-ignored-buffer-modes 'doc-view-mode)
  (add-to-list 'dabbrev-ignored-buffer-modes 'pdf-view-mode)
  (add-to-list 'dabbrev-ignored-buffer-modes 'tags-table-mode))

(use-package recentf :ensure nil
  :defer t
  ;; :hook (emacs-startup . (lambda ()
  :hook (elpaca-after-init . (lambda ()
                               (run-with-idle-timer 1 nil #'recentf-mode 1)))
  :bind ("C-x C-r" . recentf-open)
  :custom
  (recentf-max-saved-items 100)
  (recentf-auto-cleanup 'never)
  :config
  (add-to-list 'recentf-keep '(file-remote-p file-readable-p))
  (add-to-list 'recentf-exclude "^/\\(?:ssh\\|su\\|sudo\\|ftp\\|scp\\|plink\\)?:")
  :preface
  (defun recentf-open ()
    (interactive)
    (if (find-file (completing-read "Find recent file: " recentf-list))
        (message "Opening file...")
      (message "Aborting")))
  )

(defun my/without-new-remote-connections (orig &rest args)
  "Run ORIG with ARGS without opening new remote connections."
  (let ((non-essential t))
    (apply orig args)))

(use-package vertico :ensure t
  :defer 1
  :custom
  (vertico-scroll-margin 0) ;; Different scroll margin
  (vertico-count 20) ;; Show more candidates
  (vertico-resize t) ;; Grow and shrink the Vertico minibuffer
  (vertico-cycle t) ;; Enable cycling for `vertico-next/previous'

  :config
  (vertico-mode 1)
  (vertico-mouse-mode 1)
  (advice-add 'vertico--exhibit :around
              #'my/without-new-remote-connections)

  :bind (
         :map vertico-map
         ("M-q" . vertico-quick-insert)
         ("C-q" . vertico-quick-exit))
  ;; :general
  ;; (:keymaps 'vertico-map
  ;;           ;; keybindings to cycle through vertico results.
  ;;           "C-j" 'vertico-next
  ;;           "C-k" 'vertico-previous
  ;;           "C-f" 'vertico-exit
  ;;           "<backspace>" 'vertico-directory-delete-char
  ;;           "C-<backspace>" 'vertico-directory-delete-word
  ;;           "C-w" 'vertico-directory-delete-word
  ;;           "RET" 'vertico-directory-enter)
  ;; (:keymaps 'minibuffer-local-map
  ;;           "M-h" 'backward-kill-word)
  )

(use-package vertico-directory
  :after vertico
  :ensure nil
  ;; More convenient directory navigation commands
  :bind (:map vertico-map
              ("RET" . vertico-directory-enter)
              ("DEL" . vertico-directory-delete-char)
              ("M-DEL" . vertico-directory-delete-word))
  ;; Tidy shadowed file names
  :hook (rfn-eshadow-update-overlay . vertico-directory-tidy))

;; Consult
(use-package consult
  :ensure t
  :config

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
         ("M-s d" . consult-find)                  ;; Alternative: consult-fd
         ("M-s c" . consult-locate)
         ("M-s g" . consult-grep)
         ("M-s G" . consult-git-grep)
         ("M-s r" . consult-ripgrep)
         ("M-s l" . consult-line)
         ("M-s L" . consult-line-multi)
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

  ;; Enable automatic preview at point in the *Completions* buffer. This is
  ;; relevant when you use the default completion UI.
  ;; :hook (completion-list-mode . consult-preview-at-point-mode)
  ;; TODO: fix later

  ;; The :init configuration is always executed (Not lazy)
  :init
  ;; Tweak the register preview for `consult-register-load',
  ;; `consult-register-store' and the built-in commands.  This improves the
  ;; register formatting, adds thin separator lines, register sorting and hides
  ;; the window mode line.
  (advice-add #'register-preview :override #'consult-register-window)
  (setq register-preview-delay 0.5)

  ;; Use Consult to select xref locations with preview
  (setq xref-show-xrefs-function #'consult-xref
        xref-show-definitions-function #'consult-xref)

  ;; Configure other variables and modes in the :config section,
  ;; after lazily loading the package.
  :config

  ;; Optionally configure preview. The default value
  ;; is 'any, such that any key triggers the preview.
  ;; (setq consult-preview-key 'any)
  ;; (setq consult-preview-key "M-.")
  ;; (setq consult-preview-key '("S-<down>" "S-<up>"))
  ;; For some commands and buffer sources it is useful to configure the
  ;; :preview-key on a per-command basis using the `consult-customize' macro.
  (consult-customize
   consult-theme :preview-key '(:debounce 0.2 any)
   consult-ripgrep consult-git-grep consult-grep consult-man
   consult-bookmark consult-recent-file consult-xref
   consult-source-bookmark consult-source-file-register
   consult-source-recent-file consult-source-project-recent-file
   ;; :preview-key "M-."

   :preview-key '(:debounce 0.4 any))

  ;; Optionally configure the narrowing key.
  ;; Both < and C-+ work reasonably well.
  (setq consult-narrow-key "<") ;; "C-+"

  ;; Optionally make narrowing help available in the minibuffer.
  ;; You may want to use `embark-prefix-help-command' or which-key instead.
  ;; (keymap-set consult-narrow-map (concat consult-narrow-key " ?") #'consult-narrow-help)
  )

(use-package consult-yasnippet :ensure t
  :after (yasnippet)
  :bind (
         ("C-c & M-s" . consult-yasnippet)
         ("C-c & M-v" . consult-yasnippet-visit-snippet-file)
         ))

(use-package consult-project-extra
  :ensure t
  :custom (consult-project-function #'consult-project-extra-project-fn) ;; Optional but recommended for a more consistent UI
  :bind
  (("C-c p f" . consult-project-extra-find)
   ("C-c p o" . consult-project-extra-find-other-window)))

(use-package consult-notes
  :disabled
  :ensure t
  :commands (consult-notes
             consult-notes-search-in-all-notes
             ;; if using org-roam
             ;;consult-notes-org-roam-find-node
             ;; consult-notes-org-roam-find-node-relation
             )
  :bind (
         :map global-map
         ("C-c n N" . consult-notes)
         ("C-c n F" . consult-notes-search-in-all-notes)
         )
  :config
  ;; Set org-roam integration, denote integration, or org-heading integration e.g.:
  (when (eq system-type 'windows-nt)
    (setq consult-notes-file-dir-sources
          '(("Schoolwork"             ?s "~/OneDrive/Documents/00-schoolwork/")
            ("Org"             ?o "~/OneDrive/Documents/02-Org/")
            ;; ("Org Refile"      ?r "~/Dropbox/Work/projects/notebook/org-refile/"
            ))

    (setq consult-notes-org-headings-files
          '("~/OneDrive/Documents/01-NYU/07 - spring 2026/index.org"))
    (consult-notes-org-headings-mode)
    )

  (when (locate-library "denote")
    (consult-notes-denote-mode))
  ;; search only for text files in denote dir
  (setq consult-notes-denote-files-function (lambda () (denote-directory-files nil t t))))

;; Enable rich annotations using the Marginalia package
(use-package marginalia
  :ensure t
  :defer 1
  :bind (:map minibuffer-local-map
              ("M-A" . marginalia-cycle))
  :config
  (marginalia-mode 1))

;; Enable orderless for completions
(use-package orderless
  :ensure t
  :defer t
  :init
  (setq completion-styles '(orderless basic)
        completion-category-overrides '((file (styles partial-completion)))
        completion-pcm-leading-wildcard t)) ;; Emacs 31: partial-completion behaves like substring


;; autoformat
(use-package format-all :ensure t
  :disabled
  :commands format-all-mode
  :hook (prog-mode . format-all-mode)
  :bind ("M-F" . format-all-buffer)
  ;; :hook (sql-mode . (lambda () (setq format-all-formatters
  ;;                     '(("SQL" (sqlformat "-r"))))))
  :hook ((sh-mode bash-ts-mode) . (lambda () (setq format-all-formatters
                                                   '(("Shell" (shfmt "-i" "4" "-ci"))))))
  :hook ((c-mode c-ts-mode) . (lambda () (setq format-all-formatters
                                               '(("C"     (astyle "--mode=c"))
                                                 ))))
  :hook (python-base-mode . (lambda () (setq format-all-show-errors 'error))))

(use-package apheleia :ensure t
  ;; :disabled
  :defer 1
  :config
  ;; according to README, already lazy-loaded
  (apheleia-global-mode +1)

  (when (eq system-type 'windows-nt)
    (setf (alist-get 'latexindent apheleia-formatters)
          '("latexindent" "--logfile=NUL"))
    )

  (add-to-list 'apheleia-formatters '(sqlfluff "sqlfluff" "format" "--dialect" "postgres" "-"))
  (add-to-list 'apheleia-mode-alist '(sql-mode . sqlfluff))
  (add-to-list 'apheleia-mode-alist '(vue-ts-mode . eslint))
  )

(use-package sql-indent :ensure t
  :defer t
  :hook ((sql-mode . sqlind-minor-mode)))

(use-package flymake-sqlfluff :ensure t
  :custom
  (flymake-sqlfluff-dialect "postgres")
  :hook (sql-mode . flymake-sqlfluff-load))

;; Flymake
(use-package flymake :ensure nil
  :preface ;; https://olddeuteronomy.github.io/post/cpp-programming-in-emacs/
  (defun my/flymake-toggle-diagnostics-buffer ()
    (interactive)
    ;; Check if we are in the diagnostics buffer.
    (if (string-search "*Flymake diagnostics" (buffer-name))
        (delete-window)
      (progn
        ;; Activate the Flymake diagnostics buffer.
        ;; and switch to it
        (flymake-show-buffer-diagnostics)
        (let ((name (flymake--diagnostics-buffer-name)))
          (if (get-buffer name)
              (switch-to-buffer-other-window name)
            (error "No Flymake diagnostics buffer found")
            )))))
  :bind (:map flymake-mode-map
              ("<f7>" . my/flymake-toggle-diagnostics-buffer)
              ("C-c C-f 2b" . flymake-show-buffer-diagnostics)
              ("C-c C-f p" . flymake-show-project-diagnostics)
              )
  ;; :general
  ;; (my/leader-keys
  ;;   :keymaps 'flymake-mode-map
  ;;   "cc" '(consult-flymake :wk "consult flymake") ;; depends on consult
  ;;   "cb" '(consult-show-buffer-diagnostics :wk "flymake-show-buffer-diagnostics") ;;
  ;;   "cp" '(consuult-show-project-diagnostics :wk "flymake-show-project-diagnostics") ;;
  ;;   "cf" '(flymake-mode :wk "flymake") ;;
  ;;   )
  :hook
  (TeX-mode . flymake-mode) ;; this is now working
  (emacs-lisp-mode . flymake-mode)
  :custom
  (flymake-no-changes-timeout nil)
  (flymake-show-diagnostics-at-end-of-line t)
  (flymake-no-changes-timeout 0.1)
  ;; :general
  ;; (general-nmap "] !" 'flymake-goto-next-error)
  ;; (general-nmap "[ !" 'flymake-goto-prev-error)
  )

;; (use-package flymake-collection
;;











:ensure t
;;   :hook (elpaca-after-init . 'flymake-collection-hook-setup))

(use-package which-key
  :defer 1
  :diminish which-key-mode
  :config
  (which-key-mode +1))

;; LaTeX
;; Set up AuCTeX to load with the builtin TeX packages
(use-package tex
  :ensure (auctex :repo "https://git.savannah.gnu.org/git/auctex.git" :branch "main"
                  :pre-build (("make" "elpa"))
                  :build (:not elpaca--compile-info) ;; Make will take care of this step
                  :files ("*.el" "doc/*.info*" "etc" "images" "latex" "style")
                  :version (lambda (_) (require 'auctex) AUCTeX-version))
  :defer t
  :mode ("\\.tex\\'" . LaTeX-mode)
  :init
  (setq-default TeX-master nil)
  (setq
   TeX-parse-self t ; parse on load
   reftex-plug-into-AUCTeX t
   TeX-auto-save t  ; parse on save
   TeX-view-program-selection '((output-pdf "PDF Tools"))
   TeX-source-correlate-mode t
   TeX-source-correlate-method 'synctex
   TeX-source-correlate-start-server t
   TeX-electric-sub-and-superscript t
   TeX-engine 'luatex ;; use lualatex by default
   TeX-save-query nil
   TeX-electric-math (cons "\\(" "\\)") ;; '$' inserts an in-line equation '\(...\)'
   font-latex-fontify-script nil
   )

  ;; (add-hook 'TeX-mode-hook #'reftex-mode)
  ;; (add-hook 'TeX-mode-hook #'olivetti-mode)
  ;; (add-hook 'TeX-mode-hook #'turn-on-auto-fill)
  ;; (add-hook 'TeX-mode-hook #'prettify-symbols-mode)
  ;; (add-hook 'TeX-after-compilation-finished-functions
  ;;        #'TeX-revert-document-buffer)
  ;; (add-hook 'TeX-mode-hook #'outline-minor-mode)

  :hook ((TeX-mode . reftex-mode)
         ;; (TeX-mode . olivetti-mode)
         (TeX-mode . spacious-padding-mode)
         (TeX-mode . turn-on-auto-fill)
         (TeX-mode . prettify-symbols-mode)
         (TeX-mode . outline-minor-mode))

  :config
  (add-hook 'TeX-after-compilation-finished-functions
            #'TeX-revert-document-buffer)

  ;; :general
  ;; (my/local-leader-keys
  ;;   :keymaps 'LaTeX-mode-map
  ;;   ;; "TAB" 'TeX-complete-symbol ;; FIXME let's 'TAB' do autocompletion (but it's kind of useless to be honest)
  ;;   "=" '(reftex-toc :wk "reftex toc")
  ;;   "(" '(reftex-latex :wk "reftex label")
  ;;   ")" '(reftex-reference :wk "reftex ref")
  ;;   "m" '(LaTeX-macro :wk "insert macro")
  ;;   "s" '(LaTeX-section :wk "insert section header")
  ;;   "e" '(LaTeX-environment :wk "insert environment")
  ;;   "p" '(preview-at-point :wk "preview at point")
  ;;   "f" '(TeX-font :wk "font")
  ;;   "c" '(TeX-command-run-all :wk "compile"))

  ;; :bind (:map LaTeX-mode-map
  ;;          ("M-, S-e" . latex-math-from-calc))
  ;; :config
  ;; ;; Format math as a Latex string with Calc
  ;; (defun latex-math-from-calc ()
  ;;   "Evaluate `calc' on the contents of line at point."
  ;;   (interactive)
  ;;   (cond ((region-active-p)
  ;;	   (let* ((beg (region-beginning))
  ;;		  (end (region-end))
  ;;		  (string (buffer-substring-no-properties beg end)))
  ;;         (kill-region beg end)
  ;;         (insert (calc-eval `(,string calc-language latex
  ;;					  calc-prefer-frac t
  ;;					  calc-angle-mode rad)))))
  ;;	  (t (let ((l (thing-at-point 'line)))
  ;;           (end-of-line 1) (kill-line 0)
  ;;           (insert (calc-eval `(,l
  ;;                    calc-language latex
  ;;                    calc-prefer-frac t
  ;;                    calc-angle-mode rad)))))))

  ;; :config
  ;; (use-package evil-tex
  ;;   :ensure t
  ;;   :defer t
  ;;   :after (evil)
  ;;   :hook (LaTeX-mode . evil-tex-mode)
  ;;   :general
  ;;   (:keymaps 'evil-tex-mode-map
  ;;          "M-]" 'evil-tex-brace-movement)
  ;;   :hook (LaTeX-mode . evil-tex-mode))
  )

(use-package olivetti
  :ensure t
  :bind (:map olivetti-mode-map
              ("M-[" . olivetti-shrink)
              ("M-]" . olivetti-expand)
              ("M-\\" . olivetti-set-width))
  :init
  (setq olivetti-body-width 94)
  (setq olivetti-style 'nil)
  ;; (setq olivetti-style t)
  ;; (setq olivetti-margin-width 10)
  ;; (setq olivetti-style 'fancy)
  (setq olivetti-minimum-body-width 50)
  :hook (olivetti-mode . (lambda () (display-line-numbers-mode -1)))
  :hook ((org-mode LaTeX-mode) . olivetti-mode)
  )

(use-package spacious-padding :ensure t
  :hook ((TeX-mode org-mode markdown-mode) . spacious-padding-mode))

(use-package pdf-tools
  :ensure `,(unless (locate-library "pdf-tools") t)
  :magic ("%PDF" . pdf-view-mode)
  :hook (pdf-view-mode . auto-revert-mode)
  :config
  )
(add-hook 'pdf-view-mode-hook (lambda () (display-line-numbers-mode -1)))

;; cdlatex
(use-package cdlatex :ensure t
  :config
  (setq cdlatex-takeover-dollar t)
  :hook (org-mode . turn-on-org-cdlatex)
  :bind (:map cdlatex-mode-map
              ("C-c {" . cdlatex-environment)
              ("TAB" . cdlatex-tab))
  )

;; scratch

(use-package persistent-scratch :ensure t
  :hook (elpaca-after-init . persistent-scratch-setup-default)
  ;; :config
  ;; (persistent-scratch-setup-default)
  )

;; Org Mode
(use-package org
  :hook ((org-mode . visual-line-mode)
         (org-mode . org-indent-mode))

  :defer t
  :custom
  (org-src-fontify-natively t)
  ;; (org-highlight-latex-and-related '(latex script entities))
  ;;https://github.com/pprevos/emacs-writing-studio/blob/master/init.el
  (org-startup-indented t)
  (org-hide-emphasis-markers t)
  (org-startup-with-inline-images t)
  (org-image-actual-width '(450))
  (org-pretty-entities t)
  (org-use-sub-superscripts "{}")
  (org-id-link-to-org-use-id t)
  (org-fold-catch-invisible-edits 'show)

  :bind (:map org-mode-map
              ("C-c d" . TeX-insert-dollar))
  )

(use-package org-appear :ensure t
  :hook
  (org-mode . org-appear-mode))

(use-package org-modern :ensure t
  :defer t
  :custom
  (org-modern-keyword nil)
  (org-modern-checkbox nil)
  (org-modern-table nil)
  ;; `global-org-modern-mode' also adds agenda styling; enable it lazily
  ;; on the first Org/agenda buffer instead of loading org-modern at startup.
  :hook ((org-mode . (lambda ()
                       (unless (bound-and-true-p global-org-modern-mode)
                         (global-org-modern-mode 1))))
         (org-agenda-mode . (lambda ()
                              (unless (bound-and-true-p global-org-modern-mode)
                                (global-org-modern-mode 1))))))

;; TODO: wait until it gets added to MELPA https://github.com/jdtsmith/org-modern-indent
;; https://github.com/jdtsmith/org-modern-indent

;; LaTeX previews
(use-package org-fragtog
  :ensure t
  :after org
  :custom
  (org-startup-with-latex-preview nil)
  :hook
  (org-mode . org-fragtog-mode)
  :custom
  (org-format-latex-options
   (plist-put
    (plist-put
     (plist-put org-format-latex-options :scale 2)
     :foreground 'default)
    :background 'default)))

(use-package org-bullets
  :ensure t
  :hook (org-mode . org-bullets-mode))


(use-package org-download
  :disabled
  :ensure t
  :custom
  (org-download-method 'directory)
  (org-download-image-dir "images")
  (org-download-heading-lvl nil)
  (org-download-timestamp "%Y%m%d-%H%M%S_")
  (org-image-actual-width 420)
  ;; (org-image-actual-width (truncate (* (display-pixel-width) 0.8)))

  ;;  (org-download-screenshot-method "powershell -c Add-Type -AssemblyName System.Windows.Forms;$image = [Windows.Forms.Clipboard]::GetImage();$image.Save('%s', [System.Drawing.Imaging.ImageFormat]::Png)")
  (org-download-screenshot-method "magick")

  :hook (dired-mode . org-download-enable)
  :bind (:map org-mode-map
              ("C-c Y" . org-download-yank)
              ("C-c y" . org-download-screenshot)))

(use-package org-auctex
  :ensure (:type git :host github :repo
                 "karthink/org-auctex")
  :after tex
  :hook (org-mode . org-auctex-mode))

(use-package org-transclusion :ensure t
  :disabled
  :after org
  ;; :general
  ;; (my/leader-keys
  ;;   "nt" '(org-transclusion-mode :wk "transclusion mode"))
  )


;; Remember that the website version of this manual shows the latest
;; developments, which may not be available in the package you are
;; using.  Instead of copying from the web site, refer to the version
;; of the documentation that comes with your package.  Evaluate:
;;
;;     (info "(denote) Sample configuration")
(use-package denote
  :ensure t
  :hook
  ( ;; If you use Markdown or plain text files, then you want to make
   ;; the Denote links clickable (Org renders links as buttons right
   ;; away)
   (text-mode . denote-fontify-links-mode-maybe)
   ;; Apply colours to Denote names in Dired.  This applies to all
   ;; directories.  Check `denote-dired-directories' for the specific
   ;; directories you may prefer instead.  Then, instead of
   ;; `denote-dired-mode', use `denote-dired-mode-in-directories'.
   (dired-mode . denote-dired-mode))
  :bind
  ;; Denote DOES NOT define any key bindings.  This is for the user to
  ;; decide.  For example:
  ( :map global-map
    ("C-c n n" . denote)
    ("C-c n d" . denote-dired)
    ("C-c n g" . denote-grep)
    ;; If you intend to use Denote with a variety of file types, it is
    ;; easier to bind the link-related commands to the `global-map', as
    ;; shown here.  Otherwise follow the same pattern for `org-mode-map',
    ;; `markdown-mode-map', and/or `text-mode-map'.
    ("C-c n l" . denote-link)
    ("C-c n L" . denote-add-links)
    ("C-c n b" . denote-backlinks)
    ("C-c n q c" . denote-query-contents-link) ; create link that triggers a grep
    ("C-c n q f" . denote-query-filenames-link) ; create link that triggers a dired
    ;; Note that `denote-rename-file' can work from any context, not just
    ;; Dired bufffers.  That is why we bind it here to the `global-map'.
    ("C-c n r" . denote-rename-file)
    ("C-c n R" . denote-rename-file-using-front-matter)

    ;; Key bindings specifically for Dired.
    :map dired-mode-map
    ("C-c C-d C-i" . denote-dired-link-marked-notes)
    ("C-c C-d C-r" . denote-dired-rename-files)
    ("C-c C-d C-k" . denote-dired-rename-marked-files-with-keywords)
    ("C-c C-d C-R" . denote-dired-rename-marked-files-using-front-matter) )

  :config
  ;; Remember to check the doc string of each of those variables.

  (when (eq system-type 'windows-nt)
    (setq denote-directory (expand-file-name
                            "~/OneDrive/Documents/00-Schoolwork/Denote/"
                            )))

  (setq denote-save-buffers nil)
  (setq denote-known-keywords '("us-history-1865" "discrete" "data-management-and-analysis" "software-engineering"))
  (setq denote-infer-keywords t)
  (setq denote-sort-keywords t)
  (setq denote-prompts '(title keywords))
  (setq denote-excluded-directories-regexp nil)
  (setq denote-keywords-to-not-infer-regexp nil)
  (setq denote-rename-confirmations '(rewrite-front-matter modify-file-name))

  ;; Automatically rename Denote buffers using the `denote-rename-buffer-format'.
  (denote-rename-buffer-mode 1)
  ;; Pick dates, where relevant, with Org's advanced interface:
  (setq denote-date-prompt-use-org-read-date t))

(use-package denote-journal
  :ensure t
  ;; Bind those to some key for your convenience.
  :commands ( denote-journal-new-entry
              denote-journal-new-or-existing-entry
              denote-journal-link-or-create-entry )
  :bind ()
  :hook (calendar-mode . denote-journal-calendar-mode)
  :config
  ;; Use the "journal" subdirectory of the `denote-directory'.  Set this
  ;; to nil to use the `denote-directory' instead.
  (setq denote-journal-directory
        (expand-file-name "journal" denote-directory))
  ;; Default keyword for new journal entries. It can also be a list of
  ;; strings.
  (setq denote-journal-keyword "journal")
  ;; Read the doc string of `denote-journal-title-format'.
  (setq denote-journal-title-format 'day-date-month-year))

(use-package denote-silo
  :ensure t
  ;; Bind these commands to key bindings of your choice.
  :commands ( denote-silo-create-note
              denote-silo-open-or-create
              denote-silo-select-silo-then-command
              denote-silo-dired
              denote-silo-cd )
  :config
  ;; Add your silos to this list.  By default, it only includes the
  ;; value of the variable `denote-directory'.

  (when (eq system-type 'windows-nt)
    (setq denote-silo-directories
          (list denote-directory
                "~/OneDrive/Documents/02-Org/Denote/"
                "~/OneDrive/Documents/00-Schoolwork/Denote/"
                ;; "~/OneDrive/Documents/02-Org/Journal/"
                ))))

(use-package consult-denote
  :ensure t
  :bind
  (("C-c n f" . consult-denote-find)
   ("C-c n g" . consult-denote-grep))
  :config
  (consult-denote-mode 1))

;;; ECS
(use-package eca :ensure t
  :disabled
  :commands (eca eca-workspaces eca-settings eca-open-global-config)
  :config
  (setq eca-chat-use-side-window nil)
  (setq eca-chat-custom-agent "plan")
  (setq eca-chat-custom-model "moonshot/kimi-k2.5")
  )

;;; dape
(use-package dape
  :unless (eq system-type 'windows-nt)
  :commands (dape)
  :ensure t

  :preface
  ;; By default dape shares the same keybinding prefix as `gud'
  ;; If you do not want to use any prefix, set it to nil.
  (setq dape-key-prefix "\C-x\C-a")

  ;; Save breakpoints on quit
  :hook (kill-emacs . dape-breakpoint-save)
  ;; Load breakpoints on startup
  ;; :hook (elpaca-after-init . dape-breakpoint-load)
  :custom
  ;; Turn on global bindings for setting breakpoints with mouse
  (dape-breakpoint-global-mode +1)
  ;; default had this

  ;; Info buffers to the right
  (dape-buffer-window-arrangement 'right)
  ;; Info buffers like gud (gdb-mi)
  ;; (dape-buffer-window-arrangement 'gud)
  (dape-info-hide-mode-line nil)

  ;; Pulse source line (performance hit)
  :hook (dape-display-source . pulse-momentary-highlight-one-line)
  ;; Save buffers on startup, useful for interpreted languages
  :hook (dape-start . (lambda () (save-some-buffers t t)))
  ;; (add-hook 'dape-compile-hook #'kill-buffer)
  :hook (dape-compile . kill-buffer))


;; For a more ergonomic Emacs and `dape' experience

(use-package repeat
  :hook (dape-start . (lambda () (repeat-mode +1)))
  ;; :custom
  ;; (repeat-mode +1)
  )


;;; LSP with Eglot
(use-package eldoc
  :init
  (global-eldoc-mode))

(use-package eglot
  :defer t
  ;; refer to evil-collection bindings
  :hook ((python-ts-mode
          c++-ts-mode
          c-ts-mode
          cmake-ts-mode
          bash-ts-mode
          yaml-ts-mode
          nix-ts-mode
          go-ts-mode
          go-mod-ts-mode)
         . eglot-ensure)
  :hook (
         (python-base-mode c++-mode c-mode cmake-mode bash-mode yaml-mode nix-mode go-mode
                           dockerfile-mode)
         . eglot-ensure)
  :hook ((LaTeX-mode) . eglot-ensure)
  :hook (((html-mode html-ts-mode) . eglot-ensure) ; start eglot for html files
         ((css-mode css-ts-mode) . eglot-ensure)   ; start eglot for css files
         ((js-mode js-ts-mode) . eglot-ensure)    ; start eglot for js files
         ((rjsx-mode rjsx-ts-mode) . eglot-ensure) ; start eglot for React/JSX files
         ((typescript-mode typescript-ts-mode) . eglot-ensure)) ; start eglot for ts files
  :bind (:map eglot-mode-map
              :prefix-map eglot-mode-keymap
              :prefix "C-c l"
              ("a" . eglot-code-actions)
              ("f" . eglot-format)
              ("r" . eglot-rename)
              ("i" . eglot-code-action-organize-imports)
              ("s" . eglot-shutdown)
              ("S" . eglot-shutdown-all)
              )
  :config
  (add-to-list 'eglot-server-programs
               '((c-or-c++-mode c-or-c++-ts-mode) . ("clangd" "-j=24"
                                                     "--log=error"
                                                     "--malloc-trim"
                                                     "--background-index"
                                                     "--clang-tidy"
                                                     "--cross-file-rename"
                                                     "--completion-style=detailed"
                                                     "--pch-storage=memory"
                                                     "--header-insertion=never"
                                                     "--header-insertion-decorators=0"))
               '(python-base-mode . ("basedpyright-langserver" "--stdio"))

           ;;; sql
               ;; '(sql-mode . ("postgres-lsp" "server"))
               )

  (add-to-list 'eglot-server-programs
               '(sql-mode . ("postgres-lsp" "server")))

  (add-to-list 'eglot-server-programs
               ;;;  harper-ls
               ;; '((english-prose-mode :language-id "plaintext") . ("harper-ls" "--stdio"))
               '((org-mode :language-id "org") . ("harper-ls" "--stdio"))
               ;; '((markdown-mode :language-id "markdown") . ("harper-ls" "--stdio")))
               )

  (setq-default eglot-workspace-configuration
                '(:harper-ls (:userDictPath ""
                                            :workspaceDictPath ""
                                            :fileDictPath ""
                                            :linters (:SpellCheck t
                                                                  :SpelledNumbers :json-false
                                                                  :AnA t
                                                                  :SentenceCapitalization t
                                                                  :UnclosedQuotes t
                                                                  :WrongQuotes :json-false
                                                                  :LongSentences t
                                                                  :RepeatedWords t
                                                                  :Spaces t
                                                                  :Matcher t
                                                                  :CorrectNumberSuffix t)
                                            :codeActions (:ForceStable :json-false)
                                            :markdown (:IgnoreLinkTitle :json-false)
                                            :diagnosticSeverity "hint"
                                            :isolateEnglish :json-false
                                            :dialect "Canadian"
                                            :maxFileLength 120000
                                            :ignoredLintsPath ""
                                            :excludePatterns [])
                             :basedpyright (:typeCheckingMode "recommended")
                             :basedpyright.analysis (
                                                     :diagnosticSeverityOverrides
                                                     (:reportUnusedCallResult "none")
                                                     :inlayHints (:callArgumentNames :json-false)
                                                     )
                             :gopls (:usePlaceholders t :staticcheck t)
                             )))

(use-package eglot-booster
  :unless (eq system-type 'windows-nt)
  :ensure `,(unless (locate-library "eglot-booster")
              '(eglot-booster :host github
                              :repo "jdtsmith/eglot-booster"))
  :config
  (setq eglot-booster-io-only t)
  (eglot-booster-mode 1))


;;; web-mode
(use-package web-mode
  :ensure t
  :mode
  (("\\.phtml\\'" . web-mode)
   ("\\.php\\'" . web-mode)
   ("\\.tpl\\'" . web-mode)
   ("\\.[agj]sp\\'" . web-mode)
   ("\\.as[cp]x\\'" . web-mode)
   ("\\.erb\\'" . web-mode)
   ("\\.mustache\\'" . web-mode)
   ("\\.djhtml\\'" . web-mode)))

;;; vuejs

;; https://github.com/Gavinok/emacs.d/blob/main/init.el#L1559-L1611
;; https://www.reddit.com/r/emacs/comments/1plur72/anyone_has_a_vue3_compatible_config/
(use-package vue-ts-mode
  :ensure (:host github :repo "theschmocker/vue-ts-mode" :main "vue-ts-mode.el")
  :mode "\\.vue\\'"
  :hook ((vue-ts-mode . sgml-electric-tag-pair-mode)
         ;; (vue-ts-mode . mason-setup-paths)
         (vue-ts-mode . eglot-ensure)
         )
  :bind (:map vue-ts-mode-map
              ("C-c C-t" . vue-ts-mode-element-transpose)
              ("C-c C-w" . vue-ts-mode-attributes-toggle-wrap)
              ("C-c C-o" . vue-ts-mode-element-match)
              ("C-c C-f" . sgml-skip-tag-forward)
              ("C-c C-n" . sgml-skip-tag-forward)
              ("C-c C-b" . sgml-skip-tag-backward)
              ("C-c C-p" . sgml-skip-tag-backward)
              :repeat-map sgml-skip-tag
              ("f"   .  sgml-skip-tag-forward)
              ("C-f" .  sgml-skip-tag-forward)
              ("b"   .  sgml-skip-tag-backward)
              ("C-b" .  sgml-skip-tag-backward))
  :init
  (with-eval-after-load 'treesit
    (push '(vue "https://github.com/ikatyang/tree-sitter-vue")
          treesit-language-source-alist))
  :config
  (setopt vue-ts-mode-indent-offset 2)
  (setq-default vue-ts-mode-indent-offset 2)
  )

(use-package eglot-typescript-preset
  :unless (eq system-type 'windows-nt)
  ;; (can just do ;ensure t since it is in MELPA)
  :ensure (:host github :repo "mwolson/eglot-typescript-preset" :main "eglot-typescript-preset.el")
  :custom
  (eglot-typescript-preset-vue-rass-tools
   '(vue-language-server typescript-language-server eslint tailwindcss-language-server))
  ;; oxlint
  )


(use-package pg :ensure t
  :unless (eq system-type 'windows-nt) )

(use-package pgmacs :defer t
  :unless (eq system-type 'windows-nt)
  :commands (pgmacs pgmacs-open-uri pgmacs-open-string)
  :requires pg
  :ensure (pgmacs :host github :repo "emarsden/pgmacs"))

;; shamelessly stolen from patrick d elliot

(use-package aas :ensure t
  :hook (LaTeX-mode . aas-activate-for-major-mode)
  :hook (org-mode . aas-activate-for-major-mode)
  :config
  ;; easy emoji entry in text mode.

  ;; (aas-set-snippets 'text-mode
  ;;   ":-)" "??"
  ;;   "8-)" "??"
  ;;   ":rofl" "??"
  ;;   ":lol" "??"
  ;;   "<3" "??"
  ;;   ":eyes" "??"
  ;;   ":dragon" "??"
  ;;   ":fire" "??"
  ;;   ":hole" "???"
  ;;   ":flush" "??"
  ;;   ":wow" "??")
  )

(use-package laas :ensure t
  ;; disables accent snippets - things like 'l (which expands to \textsl{}) end up being very disruptive in practice.
  :init (setq laas-accent-snippets nil)
  :hook ((LaTeX-mode . laas-mode)
         (org-mode . laas-mode))
  :config
  (aas-set-snippets 'laas-mode
                    ;; I need to make sure not to accidentally trigger the following, so I should only use impossible (or extremely rare) bigrams/trigrams.
                    ;; "*b" (lambda () (interactive)
                    ;;        (yas-expand-snippet "\\textbf{$1}$0"))
                    ;; "*i" (lambda () (interactive)
                    ;;     (yas-expand-snippet "\\textit{$1}$0"))
                    "mx" (lambda () (interactive)
                           (yas-expand-snippet "\\\\($1\\\\)$0"))
                    "mq" (lambda () (interactive)
                           (yas-expand-snippet "\\[$1\\]$0"))
                    ;; "*I" (lambda () (interactive)
                    ;;      (yas-expand-snippet "\\begin{enumerate}\n$>\\item $0\n\\end{enumerate}"))
                    ;; "*e" (lambda () (interactive)
                    ;;      (yas-expand-snippet "\\begin{exe}\n$>\\ex $0\n\\end{exe}"))
                    ;; "*f" (lambda () (interactive)
                    ;;      (yas-expand-snippet "\\begin{forest}\n[{$1}\n[{$2}]\n[{$0}]\n]\n\\end{forest}"))
                    "*\"" (lambda () (interactive)
                            (yas-expand-snippet "\\enquote{$1}$0"))
                    :cond #'texmathp ; expand only while in math
                    "Olon" "O(n \\log n)"
                    ";:" "\\coloneq"
                    ";;N" "\\mathbb{N}"
                    ";T" "\\top"
                    ";B" "\\bot"
                    ";;x" "\\times"
                    ";;v" "\\veebar"
                    ";;u" "\\cup"
                    ";;{" "\\subseteq"
                    ";D" "\\Diamond"
                    ";;b" "\\Box"
                    ;; bind to functions!
                    "sum" (lambda () (interactive)
                            (yas-expand-snippet "\\sum_{$1}^{$2} $0"))
                    "grandu" (lambda () (interactive)
                               (yas-expand-snippet "\\bigcup\limits_{$1} $0"))
                    "Span" (lambda () (interactive)
                             (yas-expand-snippet "\\Span($1)$0"))
                    "lam" (lambda () (interactive)
                            (yas-expand-snippet "\\lambda $1_{$2}\\,.\\,$0"))
                    ;; "set" (lambda () (interactive)
                    ;;           (yas-expand-snippet "\\set{ $1 | $2} $0"))
                    "txt" (lambda () (interactive)
                            (yas-expand-snippet "\\text{$1} $0"))
                    ";;o" (lambda () (interactive)
                            (yas-expand-snippet "\\oplus"))
                    ;; "ev" (lambda () (interactive)
                    ;;             (yas-expand-snippet "\\left\\llbracket$3\\right\\rrbracket^$1_$2 $3"))
                    ;; clash with event type sigs
                    ;; add accent snippets
                    :cond #'laas-object-on-left-condition
                    "qq" (lambda () (interactive) (laas-wrap-previous-object "sqrt"))))

(use-package yasnippet :ensure t
  :hook (prog-mode . yas-minor-mode)
  ;; :hook (yas-minor-mode . yas-reload-all)
  :hook (org-mode . yas-global-mode-enable-in-buffer)
  :hook (LaTeX-mode . yas-global-mode-enable-in-buffer)
  :custom
  (yas-snippet-dirs '("~/.emacs.d/snippets"))
  ;; :config
  ;; (add-to-list 'yas-snippet-dirs (expand-file-name "snippets" user-emacs-directory ))
  :config
  (yas-reload-all)
  )

(use-package tempel :ensure t
  :bind (("M-+" . tempel-complete) ;; Alternative tempel-expand
         ("M-*" . tempel-insert))
  ;; :general
  ;; ("M-p +" 'tempel-complete) ;; M-p completion prefix; see `cape'
  ;; (my/leader-keys
  ;;   "ti" '(tempel-insert :wk "tempel insert"))
  ;; (:keymaps 'tempel-map
  ;;        "TAB" 'tempel-next) ;; progress through fields via `TAB'
  :init
  (defun tempel-setup-capf ()
    (add-hook 'completion-at-point-functions #'tempel-expand))

  :hook (conf-mode . tempel-setup-capf)
  :hook (prog-mode . tempel-setup-capf)
  :hook (text-mode . tempel-setup-capf)
  )

(use-package tempel-collection :ensure t :defer t)

(use-package simple-httpd :ensure t
  :commands httpd-serve-directory)

(use-package htmlize :ensure t :defer t)

(use-package doom-snippets :ensure (:host github :repo "doomemacs/snippets" :files ("*.el" "*"))
  :after yasnippet)

(use-package yasnippet-snippets :ensure t
  :after yasnippet)

(use-package smart-mode-line
  :ensure t
  :defer 1
  :init
  ;; Prevent Emacs from prompting to mark the theme as safe on startup
  (setq sml/no-confirm-load-theme t)
  ;; Use the active Modus theme's mode-line colors.
  (setq sml/theme nil)

  :config
  (sml/setup)
  ;; needs to be run AFTER sml/setup.
  ;; Add 2 characters of space on the left edge
  ;; (setq-default mode-line-front-space "  ")
  )

(use-package nerd-icons
  :ensure t
  :defer t
  :custom
  ;; The Nerd Font you want to use in GUI
  ;; "Symbols Nerd Font Mono" is the default and is recommended
  ;; but you can use any other Nerd Font if you want
  (nerd-icons-font-family "Symbols Nerd Font Mono")
  )

(use-package nerd-icons-corfu :ensure t
  :defer 1
  :after corfu
  :config
  (add-to-list 'corfu-margin-formatters #'nerd-icons-corfu-formatter)

  ;; ;; Optionally:
  ;; (setq nerd-icons-corfu-mapping
  ;;	'((array :style "cod" :icon "symbol_array" :face font-lock-type-face)
  ;;         (boolean :style "cod" :icon "symbol_boolean" :face font-lock-builtin-face)
  ;;         ;; You can alternatively specify a function to perform the mapping,
  ;;         ;; use this when knowing the exact completion candidate is important.
  ;;         ;; Don't pass `:face' if the function already returns string with the
  ;;         ;; face property, though.
  ;;         (file :fn nerd-icons-icon-for-file :face font-lock-string-face)
  ;;         ;; ...
  ;;         (t :style "cod" :icon "code" :face font-lock-warning-face)))
  ;; If you add an entry for t, the library uses that as fallback.
  ;; The default fallback (when it's not specified) is the ? symbol.

  ;; The Custom interface is also supported for tuning the variable above.
  )

(use-package nerd-icons-completion :ensure t
  :defer 1
  :after marginalia
  ;; :disabled ;;
  :config
  (nerd-icons-completion-mode)
  (add-hook 'marginalia-mode-hook #'nerd-icons-completion-marginalia-setup))

(use-package nerd-icons-dired :ensure t
  :hook
  (dired-mode . nerd-icons-dired-mode))

(use-package nerd-icons-mode-line
  :disabled
  :after smart-mode-line
  :ensure  (:host github :repo "grolongo/nerd-icons-mode-line")
  :custom
  (nerd-icons-mode-line-v-adjust 0.1) ; default value
  (nerd-icons-mode-line-size 1.0) ; default value
  :config (nerd-icons-mode-line-global-mode t))

(use-package nerd-icons-ibuffer
  ;; :disabled
  :ensure t
  :hook (ibuffer-mode . nerd-icons-ibuffer-mode))

;; (use-package symbol-overlay :ensure t)

(use-package transient :ensure t :defer t)

(use-package casual-suite :ensure t
  :bind (
         ;; ("M-g" . casual-avy-tmenu)
         ;; ("C-o" . casual-editkit-main-tmenu)
         :map calc-mode-map
         ("C-o" . casual-calc-tmenu)
         :map dired-mode-map
         ("C-o" . casual-dired-tmenu)
         :map isearch-mode-map
         ("C-o" . casual-isearch-tmenu)
         :map ibuffer-mode-map
         ("C-o" . casual-ibuffer-tmenu)
         ("F" . casual-ibuffer-filter-tmenu)
         ("s" . casual-ibuffer-sortby-tmenu)
         :map Info-mode-map
         ("C-o" . casual-info-tmenu)
         :map reb-mode-map
         ("C-o" . casual-re-builder-tmenu)
         :map reb-lisp-mode-map
         ("C-o" . casual-re-builder-tmenu)
         :map bookmark-bmenu-mode-map
         ("C-o" . casual-bookmarks-tmenu)
         :map org-agenda-mode-map
         ("C-o" . casual-agenda-tmenu)
         :map symbol-overlay-map
         ("C-o" . casual-symbol-overlay-tmenu)
         ))


;; :config
;; (keymap-set calc-mode-map "C-o" #'casual-calc-tmenu)
;; (keymap-set dired-mode-map "C-o" #'casual-dired-tmenu)
;; (keymap-set isearch-mode-map "C-o" #'casual-isearch-tmenu)
;; (keymap-set ibuffer-mode-map "C-o" #'casual-ibuffer-tmenu)
;; (keymap-set ibuffer-mode-map "F" #'casual-ibuffer-filter-tmenu)
;; (keymap-set ibuffer-mode-map "s" #'casual-ibuffer-sortby-tmenu)
;; (keymap-set Info-mode-map "C-o" #'casual-info-tmenu)
;; (keymap-set reb-mode-map "C-o" #'casual-re-builder-tmenu)
;; (keymap-set reb-lisp-mode-map "C-o" #'casual-re-builder-tmenu)
;; (keymap-set bookmark-bmenu-mode-map "C-o" #'casual-bookmarks-tmenu)
;; (keymap-set org-agenda-mode-map "C-o" #'casual-agenda-tmenu)
;; (keymap-global-set "M-g" #'casual-avy-tmenu)
;; (keymap-set symbol-overlay-map "C-o" #'casual-symbol-overlay-tmenu)
;; (keymap-global-set "C-o" #'casual-editkit-main-tmenu)



(use-package magit
  :ensure t
  :config
  (setq magit-tramp-pipe-stty-settings 'pty)
  ;; don't show the diff by default in the commit buffer. Use `C-c C-d' to display it
  (setq magit-commit-show-diff nil)
  ;; don't show git variables in magit branch
  (setq magit-branch-direct-configure nil)
  ;; don't automatically refresh the status buffer after running a git command
  (setq magit-refresh-status-buffer nil)

  ;; set global
  (setq magit-define-global-key-bindings 'recommended)

  :bind (("C-x g" . magit-status)
         ("C-x M-g" . magit-dispatch)
         ("C-c g" . magit-dispatch)
         ("C-c f" . magit-file-dispatch)
         :map project-prefix-map
         ("A-g" . magit-project-status))
  )


;; autocorrect

(use-package ispell
  :disabled
  :if (eq system-type 'windows-nt)
  :init
  (setenv "DICTIONARY" "en_CA")
  (setenv "DICPATH" (file-name-concat (file-truename user-emacs-directory) "hunspell"))

  ;; TODO: figure out why dicpath symbol void
  ;;(setq dicpath '(file-name-concat (file-truename user-emacs-directory) "hunspell")
  ;;enUS '(file-name-concat dicpath "en_US.aff")
  ;;enCA '(file-name-concat dicpath "en_CA.aff"))

  (setq ispell-local-dictionary "en_CA")

  (when (eq system-type 'windows-nt)
    (setq ispell-hunspell-dict-paths-alist
          '(("en_US" "~/.emacs.d/hunspell/en_US.aff")
            ("en_CA" "~/.emacs.d/hunspell/en_CA.aff"))))

  :custom
  (ispell-local-dictionary "en_CA")
  (ispell-hunspell-dict-paths-alist
   '(("en_US" "~/.emacs.d/hunspell/en_US.aff")
     ("en_CA" "~/.emacs.d/hunspell/en_CA.aff")))
  )



;; jinx
(use-package jinx :ensure `,(unless (locate-library "jinx") t)
  ;; :disabled
  :defer t
  :init
  (put 'jinx-languages 'safe-local-variable #'stringp)
  :custom
  (jinx-languages "en_CA")
  :hook (elpaca-after-init
         . (lambda ()
             (run-with-idle-timer
              1 nil (lambda ()
                      (require 'jinx nil t)
                      (when (fboundp 'global-jinx-mode)
                        (global-jinx-mode 1))))))
  :bind (("M-$" . jinx-correct)
         ("C-M-$" . jinx-languages)))

;; flyspell

(use-package flyspell :ensure nil
  :disabled
  :hook ((text-mode . flyspell-mode)
         ;; (prog-mode . flyspell-prog-mode)
         )
  ;; :config
  ;; (add-hook 'text-mode-hook 'flyspell-mode)
  ;; (add-hook 'prog-mode-hook 'flyspell-prog-mode)
  )

(use-package flyspell-correct  :ensure t
  ;; :disabled
  :after flyspell
  :bind (:map flyspell-mode-map ("C-;" . flyspell-correct-wrapper)))

(use-package flyspell-correct-avy-menu :ensure t
  :disabled
  ;; :disabled
  :after flyspell-correct)

;; avoid flyspell with corfu as flyspell is blocking, causing input delay
(use-package flyspell-correct-popup :ensure t
  :disabled
  :after flyspell-correct)

(use-package async :ensure t
  :hook (dired-mode . dired-async-mode))

(use-package dired
  :ensure nil
  :commands (dired dired-jump)
  :bind (("C-x C-j" . dired-jump))
  :hook (dired-mode . auto-revert-mode)
  :custom
  ;; -a: all files, -l: long format, -h: human-readable sizes, -v: natural sort
  ;; (dired-listing-switches "-lagho --group-directories-first")
  (dired-listing-switches "-lA --human-readable --group-directories-first --no-group")
  ;; GNU ls is known to support --dired; skip the startup probe, which lists
  ;; the target directory and is very slow on network mounts.
  (dired-use-ls-dired t)

  (dired-recursive-copies 'always)
  (dired-create-destination-dirs 'ask)
  (dired-make-directory-clickable t)
  (dired-mouse-drag-files t)
  (dired-kill-when-opening-new-dired-buffer t)   ;; Tidy up open buffers by default
  (dired-clean-confirm-killing-deleted-buffers nil)
  (dired-dwim-target t)
  :config
  ;; External GNU `ls' does one synchronous stat per entry when using `-l',
  ;; which is very slow over high-latency network filesystems (e.g. CIFS).
  ;; Emacs' built-in `ls-lisp' uses `file-attributes' and benefits from the
  ;; kernel's metadata cache, so use it for network mounts.
  (defun my/network-filesystem-p (dir)
    "Return non-nil if DIR is on a network filesystem."
    (and (not (file-remote-p dir))
         (file-readable-p "/proc/self/mountinfo")
         (let* ((path (file-name-as-directory (file-truename dir)))
                (best-len -1)
                (best-type nil))
           (with-temp-buffer
             (insert-file-contents "/proc/self/mountinfo")
             (goto-char (point-min))
             (while (not (eobp))
               (let* ((line (buffer-substring-no-properties
                             (line-beginning-position) (line-end-position)))
                      (sep (string-search " - " line)))
                 (when sep
                   (let* ((left (split-string (substring line 0 sep) " " t))
                          (right (split-string (substring line (+ sep 3)) " " t))
                          (mnt (nth 4 left))
                          (fstype (car right)))
                     (when (and (>= (length mnt) best-len)
                                (string-prefix-p
                                 (file-name-as-directory mnt) path))
                       (setq best-len (length mnt)
                             best-type fstype)))))
               (forward-line 1)))
           (and best-type
                (string-match-p
                 "\\`\\(?:cifs\\|smb3\\|smbfs\\|nfs\\|nfs4\\|9p\\|davfs\\|afpfs\\|fuse\\.\\(?:sshfs\\|rclone\\)\\)"
                 best-type)))))
  (defun my/dired-insert-directory (orig dir &rest args)
    "Use `ls-lisp' for DIR when it resides on a network filesystem."
    (if (my/network-filesystem-p dir)
        (let ((ls-lisp-use-insert-directory-program nil))
          (apply orig dir args))
      (apply orig dir args)))
  (advice-add 'dired-insert-directory :around #'my/dired-insert-directory))

(use-package dired-x
  ;; :disabled
  :ensure nil
  :after dired
  :config
  (setq dired-omit-files (concat dired-omit-files "\\|^\\..+$")))

(use-package dired-rsync :ensure t
  :after dired
  :bind (:map dired-mode-map
              ("C-c C-r" . dired-rsync)))

(use-package dired-rsync-transient
  :after dired
  :bind (:map dired-mode-map
              ("C-c C-x" . dired-rsync-transient)))


;; Additional syntax highlighting for dired
(use-package diredfl
  :ensure t
  :hook
  ((dired-mode . diredfl-mode)
   ;; highlight parent and directory preview as well
   (dirvish-directory-view-mode . diredfl-mode))
  :config
  (set-face-attribute 'diredfl-dir-name nil :bold t))

(use-package dirvish
  :ensure t
  :defer 1
  :bind (:map dirvish-mode-map
              ;; left click for expand/collapse dir or open file
              ("<mouse-1>" . dirvish-subtree-toggle-or-open)
              ;; middle click for opening file / entering dir in other window
              ("<mouse-2>" . dired-mouse-find-file-other-window)
              ;; right click for opening file / entering dir
              ("<mouse-3>" . dired-mouse-find-file)
              ([remap dired-sort-toggle-or-edit] . dirvish-quicksort)
              ([remap dired-do-redisplay] . dirvish-ls-switches-menu)
              ([remap dired-do-copy] . dirvish-yank-menu)
              ("?"   . dirvish-dispatch)
              ("q"   . dirvish-quit)
              ("a"   . dirvish-quick-access)
              ("f"   . dirvish-file-info-menu)
              ("x"   . dired-do-delete)
              ("X"   . dired-do-flagged-delete)
              ("y"   . dirvish-yank-menu)
              ("s"   . dirvish-quicksort)
              ("TAB" . dirvish-subtree-toggle)
              ("M-t" . dirvish-layout-toggle)
              ("M-b" . dirvish-history-go-backward)
              ("M-f" . dirvish-history-go-forward)
              ("M-n" . dirvish-narrow)
              ("M-m" . dirvish-mark-menu)
              ("M-s" . dirvish-setup-menu)
              ("M-e" . dirvish-emerge-menu))
  :bind ("C-c f" . dirvish-fd)
  :config
  (dirvish-override-dired-mode 1)
  (dirvish-peek-mode 1)
  (advice-add 'dirvish-peek-update-h :around
              #'my/without-new-remote-connections)
  (dirvish-side-follow-mode 1)

  :custom
  ;; Avoid attributes that hit the filesystem for every entry:
  ;; `file-size' and `collapse' call `directory-files' on every subdirectory,
  ;; and `nerd-icons' checks for `.git'/`.gitmodules' in every directory.
  ;; On network mounts (e.g. CIFS under /mnt/enterprise) those extra round
  ;; trips make opening large directories take minutes.
  (dirvish-attributes
   '(vc-state git-msg subtree-state file-time))

  (dirvish-mode-line-format '(:left (sort symlink) :right (vc-info yank index)))
  (dirvish-header-line-height '(25 . 35))
  (dirvish-side-width 38)
  (dirvish-header-line-format '(:left (path) :right (free-space))))

;;; TRAMP

(use-package tramp
  :defer t
  :ensure nil
  :config
  ;; On Windows, TRAMP's "ssh" and "sshx" methods need two adjustments:
  ;; - init.el puts Git's usr/bin first in `exec-path', so "ssh" resolves
  ;;   to Git's ssh, which looks for keys in Emacs's HOME (%APPDATA%\.ssh)
  ;;   and fails host key verification / authentication. Use Windows
  ;;   OpenSSH explicitly.
  ;; - Emacs subprocesses on Windows have no pty, so OpenSSH must be told
  ;;   to allocate a remote tty (-t -t); otherwise the remote shell is
  ;;   non-interactive and TRAMP waits forever for a prompt. The stock
  ;;   sshx RemoteCommand quoting also prevents its login shell starting.
  (when (eq system-type 'windows-nt)
    (let* ((root (or (getenv "SystemRoot") (getenv "windir") "C:/Windows"))
           (ssh (expand-file-name "System32/OpenSSH/ssh.exe" root)))
      (dolist (name '("ssh" "sshx"))
        (let* ((method (assoc name tramp-methods))
               (program (and method (assoc 'tramp-login-program (cdr method))))
               (args (and method (assoc 'tramp-login-args (cdr method)))))
          (when (and program (file-exists-p ssh))
            (setcar (cdr program) ssh))
          (when args
            (setcar (cdr args)
                    '(("-l" "%u") ("-p" "%p") ("%c") ("%w") ("-e" "none")
                      ("-t" "-t") ("%h"))))))))

  (when (eq system-type 'windows-nt)
    (let ((method (assoc "sshx" tramp-methods)))
      (when (and method (not (assoc 'tramp-direct-async (cdr method))))
        (setcdr method
                (append (cdr method) '((tramp-direct-async ("-t" "-t"))))))))

  ;; (add-to-list 'tramp-remote-path 'tramp-own-remote-path)

  ;; (add-to-list 'tramp-connection-properties
  ;;           (list (regexp-quote "/ssh:acer-hxia:")
  ;;             "remote-shell" "/usr/bin/bash"))

  ;;; various perf improvements
  (setq remote-file-name-inhibit-locks t
        tramp-use-scp-direct-remote-copying t
        remote-file-name-inhibit-auto-save-visited t)

  (setq tramp-copy-size-limit (* 1024 1024) ;; 1MB
        tramp-verbose 2)

  ;; (with-eval-after-load 'tramp
  (with-eval-after-load 'compile
    (remove-hook 'compilation-mode-hook #'tramp-compile-disable-ssh-controlmaster-options))
  ;; )

  ;; Enable full-featured Dirvish over TRAMP on ssh connections
  ;; https://www.gnu.org/software/tramp/#Improving-performance-of-asynchronous-remote-processes

  (connection-local-set-profile-variables
   'remote-direct-async-process
   '((tramp-direct-async-process . t)))

  (connection-local-set-profiles
   '(:application tramp :protocol "ssh")
   'remote-direct-async-process)

  (connection-local-set-profiles
   '(:application tramp :protocol "sshx")
   'remote-direct-async-process)

  (connection-local-set-profiles
   '(:application tramp :protocol "plink")
   'remote-direct-async-process)

  (connection-local-set-profiles
   '(:application tramp :protocol "plinkx")
   'remote-direct-async-process)


  ;; (setq tramp-direct-async-process t)

  ;; (if (eq system-type 'windows-nt)
  ;;     (progn
  ;;	(connection-local-set-profiles
  ;;	 '(:application tramp :protocol "plinkx")
  ;;	 'remote-direct-async-process)
  ;;	(setq tramp-default-method "plinkx"))
  ;;   (progn
  ;;     (connection-local-set-profiles
  ;;      '(:application tramp :protocol "ssh")
  ;;      'remote-direct-async-process)
  ;;     )
  ;;   )


  ;; (when (eq system-type 'window-nt)
  ;;   )

  ;; Tips to speed up connections
  (setq tramp-verbose 0)
  (setq tramp-chunksize nil)
  (setq tramp-ssh-controlmaster-options nil)

  (with-eval-after-load 'project-x
    (advice-add 'project-x-try-local :around
                (lambda (orig dir &rest args)
                  (unless (file-remote-p dir) (apply orig dir args)))))
  (with-eval-after-load 'project
    ;; project.el VC root detection is cheap on rpc (1.3s uncached, cached after);
    ;; keep it disabled on slow shell-TRAMP methods.
    (advice-add 'project-try-vc :around
                (lambda (orig dir &rest args)
                  (if (and (file-remote-p dir)
                           (not (equal (file-remote-p dir 'method) "rpc")))
                      nil
                    (apply orig dir args)))))

  (setq backup-enable-predicate
        (lambda (name)
          (and (not (file-remote-p name))
               (normal-backup-enable-predicate name))))

  (connection-local-set-profiles
   '(:application tramp :protocol "scp") 'remote-direct-async-process)
  (connection-local-set-profiles
   '(:application tramp :protocol "scpx") 'remote-direct-async-process)

  ;; Always use UTF-8 with Unix (LF) line endings for TRAMP files, regardless
  ;; of the local platform's default coding system.  New remote buffers also
  ;; need the hook because they otherwise inherit the local default.
  (add-to-list 'file-coding-system-alist
               `(,tramp-file-name-regexp . utf-8-unix))
  (defun my/remote-file-use-utf8-unix ()
    "Use UTF-8 with Unix line endings for a visited remote file."
    (when (file-remote-p buffer-file-name)
      (setq-local buffer-file-coding-system 'utf-8-unix)))
  (add-hook 'find-file-hook #'my/remote-file-use-utf8-unix)
  )

(use-package tramp-rpc
  :after tramp
  :ensure `,(unless (locate-library "tramp-rpc")
              '(tramp-rpc :host github
                          :repo "https://github.com/ArthurHeymans/emacs-tramp-rpc"
                          :files ("lisp/*.el" :defaults)))
  :config
  (defun my/tramp-rpc-deploy-dereference-binary (orig vec local-path &rest args)
    (apply orig vec (file-truename local-path) args))
  (with-eval-after-load 'tramp-rpc-deploy
    (advice-add 'tramp-rpc-deploy--transfer-binary :around
                #'my/tramp-rpc-deploy-dereference-binary))
  ;; Elpaca's Windows copies hide the source checkout from auto-detection.
  (setq tramp-rpc-deploy-source-directory
        (expand-file-name "elpaca/sources/emacs-tramp-rpc" user-emacs-directory))
  ;; Windows SSH clients cannot pass session file descriptors through a
  ;; ControlMaster.  The RPC server connection itself remains persistent.
  (when (eq system-type 'windows-nt)
    (setq tramp-rpc-call-timeout 120
          tramp-rpc-use-controlmaster nil
          ;; Avoid extra `ssh -t -t' processes with local ConPTYs on Windows.
          tramp-rpc-use-direct-ssh-pty nil
          tramp-rpc-ssh-args
          (list "-F" (expand-file-name ".ssh/config" (getenv "USERPROFILE")))
          tramp-rpc-ssh-options
          '("BatchMode=yes" "PasswordAuthentication=no" "StrictHostKeyChecking=yes"))
    (connection-local-set-profile-variables
     'tramp-rpc-wsl2-manual-server
     '((tramp-rpc-deploy-never-deploy . t)
       (tramp-rpc-deploy-remote-binary-path
        . "/home/hxia/.local/bin/tramp-rpc-server")))
    (connection-local-set-profiles
     '(:application tramp :protocol "rpc" :machine "wsl2")
     'tramp-rpc-wsl2-manual-server))
  ;; Process delivery timers recurse deeply during bursts of many concurrent
  ;; remote processes; default 1600 causes excessive-lisp-nesting hangs there.
  (setq max-lisp-eval-depth 8000
        max-specpdl-size 8000))

;; declare linux specific packages here

;; (use-package vterm
;;   :unless (eq system-type 'windows-nt)
;;   :ensure (vterm :post-build
;;       (progn
;;         (setq vterm-always-compile-module t)
;;         (require 'vterm)
;;         ;;print compilation info for elpaca
;;         (with-current-buffer (get-buffer-create vterm-install-buffer-name)
;;           (goto-char (point-min))
;;           (while (not (eobp))
;;             (message "%S"
;;              (buffer-substring (line-beginning-position)
;;                        (line-end-position)))
;;             (forward-line)))
;;         (when-let* ((so (expand-file-name "./vterm-module.so"))
;;                 ((file-exists-p so)))
;;           (make-symbolic-link
;;            so (expand-file-name (file-name-nondirectory so)
;;                     "../../builds/vterm")
;;            'ok-if-already-exists))))
;;   :commands (vterm vterm-other-window)
;;   :hook (vterm-mode .  (lambda () (display-line-numbers-mode -1)))
;;   ;; :general
;;   ;; (+general-global-application
;;   ;;  "t" '(:ignore t :which-key "terminal")
;;   ;;  "tt" 'vterm-other-window
;;   ;;  "t." 'vterm)
;;   ;; :config
;;   ;; (evil-set-initial-state 'vterm-mode 'emacs)
;;   )

;; (use-package vterm-toggle :ensure t
;;   :unless (eq system-type 'windows-nt)
;;   :commands (vterm-toggle vterm-toggle-cd)
;;   :bind (("<f2>" . vterm-toggle) ("C-<f2>" . vterm-toggle-cd))
;;   :bind (:map vterm-mode-map ("s-n" . vterm-toggle-forward) ("s-p" . vterm-toggle-backward) ))

(use-package ghostel :ensure `,(unless (locate-library "ghostel") t)
  :bind (("C-x m" . ghostel)
         :map ghostel-semi-char-mode-map
         ("C-s"  . consult-line)
         ("C-k"  . my/ghostel-send-C-k-and-kill)
         ;; I'm used to go up/down the shell history with M-n/p from eshell
         ;; Simulate this behavior in ghostel by sending C-p and C-n
         ("M-p" . (lambda () (interactive) (ghostel-send-key "p" "ctrl")))
         ("M-n" . (lambda () (interactive) (ghostel-send-key "n" "ctrl")))
         :map project-prefix-map
         ("m" . ghostel-project)
         ("M" . ghostel-project-list-buffers))
  :config
  (when (eq system-type 'windows-nt)
    ;; (setq ghostel-shell '("C:/msys64/usr/bin/bash.exe" "-i" "-l"))
    (setq ghostel-shell '("C:/Program Files/Git/bin/bash.exe"))
    )

  (defun my/ghostel-send-C-k-and-kill ()
    "Send `C-k' to ghostel. Like normal Emacs `C-k'.  Kill to end of line and put content in kill-ring."
    (interactive)
    (kill-ring-save (point) (line-end-position))
    (ghostel-send-key "k" "ctrl"))

  (add-to-list 'project-switch-commands '(ghostel-project "Ghostel") t)
  (add-to-list 'project-switch-commands '(ghostel-project-list-buffers "Ghostel buffers") t)
  (add-to-list 'ghostel-eval-cmds '("magit-status-setup-buffer" magit-status-setup-buffer)))

(use-package ghostel-compile
  :after ghostel
  :ensure nil
  :disabled
  ;; :hook (elpaca-after-init . ghostel-compile-global-mode)
  ;; :bind ("C-c c" . ghostel-compile)
  )

(use-package ghostel-eshell :after ghostel
  :hook (eshell-load . ghostel-eshell-visual-command-mode))

;; indent-bars, since it has (optional) treesitter support
(use-package indent-bars :ensure t
  ;; :unless (eq system-type 'windows-nt)

  :hook ((python-base-mode yaml-mode html-mode c-mode c++-mode) . indent-bars-mode)
  :hook ((python-ts-mode yaml-ts-mode html-ts-mode c-ts-mode c++-ts-mode) . indent-bars-mode)
  :custom ;; https://github.com/jdtsmith/indent-bars/wiki/indent%E2%80%90bars-config-Wiki#tree-sitter-config
  (indent-bars-treesit-support t) ;; enable treesit
  (indent-bars-no-descend-lists 'skip) ; prevent extra bars in nested lists + skip intermediate bars
  ;; SET EITHER NO_DESCEND_LISTS OR TS_WRAP, NOT BOTH!
  ;; (indent-bars-treesit-wrap '((python argument_list parameters
  ;;                      list list_comprehension
  ;;                      dictionary dictionary_comprehension
  ;;                      parenthesized_expression subscript)
  ;;                  (c argument_list parameter_list init_declarator parenthesized_expression)
  ;;                  (toml table array comment)
  ;;                  (yaml block_mapping_pair comment)
  ;;                  ))
  (indent-bars-treesit-scope '((python function_definition class_definition for_statement
                                       if_statement with_statement while_statement)))
  (indent-bars-treesit-ignore-blank-lines-types '("module")))

(use-package editorconfig ;; enable integration with indent-bars
  :demand t
  :config
  (defun oxcl/update-indent-bars-with-editorconfig (size)
    (when (bound-and-true-p indent-bars-mode)
      (setq indent-bars-spacing-override size)
      (indent-bars-reset)))
  (dolist (_mode editorconfig-indentation-alist)
    (let ((_varlist (cdr _mode)))
      (setcdr _mode (append '((_ . oxcl/update-indent-bars-with-editorconfig))
                            (if (listp _varlist) _varlist `(,_varlist))))))
  (editorconfig-mode 1))


;; Tree-sitter, at least until it works on Windows

(use-package treesit
  :ensure nil
  ;; :unless (eq system-type 'windows-nt)
  :mode (("\\.tsx\\'" . tsx-ts-mode))
  :preface
  (defun mp-setup-install-grammars ()
    "Install Tree-sitter grammars if they are absent."
    (interactive)
    (dolist (grammar
             ;; Note the version numbers. These are the versions that
             ;; are known to work with Combobulate *and* Emacs.
             '((css . ("https://github.com/tree-sitter/tree-sitter-css" "v0.20.0"))
               (go . ("https://github.com/tree-sitter/tree-sitter-go" "v0.20.0"))
               (html . ("https://github.com/tree-sitter/tree-sitter-html" "v0.20.1"))
               (javascript . ("https://github.com/tree-sitter/tree-sitter-javascript" "v0.20.1" "src"))
               (json . ("https://github.com/tree-sitter/tree-sitter-json" "v0.20.2"))
               (markdown . ("https://github.com/ikatyang/tree-sitter-markdown" "v0.7.1"))
               (python . ("https://github.com/tree-sitter/tree-sitter-python" "v0.20.4"))
               (rust . ("https://github.com/tree-sitter/tree-sitter-rust" "v0.21.2"))
               (toml . ("https://github.com/tree-sitter/tree-sitter-toml" "v0.5.1"))
               (tsx . ("https://github.com/tree-sitter/tree-sitter-typescript" "v0.20.3" "tsx/src"))
               (typescript . ("https://github.com/tree-sitter/tree-sitter-typescript" "v0.20.3" "typescript/src"))
               (yaml . ("https://github.com/ikatyang/tree-sitter-yaml" "v0.5.0"))
               (vue . ("https://github.com/ikatyang/tree-sitter-vue"))))
      (add-to-list 'treesit-language-source-alist grammar)
      ;; Only install `grammar' if we don't already have it
      ;; installed. However, if you want to *update* a grammar then
      ;; this obviously prevents that from happening.
      (unless (treesit-language-available-p (car grammar))
        (treesit-install-language-grammar (car grammar)))))

  ;; Optional. Combobulate works in both xxxx-ts-modes and
  ;; non-ts-modes.

  ;; You can remap major modes with `major-mode-remap-alist'. Note
  ;; that this does *not* extend to hooks! Make sure you migrate them
  ;; also

  ;;;;treesit-auto  is supposed to handle this
  (if (treesit-available-p)
      (dolist (mapping
               '((python-mode . python-ts-mode)
                 (css-mode . css-ts-mode)
                 (typescript-mode . typescript-ts-mode)
                 (js2-mode . js-ts-mode)
                 (bash-mode . bash-ts-mode)
                 (conf-toml-mode . toml-ts-mode)
                 ;; (go-mode . go-ts-mode)
                 (css-mode . css-ts-mode)
                 (json-mode . json-ts-mode)
                 (js-json-mode . json-ts-mode)
                 (yaml-mode . yaml-ts-mode)
                 ))
        (add-to-list 'major-mode-remap-alist mapping))
    ;; (setq major-mode-remap-alist nil) ;; TODO: verify if this breaks anything
    )

  ;; finish this later
  ;; (setq c-ts-mode-hook c-mode-hook)
  ;; (setq c++-ts-mode-hook c++-mode-hook)

  :config
  ;; if eq windows-nt doesn't fucking work
  (mp-setup-install-grammars)
  ;; Do not forget to customize Combobulate to your liking:
  ;;
  ;;  M-x customize-group RET combobulate RET
  ;;
  ;; (use-package combobulate
  ;;   :custom
  ;;   ;; You can customize Combobulate's key prefix here.
  ;;   ;; Note that you may have to restart Emacs for this to take effect!
  ;;   (combobulate-key-prefix "C-c o")
  ;;   :hook ((prog-mode . combobulate-mode))
  ;;   ;; Amend this to the directory where you keep Combobulate's source
  ;;   ;; code.
  ;;   :load-path ("path-to-git-checkout-of-combobulate"))
  )

(use-package nix-mode
  :unless (eq system-type 'windows-nt)
  :ensure t
  :mode "\\.nix\\'")

(use-package envrc :ensure t
  ;; :disabled
  :defer t
  :config
  (setq envrc-remote t)
  (setq envrc-supported-tramp-methods '("plinkx" "sshx" "plink" "ssh" "rpc"))
  :hook (elpaca-after-init
         . (lambda () (run-with-idle-timer 1 nil #'envrc-global-mode 1))))

(use-package pet :ensure t
  :disabled
  :hook (python-base-mode . (lambda (pet-mode -10))))
;; :hook (elpaca-after-init . (lambda ()  (progn

;;					   ;; (add-hook 'python-base-mode-hook
;;					   ;;		  (lambda ()
;;					   ;;           (setq-local python-shell-interpreter (pet-executable-find "python")
;;					   ;;				python-shell-virtualenv-root (pet-virtualenv-root))

;;					   ;;           (pet-eglot-setup)
;;					   ;;           (eglot-ensure)

;;					   ;;           ;; (pet-flycheck-setup)
;;					   ;;           ;; (flycheck-mode)

;;					   ;;           ;; (setq-local lsp-jedi-executable-command
;;					   ;;           ;;		 (pet-executable-find "jedi-language-server"))

;;					   ;;           ;; (setq-local lsp-pyright-python-executable-cmd python-shell-interpreter
;;					   ;;           ;;		 lsp-pyright-venv-path python-shell-virtualenv-root)

;;					   ;;           ;; (lsp)

;;					   ;;           (setq-local dap-python-executable python-shell-interpreter)

;;					   ;;           (setq-local python-pytest-executable (pet-executable-find "pytest"))

;;					   ;;           (when-let ((ruff-executable (pet-executable-find "ruff")))
;;					   ;;             (setq-local ruff-format-command ruff-executable)
;;					   ;;             (ruff-format-on-save-mode))

;;					   ;;           (when-let ((black-executable (pet-executable-find "black")))
;;					   ;;             (setq-local python-black-command black-executable)
;;					   ;;             (python-black-on-save-mode))

;;					   ;;           (when-let ((isort-executable (pet-executable-find "isort")))
;;					   ;;             (setq-local python-isort-command isort-executable)
;;					   ;;             (python-isort-on-save-mode))))
;;					   (add-hook 'python-base-mode-hook 'pet-mode -10)


;;					   ))))


(use-package tomlparse :ensure t :defer t)
(use-package yaml :ensure t :defer t)

(use-package markdown-mode
  :ensure t
  :mode ("README\\.md\\'" . gfm-mode)
  :init (setq markdown-command "pandoc")
  :bind (:map markdown-mode-map
              ("C-c C-e" . markdown-do))
  :hook (markdown-mode . visual-line-mode))

(use-package websocket :ensure t :defer t)
(use-package zmq :ensure `,(unless (locate-library "zmq") t) :defer t)

(use-package jupyter
  ;; :ensure t
  :disabled
  :commands (jupyter-run-server-repl jupyter-run-repl jupyter-server-list-kernels) ; Define commands to load the package
  :init
  ;; Optional: Add configuration for org-mode integration
  (eval-after-load 'jupyter-org-extensions
    '(unbind-key "C-c h" jupyter-org-interaction-mode-map))
  )

(use-package drepl
  :unless (eq system-type 'windows-nt)
  :ensure t)

(use-package code-cells
  :ensure t
  :hook (python-base-mode . code-cells-mode-maybe )
  ;; :config
  ;; (setq code-cells-convert-ipynb-style '(("pandoc" "--to" "ipynb" "--from" "org")
  ;;					 ("pandoc" "--to" "org" "--from" "ipynb" "--extract-media" "./ipynb-images/")
  ;;					 (lambda () #'org-mode)))
  :bind (:map code-cells-mode-map
              ("M-p" . code-cells-backward-cell)
              ("M-n" . code-cells-forward-cell)
              ("C-c C-c" . code-cells-eval)
              ([remap jupyter-eval-line-or-region] . code-cells-eval)
              ;; figure out how to make all this work with use-package later
              ;; ([remap evil-search-next] . (lambda () (code-cells-speed-key 'code-cells-forward-cell))) ;; n
              ;; ([remap evil-paste-after] .  (lambda () (code-cells-speed-key 'code-cells-backward-cell))) ;; p
              ;; ([remap evil-backward-word-begin] . (lambda () (code-cells-speed-key 'code-cells-eval-above))) ;; b
              ;; ([remap evil-forward-word-end] . (lambda () (code-cells-speed-key 'code-cells-eval))) ;; e
              ;; ([remap evil-jump-forward] . (lambda () (code-cells-speed-key 'outline-cycle))) ;; TAB

              ;; ([remap evil-search-next] . (lambda () (interactive) (code-cells-speed-key 'code-cells-forward-cell))) ;; n
              ;; ([remap evil-paste-after] .  (lambda () (interactive)  (code-cells-speed-key 'code-cells-backward-cell))) ;; p
              ;; ([remap evil-backward-word-begin] . (lambda () (interactive)  (code-cells-speed-key 'code-cells-eval-above))) ;; b
              ;; ([remap evil-forward-word-end] . (lambda () (interactive)  (code-cells-speed-key 'code-cells-eval))) ;; e
              ;; ([remap evil-jump-forward] . (lambda () (interactive)  (code-cells-speed-key 'outline-cycle))) ;; TAB

              ;; ([remap evil-search-next] . (code-cells-speed-key 'code-cells-forward-cell)) ;; n
              ;; ([remap evil-paste-after] . (code-cells-speed-key 'code-cells-backward-cell)) ;; p
              ;; ([remap evil-backward-word-begin] . (code-cells-speed-key 'code-cells-eval-above)) ;; b
              ;; ([remap evil-forward-word-end] . (code-cells-speed-key 'code-cells-eval)) ;; e
              ;; ([remap evil-jump-forward] . (code-cells-speed-key 'outline-cycle)) ;; TAB
              ))


(use-package treesit-auto :defer 1
  ;; :unless (eq system-type 'windows-nt)
  :ensure t
  :custom
  (treesit-auto-install 'prompt)
  :config
  (treesit-auto-add-to-auto-mode-alist '(c cpp python rust toml yaml json html css markdown typescript tsx dockerfile bash))
  (global-treesit-auto-mode))


;;https://gitlab.com/magus/mes/-/blob/main/lisp/mes-dev-misc-work.el
;; https://magnus.therning.org/2023-11-16-using-the-golang-mode-shipped-with-emacs.html
(use-package go-ts-mode
  :ensure nil
  :after treesit
  :hook
  (go-ts-mode . eglot-ensure)
  (go-ts-mode . (lambda ()
                  (add-hook 'before-save-hook #'eglot-format-buffer t t)
                  (add-hook 'before-save-hook #'eglot-code-action-organize-imports t t)))
  :mode (("\\.go\\'" . go-ts-mode)
         ("/go\\.mod\\'" . go-mod-ts-mode))
  :init
  (add-to-list 'treesit-language-source-alist
               '(go "https://github.com/tree-sitter/tree-sitter-go"))
  (add-to-list 'treesit-language-source-alist
               '(gomod "https://github.com/camdencheek/tree-sitter-go-mod"))
  ;; (dolist (lang '(go gomod)) (treesit-install-language-grammar lang))
  ;; (add-to-list 'major-mode-remap-alist '(go-mode . go-ts-mode))
  ;; (add-to-list 'major-mode-remap-alist '(go-mod-mode . go-mod-ts-mode))

  ;; :custom
  ;; (lsp-go-use-gofumpt t) TODO: fix me!
  ;; :general
  ;; (mes/despot-def go-ts-mode-map
  ;;   "=" `("format" . ,(make-sparse-keymap))
  ;;   "=b" '("buf" . eglot-format-buffer)
  ;;   "=i" '("imports" . eglot-code-action-organize-imports)
  ;;   "=r" '("region" . eglot-format)
  ;;   "a" '("code action" . eglot-code-actions)
  ;;   "b" `("backend" . ,(make-sparse-keymap))
  ;;   "br" '("reconnect" . eglot-reconnect)
  ;;   "bR" '("restart" . eglot)
  ;;   "bs" '("shutdown" . eglot-shutdown)
  ;;   "bS" '("shutdown all" . eglot-shutdown-all)
  ;;   "h" `("help" . ,(make-sparse-keymap))
  ;;   "hd" '("describe" . eldoc)
  ;;   "r" `("refactor" . ,(make-sparse-keymap))
  ;;   "rr" '("rename" . eglot-rename))
  )


(use-package docker
  :ensure t
  :bind ("C-c d" . docker))

(use-package yaml-mode
  :unless (eq system-type 'windows-nt)
  :ensure t)

(use-package dockerfile-mode
  :unless (eq system-type 'windows-nt)
  :ensure t)


(use-package kkp :ensure t
  :hook (tty-setup . global-kkp-mode)
  ;; :config
  ;; (setq kkp-alt-modifier 'alt) ;; use this if you want to map the Alt keyboard modifier to Alt in Emacs (and not to Meta;;)

  ;; ;; (define-key key-translation-map (kbd "M-S-.") (kbd "M-:"))
  ;; (define-key key-translation-map (kbd "C-S-<backspace>") (kbd "C-S-<backspace>"))

  )

(use-package ultra-scroll
  :ensure t
  :defer 1
  :config
  (ultra-scroll-mode 1))




;;; init.el ends here.
(provide 'init)

;; Local Variables:
;; jinx-languages: "en_CA"
;; End:
