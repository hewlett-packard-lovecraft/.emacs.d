;;; early-init.el -- tune performance here  -*- lexical-binding: t; -*-

;; temporarily increase GC threshold during startup
(setq gc-cons-threshold most-positive-fixnum)

;; Restore to normal value after startup (e.g. 50MB)
(add-hook 'emacs-startup-hook
          (lambda () (setq gc-cons-threshold (* 50 1024 1024))))

(setq read-process-output-max (* 1024 1024))

(setq native-comp-speed 2)
;; (setq native-comp-speed 3) ;; faster but slower compile (?)

;; lsp
(setenv "LSP_USE_PLISTS" "true")

;; Elpaca
(setq package-enable-at-startup nil
      use-package-enable-imenu-support t
      use-package-compute-statistics t
      )

;; from
(setq ;; https://github.com/alexluigit/dirvish/blob/main/docs/.emacs.d.example/early-init.el
 inhibit-startup-message t ; Reduce noise at startup
 inhibit-startup-echo-area-message user-login-name
 inhibit-startup-screen t
 inhibit-default-init t
 initial-scratch-message nil
 auto-mode-case-fold nil ; Use case-sensitive `auto-mode-alist' for performance
 fast-but-imprecise-scrolling t ; More performant rapid scrolling over unfontified regions
 ffap-machine-p-known 'reject ; Don't ping things that look like domain names
 frame-inhibit-implied-resize t ; Inhibit frame resizing for performance
 idle-update-delay 1.0  ; slow down UI updates down
 inhibit-compacting-font-caches t ; Inhibit frame resizing for performance
 read-process-output-max (* 1024 1024) ; Increase how much is read from processes in a single chunk.
 redisplay-skip-fontification-on-input t ; Inhibits it for better scrolling performance.
 command-line-x-option-alist nil ; Remove irreleant command line options for faster startup
 select-active-regions 'only ; Emacs hangs when large selections contain mixed line endings.
 auto-save-list-file-prefix nil ; Disable auto-save
 create-lockfiles nil ; Disable lockfiles
 make-backup-files nil ; Disable backup files
 vc-follow-symlinks t ; Do not ask about symlink following
 custom-file (concat user-emacs-directory "custom.el") ; Place all "custom" code in a temporary file
 use-short-answers t ; y/n for yes/no
 ;; package-quickstart nil ; Prevent package.el loading packages prior to their init-file
 ;; package-enable-at-startup nil
 ;; straight-vc-git-default-clone-depth 1 ; configure straight.el
 ;; straight-check-for-modifications '(check-on-save find-when-checking)
 ;; straight-repository-branch "develop"

 )


;; Load themes, disable toolbar early to avoid flickering

(tool-bar-mode -1)
(scroll-bar-mode -1)
;; (menu-bar-mode -1)

(setq frame-resize-pixelwise nil)
(setq frame-inhibit-implied-resize t)

;; (if (eq system-type 'windows-nt) ;; light theme on Windows to match the bar
;;     (load-theme 'modus-operandi t)
;; (load-theme 'modus-vivendi t))
(load-theme 'modus-operandi t)

(setq inhibit-startup-screen t)
(setq initial-major-mode 'text-mode)
(setq initial-scratch-message nil)
