;;; early-init.el -- tune performance. here  -*- lexical-binding: t; -*-



;; temporarily increase GC threshold and disable file-name handlers during startup
(setq gc-cons-threshold most-positive-fixnum)
(defvar my/file-name-handler-alist file-name-handler-alist)
(setq file-name-handler-alist nil)

;; Restore to normal values after startup and after Elpaca finishes.
;; Merge in any handlers registered while `file-name-handler-alist' was
;; temporarily nil (e.g. TRAMP), instead of silently dropping them.
(defun my/restore-startup-performance ()
  (setq gc-cons-threshold (* 50 1024 1024)
        file-name-handler-alist
        (delete-dups
         (append (copy-sequence file-name-handler-alist)
                 (copy-sequence my/file-name-handler-alist)))))
;; Restore after after-init-hook functions (e.g. Elpaca's queue processing)
;; and before command-line file arguments are visited.
(add-hook 'after-init-hook #'my/restore-startup-performance -100)
(add-hook 'window-setup-hook #'my/restore-startup-performance)
(with-eval-after-load 'elpaca
  (add-hook 'elpaca-after-init-hook #'my/restore-startup-performance))

(setq read-process-output-max (* 4 1024 1024))

(when (eq system-type 'windows-nt)
  (setq native-comp-async-jobs-number (num-processors)))

(setq native-comp-speed 2)
;; (setq native-comp-speed 3) ;; faster but slower compile (?)

;; lsp
(setenv "LSP_USE_PLISTS" "true")

;; Elpaca
(setq package-enable-at-startup nil
      use-package-enable-imenu-support t
      ;; use-package-compute-statistics t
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
 redisplay-skip-fontification-on-input t ; Inhibits it for better scrolling performance.
 command-line-x-option-alist nil ; Remove irreleant command line options for faster startup
 select-active-regions 'only ; Emacs hangs when large selections contain mixed line endings.
 create-lockfiles nil ; Disable lockfiles
 vc-follow-symlinks t ; Do not ask about symlink following
 custom-file (concat user-emacs-directory "custom.el") ; Store Custom-generated settings separately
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
