;;; init.el --- Bootstrap further configurations -*- no-byte-compile: t; lexical-binding: nil; -*-
;;; Commentary:
;;; Code:
(setq package-enable-at-startup nil)

(defconst user-init-file
  (locate-user-emacs-file "init.el")
  "Points to init.el.")

(defconst user-local-file
  (locate-user-emacs-file "local.el")
  "Points to local.el.")

(defconst user-lisp-dir
  (locate-user-emacs-file "lisp")
  "Points to LISP configuration file directory.")

;; Force init to read .el sources by removing stale .elc files under
;; `user-lisp-dir'. auto-compile regenerates them on
;; `elpaca-after-init-hook' (see config-prelude.el), so lazy-loaded
;; code later in the session still benefits from byte-compilation.
(when (file-directory-p user-lisp-dir)
  (dolist (elc (directory-files-recursively user-lisp-dir "\\.elc\\'"))
    (message "deleting %s" elc)
    (ignore-errors (delete-file elc))))

;; (when (bound-and-true-p 'package-install-upgrade-built-in)
;;   (setq package-install-upgrade-built-in t))

;; (when (eq system-type 'windows-nt)
;;   (setq native-comp-speed -1)
;;   (setq no-native-compile t)
;;   (setq native-comp-enable-subr-trampolines nil)
;;   (setq native-comp-jit-compilation nil))

(unless (eq system-type 'windows-nt)
  (add-to-list 'default-frame-alist '(undecorated . t)))

(setq-default load-prefer-newer t)

;; Async native-comp subprocesses don't inherit our settings; without
;; this they print "Source file ... newer than byte-compiled file"
;; whenever a queued file requires another package whose .el has been
;; touched more recently than its .elc.
(setq native-comp-async-env-modifier-form
      '(setq load-prefer-newer t))

(when (and (featurep 'native-compile)
           (fboundp 'native-comp-available-p)
           (native-comp-available-p))
  (setq native-comp-async-jobs-number (max 1 (- (num-processors) 1))))

;; macOS + Homebrew GCC only: help native-comp find libemutls_w etc.
;; when Emacs is launched outside a shell (Finder, Dock, Spotlight).
(when (and (eq system-type 'darwin)
           (fboundp 'native-comp-available-p)
           (native-comp-available-p))
  (when-let* ((prefix (seq-find #'file-directory-p
                                '("/opt/homebrew" "/usr/local")))
              (gcc (expand-file-name "lib/gcc/current" prefix))
              ((file-directory-p gcc)))
    (setenv "LIBRARY_PATH"
            (mapconcat #'identity
                       (delq nil
                             (list gcc
                                   (car (file-expand-wildcards
                                         (concat gcc "/gcc/*/*")))
                                   (expand-file-name "lib" prefix)
                                   (getenv "LIBRARY_PATH")))
                       ":"))))

;; assumes gcmh exists
(setq gc-cons-threshold #x40000000)
(add-hook 'after-init-hook #'(lambda ()
                               (unless (featurep 'gcmh)
                                 (setq gc-cons-threshold 800000))))

(when (boundp 'igc-step-interval)
  (setq igc-step-interval 0))

(defconst user-early-local-file
  (locate-user-emacs-file "early-local.el")
  "Points to early-local.el.")

(when (file-exists-p user-early-local-file)
  (load-file user-early-local-file))

;; (when (and (fboundp 'native-comp-available-p)
;;            (native-comp-available-p))
;;   (setq native-comp-async-report-warnings-errors 'silent)
;;   (when (boundp 'native-comp-always-compile)
;;     (setq native-comp-always-compile t)))

;; (defvaralias
;;   'comp-deferred-compilation-deny-list
;;   'native-comp-deferred-compilation-deny-list)

(tool-bar-mode -1)
(menu-bar-mode -1)
(when (boundp 'scroll-bar-mode) (scroll-bar-mode -1))
(window-divider-mode -1)

(defcustom --default-font-size 20
  "Default frame font size."
  :group 'personal
  :type 'natnum
  :set
  #'(lambda (obj size)
      (set-default-toplevel-value obj size)
      (with-eval-after-load 'config-theme
        (--find-and-set-fonts))))

;; cl-defun is not loaded here
(defun --find-and-set-fonts ()
  (interactive)
  (let ((sarasa-mono (font-spec :family "Sarasa Mono J" :size --default-font-size))
        (iosevka (font-spec :family "Iosevka Fixed" :size --default-font-size))
        ;; serif-ed iosevka is pretty nice to look at
        (iosevka-slab (font-spec :family "Iosevka Fixed Slab" :size --default-font-size))
        (iosevka-etoile (font-spec :family "Iosevka Etoile" :size --default-font-size))
        (iosevka-aile (font-spec :family "Iosevka Aile" :size --default-font-size))
        (courier (font-spec :family "Courier" :size --default-font-size)))
    ;; Leave INHIBIT-CUSTOMIZE nil so the font lands in the `default'
    ;; face spec. Otherwise the XSETTINGS config-changed event that
    ;; arrives after a daemon's first GUI frame recalcs `default' and
    ;; reverts the frame to the system monospace font.
    (cond
     ((find-font sarasa-mono)
      (set-frame-font sarasa-mono nil t)
      (custom-set-faces `(fixed-pitch ((default . (:font ,sarasa-mono))))
                        `(variable-pitch ((default . (:font ,sarasa-mono))))
                        `(fixed-pitch-serif ((default . (:font ,sarasa-mono))))))
     ((find-font iosevka-slab)
      (set-frame-font iosevka-slab nil t)
      (custom-set-faces `(fixed-pitch ((default . (:font ,iosevka-slab))))
                        `(variable-pitch ((default . (:font ,iosevka-slab))))
                        `(fixed-pitch-serif ((default . (:font ,iosevka-slab))))))
     ((and (not (find-font iosevka-slab))
           (find-font iosevka))
      (set-frame-font iosevka nil t)
      (custom-set-faces `(fixed-pitch ((default . (:font ,iosevka))))
                        `(variable-pitch ((default . (:font ,iosevka))))
                        `(fixed-pitch-serif ((default . (:font ,iosevka)))))))
    ;; If iosevka proportional fonts are also found, use that.
    (when (find-font iosevka-etoile)
      (custom-set-faces `(variable-pitch ((default . (:font ,iosevka-etoile))))))
    (when (find-font iosevka-aile)
      (custom-set-faces `(fixed-pitch-serif ((default . (:font ,iosevka-aile))))))))

;; (--find-and-set-fonts)

;; (add-hook 'after-init-hook #'--find-and-set-fonts)
(add-hook 'server-after-make-frame-hook #'--find-and-set-fonts)
(add-hook 'elpaca-after-init-hook #'--find-and-set-fonts)
