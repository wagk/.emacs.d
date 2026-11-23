;; -*- lexical-binding: nil; -*-

;; Load core configuration that I can't work without.

;; Package stuff begin

(defmacro measure-time (&rest body)
  "Measure the time it takes to evaluate BODY."
  `(let ((time (current-time)))
     ,@body
     (message "%.06f seconds." (float-time (time-since time)))))

;; Forward declaration: `package-archives' is declared in package.el,
;; which is loaded conditionally at runtime inside bootstrap-package.
(defvar package-archives)

(defun bootstrap-package ()
  "Add package repositories and call `package-initialize'."
  (when package-enable-at-startup
    (require 'package)
    (dolist (x '(("melpa"        . "https://melpa.org/packages/")
                 ("melpa-2"      . "https://melpa.milkbox.net/packages/")
                 ("melpa-stable" . "https://stable.melpa.org/packages/")
                 ("elpy"         . "https://jorgenschaefer.github.io/packages/")
                 ("gnu"          . "https://elpa.gnu.org/packages/")
                 ("gnu-devel"    . "https://elpa.gnu.org/devel/")
                 ("nongnu"       . "https://elpa.nongnu.org/nongnu/")
                 ("marmalade"    . "https://marmalade-repo.org/packages/")))
      (add-to-list 'package-archives x)))
  (when (< emacs-major-version 27)
    ;; package-initialize doesn't have to be called here in emacs 27
    (package-initialize)))

(defun bootstrap-straight ()
  "Load straight.el, downloading it if necessary.
 `package-initialize' must be called prior to this."
  ;; Requires (package-initialize) to be called
  ;; https://github.com/raxod502/straight.el
  (defvar bootstrap-version)
  (let ((bootstrap-file (expand-file-name "straight/repos/straight.el/bootstrap.el" user-emacs-directory))
        (bootstrap-version 6))
    (unless (file-exists-p bootstrap-file)
      (with-current-buffer
          (url-retrieve-synchronously
           "https://raw.githubusercontent.com/radian-software/straight.el/develop/install.el"
           'silent 'inhibit-cookies)
        (goto-char (point-max))
        (eval-print-last-sexp)))
    (load bootstrap-file nil 'nomessage))
  (customize-set-variable 'straight-use-package-by-default t))

;;; Use package
(declare-function straight-use-package "straight")

(defun bootstrap-use-package ()
  "Check if use-package is installed and install it if it isn't.
 Then performs configuration of `use-package' variables."
  ;; (unless (featurep 'quelpa)
  ;;   (bootstrap-quelpa))
  ;; (quelpa
  ;;   '(quelpa-use-package
  ;;     :fetcher git
  ;;     :url "https://framagit.org/steckerhalter/quelpa-use-package.git"))
  ;; (require 'quelpa-use-package)
  (require 'straight)
  (straight-use-package '(use-package
                           :host github
                           :repo "jwiegley/use-package")))

(require 'config-elpaca)

;; Package stuff end

;; TODO (pangt): look at user-lisp-directory

(use-package auto-compile
  :ensure (:host github :repo "emacscollective/auto-compile" :branch "main")
  :custom
  (load-prefer-newer t)
  (auto-compile-verbose t)
  (auto-compile-native-compile t)
  (auto-compile-mark-failed-modified t)
  :config
  ;; All auto-compile activation deferred to elpaca-after-init-hook so
  ;; recompile triggers fire only after every queued package is loaded.
  ;; Otherwise byte-compile of a config-*.el can race elpaca's queue
  ;; and produce a broken .elc when use-package keyword handlers (e.g.
  ;; :general) aren't yet defined.
  (add-hook 'elpaca-after-init-hook
            (lambda ()
              (auto-compile-on-load-mode)
              (auto-compile-on-save-mode)
              (byte-recompile-directory
               (locate-user-emacs-file "lisp") 0))))

(use-package no-littering
  :ensure (:host github :repo "emacscollective/no-littering")
  ;; Built-ins only, no `:after f': f is queued after the `elpaca-wait'
  ;; below, so depending on it would defer no-littering past the rest of
  ;; init, e.g. the treesit grammar check in config-markdown.el.
  :config
  (setq backup-directory-alist `(("." .  ,(file-name-concat
                                           no-littering-etc-directory
                                           "backups"))))
  ;; no-littering's top-level setq clobbers `tempel-path' with a string;
  ;; restore the list form rooted at .emacs.d/templates.eld.
  (setq tempel-path (list (locate-user-emacs-file "templates.eld")))
  (let ((dir (file-name-concat no-littering-etc-directory "auto-save/")))
    (make-directory dir t)
    (add-to-list 'auto-save-file-name-transforms
                 `(".*" ,dir t))))

;; Garbage collection
(use-package gcmh
  :if (not (fboundp 'igc-info))
  :ensure (:host github :repo "emacsmirror/gcmh" :branch "master")
  :custom
  (gcmh-verbose nil)
  (gcmh-idle-delay 'auto)
  (gcmh-auto-idle-delay-factor 50)
  :config
  (gcmh-mode)
  (with-eval-after-load 'blackout
    (blackout 'gcmh-mode)))

(use-package compat
  :ensure (:host github :repo "emacs-straight/compat" :branch "master"))

(use-package blackout
  :ensure (:host github :repo "emacsmirror/blackout" :branch "master"))

(use-package general
  :ensure (:host github :repo "noctuid/general.el")
  :init
  (defconst my-default-evil-leader-key "SPC"))

;; More examples about transient can be found at:
;; https://github.com/positron-solutions/transient-showcase
;;
;; Declared before (elpaca-wait) so Elpaca builds and activates its copy
;; synchronously, preventing the built-in transient from being loaded first.
;; See: https://github.com/progfolio/elpaca/issues/497
(use-package transient
  :ensure (:host github :repo "magit/transient")
  :after config-theme
  :custom-face
  (transient-key-exit
   ((default . (:foreground ,sol-red))
    (((type tty)) . (:foreground ,sol-termcol-red))))
  (transient-key-recurse
   ((default . (:foreground ,sol-violet))
    (((type tty)) . (:foreground ,sol-termcol-violet))))
  (transient-key-return
   ((default . (:foreground ,sol-yellow))
    (((type tty)) . (:foreground ,sol-termcol-yellow))))
  (transient-key-stay
   ((default . (:foreground ,sol-blue))
    (((type tty)) . (:foreground ,sol-termcol-blue))))
  (transient-key-stack
   ((default . (:foreground ,sol-cyan))
    (((type tty)) . (:foreground ,sol-termcol-cyan)))))

;; Same as transient: `outline' requires xref, so activate Elpaca's
;; copy first or eglot's `require-with-check' rejects the built-in one.
(use-package xref
  :ensure (:host github :repo "emacs-straight/xref" :branch "master")
  :after evil
  :init
  (with-eval-after-load 'general
    (general-define-key
     :states 'normal
     "g r RET" #'xref-find-by-kind
     "g r r"   #'xref-find-references
     "g r i"   #'--xref-find-by-implementation
     ;; note, not the same as `xref-find-definitions'. time will tell if
     ;; I get annoyed by this difference>
     ;; remember that there's also g d
     "g r d"   #'--xref-find-by-declaration
     "g r t"   #'--xref-find-by-type-definition
     "g r /"   #'xref-find-apropos))

  (defun --xref-find-by-implementation ()
    (interactive)
    (xref-find-by-kind (xref-read-identifier "Find: " 'implementation) 'implementation))
  (defun --xref-find-by-declaration ()
    (interactive)
    (xref-find-by-kind (xref-read-identifier "Find: " 'declaration) 'declaration))
  (defun --xref-find-by-type-definition ()
    (interactive)
    (xref-find-by-kind (xref-read-identifier "Find: " 'type-definition) 'type-definition))
  :config
  (when (executable-find "rg")
    (setq xref-search-program 'ripgrep))
  (setq xref-show-definitions-function #'xref-show-definitions-completing-read)
  (with-eval-after-load 'consult
    (setq xref-show-xrefs-function #'consult-xref
          xref-show-definitions-function #'consult-xref)))

(elpaca-wait)

;; https://github.com/magnars/dash.el
(use-package dash
  :ensure (:host github :repo "emacsmirror/dash" :branch "master"))

;; https://github.com/plexus/a.el/
;; alist functions
(use-package a
  :ensure (:host github :repo "emacsmirror/a" :branch "master"))

;; https://github.com/rejeep/f.el/
;; file functions
(use-package f
  :ensure (:host github :repo "emacsmirror/f" :branch "master"))

;; https://github.com/magnars/s.el/
;; string functions
(use-package s
  :ensure (:host github :repo "emacsmirror/s" :branch "master"))

;; https://github.com/Wilfred/ht.el/
;; hash-table functions
(use-package ht
  :ensure (:host github :repo "emacsmirror/ht" :branch "master"))

;; https://github.com/alphapapa/ts.el
;; date and time functions
(use-package ts
  :ensure (:host github :repo "emacsmirror/ts" :branch "master"))

(use-package async
  :ensure (:host github :repo "emacsmirror/async" :branch "master"))


;; (let ((custom (locate-user-emacs-file "custom.el")))
;;   (unless (f-exists-p custom)
;;     (f-touch custom))
;;   (setq custom-file custom))

(provide 'config-prelude)
