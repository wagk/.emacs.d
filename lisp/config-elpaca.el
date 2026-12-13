;; -*- lexical-binding: nil; no-byte-compile: t -*-

;; NOTE: do not byte-compile this because it will cause init-time issues.
;;
;; ask me how I know.

;; This file bootstraps Elpaca itself, so `elpaca' (the macro) and helpers
;; aren't loadable at compile time. Forward-declare them.
(declare-function elpaca                    "elpaca")
(declare-function elpaca-process-queues     "elpaca")
(declare-function elpaca-no-symlink-mode    "elpaca")
(declare-function elpaca-generate-autoloads "elpaca")
(eval-when-compile (require 'general nil t)) ;; `general-define-key' macro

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

(when (eq system-type 'windows-nt)
  (setq elpaca-queue-limit 25)
  (elpaca-no-symlink-mode))

;; Some repos (eglot, flymake) commit a prebuilt .info next to the .texi source.
;; Elpaca symlinks that .info into the build dir, then `elpaca-build-docs'
;; runs makeinfo with -o on the symlink. That overwrites the tracked file in
;; the git checkout, and the next `elpaca-pull' fails to merge. Skipping
;; trusts the shipped .info even if it is older than the .texi.
(defun --elpaca-prebuilt-info-p (e)
  "Non-nil if a .info that makeinfo would write for E is a symlink."
  (cl-loop for (target . link) in (or (elpaca<-files e)
                                      (setf (elpaca<-files e) (elpaca--files e)))
           thereis (and (string-match-p "\\.texi\\(nfo\\)?$" target)
                        (file-symlink-p
                         (concat (file-name-sans-extension link) ".info")))))

(defun --elpaca-maybe-skip-prebuilt-info (orig e)
  "Call ORIG on E unless E ships a prebuilt .info; then only install it."
  (if (--elpaca-prebuilt-info-p e)
      (progn
        (elpaca-note e "Prebuilt Info found; skipping makeinfo")
        ;; Mirrors what `elpaca-build-docs' queues after a successful build.
        (push 'elpaca--install-info (elpaca<-build-steps e))
        (elpaca-continue e))
    (funcall orig e)))

(with-eval-after-load 'elpaca
  (advice-add 'elpaca-build-docs :around #'--elpaca-maybe-skip-prebuilt-info))

;; (setq elpaca-queue-limit 25)

;; some issues with https://github.com/progfolio/elpaca/issues/143
;; (macroexpansion within let-bindings) that makes me hesitant to move this into
;; a function

(add-hook 'after-init-hook #'elpaca-process-queues)
(elpaca `(,@elpaca-order))

;; (elpaca-wait)

(setq elpaca-menu-functions
      '(elpaca-menu-extensions elpaca-menu-org elpaca-menu-melpa))

(with-eval-after-load 'elpaca-ui
  ;; Replace prefix emojis with non-emojis.
  (let ((subst-list '((elpaca-delete  . "D")
                      (elpaca-try     . "T")
                      (elpaca-rebuild . "R")
                      (elpaca-fetch   . "F")
                      (elpaca-merge   . "M")
                      (elpaca-pull    . "P"))))
    (mapcar (lambda (elem)
              (setf (plist-get (cdr elem) :prefix)
                    (or (cdr (assoc (car elem) subst-list)) "X")))
            elpaca-ui-marks)))

(with-eval-after-load 'general
  (with-eval-after-load 'evil
    (general-define-key
     :keymaps 'elpaca-ui-mode-map
     :states 'normal
     "M" 'elpaca-ui-mark-merge))

  (with-eval-after-load 'link-hint
    (general-define-key
     :keymaps 'elpaca-info-mode-map
     :states 'normal
     "f" 'link-hint-open-link)))

(elpaca elpaca-use-package
  (elpaca-use-package-mode)
  ;; must be set before loading use-package
  (customize-set-variable 'use-package-enable-imenu-support t)
  ;; download packages if needed
  (customize-set-variable 'use-package-always-defer nil
                          "we don't always lazy load because of explicitness")
  (customize-set-variable 'use-package-always-ensure t)
  (customize-set-variable 'use-package-verbose t)
  (customize-set-variable 'use-package-compute-statistics t)
  (customize-set-variable 'use-package-hook-name-suffix nil)
  (require 'use-package))

(elpaca-wait)

(provide 'config-elpaca)
