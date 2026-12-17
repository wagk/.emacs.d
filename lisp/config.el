;; -*- lexical-binding: nil; -*-

(setq user-full-name    "Pang Tun Jiang"
      user-mail-address "mail@wagk.org")

;; buffer encoding systems
;; We do this here because the package system might need to know our preferences
(customize-set-variable        'locale-coding-system 'utf-8)
(prefer-coding-system          'utf-8)
(set-buffer-file-coding-system 'utf-8)
(set-charset-priority          'unicode)
(set-clipboard-coding-system   'utf-8)
(set-default-coding-systems    'utf-8)
(set-file-name-coding-system   'utf-8)
(set-keyboard-coding-system    'utf-8)
(set-selection-coding-system   'utf-8)
(set-terminal-coding-system    'utf-8)

(defun find-user-init-file ()
  "Edit `user-init-file' without opening a new window."
  (interactive)
  (find-file user-init-file))

(defun find-user-local-file ()
  "Edit `local.el' without opening a new window."
  (interactive)
  (find-file user-local-file))

(defun find-user-lisp-dir ()
  "Edit LISP directory without opening a new window."
  (interactive)
  (dired user-lisp-dir))

(defgroup personal nil
  "A list of personal configuration variables."
  :group 'emacs)

(require 'server nil t)
(when (featurep 'server)
  (unless (or (daemonp) (server-running-p))
    (add-hook 'after-init-hook #'server-start)
    (with-eval-after-load 'elpaca
      (remove-hook 'after-init-hook #'server-start)
      (add-hook 'elpaca-after-init-hook #'server-start))))

;; (setq initial-scratch-message
;;       (concat "> Programmers are not to be measured by their ingenuity and their\n"
;;               "> logic but by the completeness of their case analysis.\n"
;;               "\n"))

;; Emacs considers the following "dangerous" (i.e they'll ask you to
;; confirm)
(put 'list-timers 'disabled nil)
(put 'dired-find-alternate-file 'disabled nil)

;; Load local configuration variables. It should not assume any
;; packages are loaded.
;;
;; `load' (rather than `load-file') so an up-to-date .elc is preferred
;; when present — `load-prefer-newer' (set in early-init.el) keeps us
;; honest if the .el is newer than the .elc.
(when (file-exists-p user-local-file)
  (load (file-name-sans-extension user-local-file) nil :nomessage))

(require 'config-prelude)
(require 'config-theme)
(require 'config-helpers)
(require 'config-project)
(require 'config-emacs)
(require 'config-evil)
(require 'config-git)
(require 'config-jj)
(require 'config-completions)
(require 'config-text)
(require 'config-qol)
(require 'config-org)
(require 'config-org-capture)
(require 'config-language)
(require 'config-todo)
(require 'config-llm)

(require 'config-japanese)
(require 'config-anki)
(require 'config-markdown)

(provide 'config)
