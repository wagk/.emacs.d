;; -*- lexical-binding: nil; -*-

;;; Configuration for packages built into Emacs

(require 'use-package)
(require 'config-evil)

;; Catch-all config for emacs variables
(use-package emacs
  :demand t
  :ensure nil
  :custom
  (multiple-terminals-merge-keyboards t)
  (process-connection-type (if (eq system-type 'darwin)
                             nil t))
  (read-process-output-max (* 4 1024 1024))
  (case-fold-search t)
  (create-lockfiles nil)
  (confirm-kill-emacs nil)
  (confirm-kill-processes nil)
  (kill-buffer-query-functions '())
  (cursor-in-non-selected-windows nil)
  (history-delete-duplicates t)
  (history-length t)
  (version-control t)
  (delete-old-versions t)
  (backup-by-copying t)
  (vc-make-backup-files t)
  (kept-new-versions 20)
  (kept-old-versions 5)
  (ff-always-try-to-create nil)
  (delete-by-moving-to-trash t)
  (blink-matching-paren-highlight-offscreen t)
  (truncate-lines t)
  (inhibit-startup-screen t)
  (initial-scratch-message "")
  (initial-major-mode 'org-mode)
  (require-final-newline t)
  (ring-bell-function 'ignore)
  (tab-width 4)
  (sentence-end-double-space nil)
  (x-stretch-cursor t) ;; http://pragmaticemacs.com/emacs/adaptive-cursor-width/
  (show-paren-when-point-inside-paren t)
  (show-paren-when-point-in-periphery t)
  (show-paren-style 'mixed)
  (show-paren-context-when-offscreen t)
  (tags-add-tables nil)
  (use-dialog-box nil)
  ;; (fill-column 80)
  (frame-resize-pixelwise t)
  (frame-inhibit-implied-resize t)
  (inhibit-compacting-font-caches t)
  ;; make things more vim-like
  (scroll-step 1)
  (scroll-margin 1)
  (scroll-conservatively 9999)
  (whitespace-line-column nil)
  (mode-line-collapse-minor-modes t)
  :init
  ;; stolen from
  ;; https://protesilaos.com/codelog/2024-11-28-basic-emacs-configuration/#h:1e468b2a-9bee-4571-8454-e3f5462d9321
  (cl-defun --keyboard-quit-dwim ()
    "Do-What-I-Mean behaviour for a general `keyboard-quit'.

The generic `keyboard-quit' does not do the expected thing when
the minibuffer is open.  Whereas we want it to close the
minibuffer, even without explicitly focusing it.

The DWIM behaviour of this command is as follows:

- When the region is active, disable it.
- When a minibuffer is open, but not focused, close the minibuffer.
- When the Completions buffer is selected, close it.
- In every other case use the regular `keyboard-quit'."
    (interactive)
    (cond
     ((region-active-p)
      (keyboard-quit))
     ((derived-mode-p 'completion-list-mode)
      (delete-completion-window))
     ((> (minibuffer-depth) 0)
      (abort-recursive-edit))
     (t
      (keyboard-quit))))
  :general
  ("C-g" #'--keyboard-quit-dwim)
  (:states 'normal
   :prefix my-default-evil-leader-key
   "." 'whitespace-mode)
  (:keymaps 'Buffer-menu-mode-map
   :states '(normal motion)
   "C-d" 'evil-scroll-down) ;; replaces `Buffer-menu-delete-backwards`
  (:keymaps 'esc-map
   ":" nil ;; otherwise ESC : runs `eval-expression' instead of evil-ex
   "C-w" nil)
  (:keymaps 'help-map
   "g" nil  ;; unbind `describe-gnu-project'
   "h" nil) ;; unbind `view-hello-file'
  :hook
  (prog-mode-hook . hs-minor-mode)
  (prog-mode-hook . show-paren-mode)
  (prog-mode-hook . (lambda () (setq-local show-trailing-whitespace t)))
  (after-make-frame-functions . select-frame)
  (after-change-major-mode-hook . (lambda () (modify-syntax-entry ?_ "w")))
  :config
  (electric-indent-mode)

  (when (>= emacs-major-version 26)
    (add-hook 'prog-mode-hook 'display-line-numbers-mode))

  (when (boundp 'pixel-scroll-precision-mode)
    (pixel-scroll-precision-mode))

  (when (fboundp 'save-place-mode)
    (save-place-mode 1))

  (column-number-mode 1)
  (setq-default indent-tabs-mode nil)

  (if (version<= emacs-version "28")
      (fset 'yes-or-no-p 'y-or-n-p)
    (setopt use-short-answers t))

  (with-eval-after-load 'evil
    (evil-ex-define-cmd "diff" #'diff-buffer-with-file))

  (unless (featurep 'no-littering)
    (setq backup-directory-alist
          `(("." .  ,(expand-file-name
                      (file-name-concat user-emacs-directory "backups")))))))

  ;; (when (< emacs-major-version 27)
  ;;   (setq w32-pipe-read-delay 0)))

;; Note that while the buffer will look rot13 encrypted, the final saved) file
;; will not itself be encrypted.)
(with-eval-after-load 'evil
  (evil-ex-define-cmd "rot[13]" 'toggle-rot13-mode))

(use-package faces
  :ensure nil
  :after config-theme
  :custom-face
  (trailing-whitespace
   ((default . (:foreground unspecified
                :inverse-video nil
                :inherit sol-superlight-background))))
  (warning
   ((default . (:foreground unspecified
                :inherit sol-warning))))
  (success
   ((default . (:foreground ,sol-green))))
  (error
   ((default . (:foreground ,sol-orange
                :background unspecified
                :bold t
                :inverse-video nil
                :inherit sol-err))
    (((supports (:bold)))) . (:bold t)))
  (minibuffer-prompt
   ((default . (:foreground ,sol-green))))
  (shadow
   ((default . (:foreground unspecified
                :inherit sol-light-foreground))))
  (highlight
   ((default . (:background unspecified
                :inherit sol-superlight-background))))
  (link-visited
   ((default . (:foreground ,sol-blue))))
  (region
   ((default . (:foreground unspecified
                :background unspecified
                :inverse-video t
                :inherit sol-superlight-background))))
  (secondary-selection
   ((default . (:foreground unspecified
                :background unspecified
                :extend t))
    (((type t)) . (:italic t
                   :inherit sol-superlight-background))
    (((type nil)) . (:inverse-video t))))
  (fringe
   ((default . (:foreground unspecified
                :background unspecified
                :inherit sol-superlight-foreground))))
  (variable-pitch-text
   ((((supports (:height))) . (:height 1))))
  (fill-column-indicator
   ((default . (:inherit sol-superlight-foreground))))
  (show-paren-match
   ((default . (:foreground unspecified
                :background unspecified
                :inherit sol-superlight-background))
    (((supports (:bold))) . (:bold t))))
  (show-paren-mismatch
   ((default . (:background ,sol-red
                :foreground unspecified
                :inherit sol-foreground-i))))
  (vertical-border
   ((default . (:foreground unspecified
                :inherit sol-superlight-foreground))
                ;; :inherit sol-foreground-i))
    (((type nil)) . (:inherit (sol-background sol-superlight-foreground)))))
  (mode-line
   ((default . (:foreground unspecified
                :background unspecified
                :inverse-video nil
                ;; :inherit sol-superlight-box))))
                :inherit (sol-light-foreground)))))
  (mode-line-active
   ((default . (:box unspecified
                :inherit sol-superlight-box))))
  (mode-line-inactive
   ((default . (:inverse-video nil
                :foreground unspecified
                :background unspecified
                :overline unspecified
                :underline unspecified
                :box unspecified
                :inherit (sol-superlight-foreground sol-superlight-box)))
    (((type nil)) . (:inherit sol-superlight-foreground))))
  (mode-line-emphasis
   ((default . (:inherit sol-light-foreground))))
  (mode-line-highlight
   ((default . (:inherit sol-light-foreground))))
  (mode-line-buffer-id
   ((default . (:box unspecified
                :inherit sol-foreground))))
  (header-line
   ((default . (:underline nil
                :inverse-video nil
                :box unspecified
                :foreground unspecified
                :background unspecified
                :inherit sol-superlight-box))))
  (header-line-active
   ((default . (:box unspecified
                :inherit header-line))))
  (header-line-inactive
   ((default . (:box unspecified
                :inherit header-line))))
  (help-key-binding
   ((default . (:foreground ,sol-yellow
                :box nil
                :background unspecified))))
  (link
   ((default . (:foreground ,sol-yellow
                :underline t
                :bold nil))))
  (line-number
   ((default . (:inherit sol-superlight-foreground))))
  (line-number-current-line
   ((default . (:inherit sol-light-foreground))))
  ;; (line-number-major-tick
  ;;  ((default . (:background unspecified
  ;;               :weight regular
  ;;               :inherit sol-superlight-foreground))))
  ;; (line-number-minor-tick
  ;;  ((default . (:foreground unspecified
  ;;               :background unspecified
  ;;               :weight regular
  ;;               :inherit sol-superlight-foreground))))
  (window-divider
   ((default . (:foreground unspecified
                :background unspecified)))))
    ;; (((type nil)) . (:inherit sol-superlight-background)))))

;; ;; debug
;; (setq display-line-numbers-major-tick 5
;;       display-line-numbers-minor-tick 1)

(use-package wid-edit
  :ensure nil
  :after config-theme
  :custom-face
  (widget-field
   ((default . (:box nil
                :background unspecified
                :inherit sol-superlight-background))))
  (widget-single-line-field
   ((default . (:box nil
                :background unspecified
                :inherit sol-superlight-background)))))

(use-package indent-aux
  :ensure nil
  :config
  (kill-ring-deindent-mode)
  (define-advice kill-ring-deindent-buffer-substring-function
      (:override (beg end delete) use-min-indent)
    "Use minimum line indentation instead of column at BEG.
The original uses column at BEG, which is zero for visual
selections, so nothing gets stripped."
    (let ((a beg) (b end))
      (setq beg (min a b)
            end (max a b)))
    (let ((min-indent
           (save-excursion
             (goto-char beg)
             (let ((col most-positive-fixnum))
               (while (< (point) end)
                 (unless (looking-at-p "[[:blank:]]*$")
                   (setq col (min col (current-indentation))))
                 (forward-line))
               (if (= col most-positive-fixnum) 0 col))))
          (i-t-m indent-tabs-mode)
          (text (if delete
                    (delete-and-extract-region beg end)
                  (buffer-substring beg end))))
      (with-temp-buffer
        (let ((inhibit-read-only t))
          (setq indent-tabs-mode i-t-m)
          (insert text)
          (indent-rigidly (point-min) (point-max) (- min-indent))
          (buffer-string))))))

(use-package dictionary
  :ensure nil
  :custom
  (dictionary-server nil))

(use-package minibuffer
  :ensure nil
  :after config-theme
  :custom
  (tab-always-indent 'complete) ;; not part of minibuffer but indent.el doesn't provide any features
  (enable-recursive-minibuffers t)
  (completion-auto-help 'always)
  (completions-detailed t)
  (completion-ignore-case t) ;; part of `minibuf.c'. The missing `s' is deliberate
  (completions-format 'one-column)
  (completions-max-height nil)
  (read-file-name-completion-ignore-case t)
  (read-buffer-completion-ignore-case t)
  :custom-face
  (completions-annotations ((default . (:inherit sol-light-foreground))))
  (completions-common-part ((default . (:foreground ,sol-cyan)))))

(use-package time
  :ensure nil
  :custom
  (display-time-format "%F %a %H:%M %z")
  (display-time-24hr-format t)
  :config
  ;; remove the `load' entry, which displays system load.
  (setq display-time-string-forms (delq 'load display-time-string-forms))
  (display-time-mode))

(use-package peg
  :ensure (:host github :repo "emacs-straight/peg" :branch "master"))

(use-package font-lock
  :ensure nil
  :after config-theme
  :custom-face
  (font-lock-warning-face
   ((default . (:inherit sol-strong-foreground))))
  (font-lock-operator-face
   ((default . (:foreground unspecified
                :inherit sol-foreground))))
  (font-lock-builtin-face
   ((default . (:foreground unspecified))))
  (font-lock-keyword-face
   ((default . (:foreground unspecified))))
                ;; :inherit sol-strong-foreground))))
  (font-lock-constant-face
   ((default . (:foreground unspecified))))
  (font-lock-function-name-face
   ((default . (:foreground ,sol-cyan))
    (((type nil)) . (:foreground ,sol-termcol-cyan))))
  (font-lock-function-call-face
   ((default . (:foreground unspecified
                :inherit sol-foreground))))
  (font-lock-escape-face
   ((default . (:foreground unspecified))))
  (font-lock-variable-name-face
   ((default . (:foreground ,sol-cyan
                :inherit sol-foreground))
    (((type nil)) . (:foreground ,sol-termcol-cyan))))
  (font-lock-variable-use-face
   ((default . (:foreground unspecified
                :inherit sol-foreground))))
  (font-lock-property-name-face
   ((default . (:foreground ,sol-cyan
                :inherit sol-foreground))
    (((type nil)) . (:foreground ,sol-termcol-cyan))))
  (font-lock-property-use-face
   ((default . (:inherit sol-foreground))))
  (font-lock-comment-face
   ((default . (:italic nil
                :extend unspecified
                :foreground unspecified
                :inherit (sol-light-foreground sol-superlight-background)))
    (((type nil)) . (:inherit (sol-superlight-background
                               sol-light-foreground)))))
  (font-lock-comment-delimiter-face
   ((default . (:inherit font-lock-comment-face))))
  (font-lock-doc-face
   ((default . (:extend t
                :italic nil
                :inherit (sol-foreground sol-superlight-background)))))
  (font-lock-type-face
   ((default . (:foreground ,sol-yellow))
    (((type nil)) . (:foreground ,sol-termcol-yellow))))
  (font-lock-preprocessor-face
   ((default . (:foreground unspecified))))
  (font-lock-string-face
   ((default . (:foreground unspecified
                :inherit sol-strong-foreground)))))

(use-package savehist
  :after no-littering
  :ensure nil
  :custom
  (savehist-additional-variables
   '(kill-ring search-ring regexp-search-ring))
  :hook
  (elpaca-after-init-hook . savehist-mode))

(use-package hideshow
  :ensure nil
  :blackout hs-minor-mode)

(use-package help
  :ensure nil
  :general
  ;; unbind `describe-no-warranty'
  ("C-h C-w" nil))

(use-package display-fill-column-indicator
  :ensure nil
  :if (>= emacs-major-version 27)
  :custom
  (display-fill-column-indicator-character nil)
  :config
  (global-display-fill-column-indicator-mode))
  ;; (when (display-graphic-p)
  ;;   (global-display-fill-column-indicator-mode)))

(cl-defun --kill-buffer-path ()
  (interactive)
  (let ((name (--find-buffer-path)))
    (if (not name)
        (user-error "Buffer not associated with any path.")
      (kill-new name)
      (message "%s" name))))

(cl-defun --point-to-file-and-line-number ()
  (interactive)
  (let* ((buf (--find-buffer-path))
         (lines (if-let* ((_ (use-region-p))
                          (beg-line (save-excursion
                                      (goto-char (use-region-beginning))
                                      (line-number-at-pos)))
                          (end-line (save-excursion
                                      (goto-char (max (- (use-region-end) 1)
                                                      (use-region-beginning)))
                                      (line-number-at-pos)))
                          (_ (not (eq beg-line end-line))))
                    (concat (number-to-string beg-line) "-"
                            (number-to-string end-line))
                  (number-to-string (line-number-at-pos))))
         (name (concat buf ":" lines)))
    (if (not name)
        (user-error "Buffer not associated with any path.")
      (kill-new name)
      (message "%s" name))))

(cl-defun --find-buffer-path ()
  "Tries to find the path of this buffer.
If inside a project, make relative to project root.
Returns a string, or nil if there is no path associated with the buffer."
  (require 'project)
  (require 'dash)
  (let ((name (or (buffer-file-name) dired-directory)))
    (when (project-current)
      (setq name (--> name
                      (file-relative-name it (project-root (project-current)))
                      (file-name-concat
                       (concat "<" (project-name (project-current)) ">") it))))
    (pcase name
      ;; hack since dired-directory might be a list
      ((or 'nil (pred listp)) nil)
      (_ name))))

(with-eval-after-load 'evil
  ;; buffer level info yanking
  (evil-ex-define-cmd "byl" #'--point-to-file-and-line-number)
  (evil-ex-define-cmd "yl" "byl")
  (evil-ex-define-cmd "byf" #'--kill-buffer-path)
  (evil-ex-define-cmd "yf" "byf"))

;; from https://github.com/bbatsov/crux
(cl-defun --eval-and-replace ()
  "Replace the preceding sexp with its value."
  (interactive)
  (let ((value (eval (elisp--preceding-sexp))))
    (backward-kill-sexp)
    (insert (format "%S" value))))

(with-eval-after-load 'evil
  (evil-ex-define-cmd "eval" #'--eval-and-replace))

(with-eval-after-load 'minibuffer
  (general-define-key
   :keymap 'minibuffer-mode-map
   "C-<return>" "RET"))

;; ;; lisp stolen from https://github.com/progfolio/elpaca/issues/216
;; (cl-defun --elpaca-unload-track-changes (e)
;;   (and (featurep 'track-changes) (unload-feature 'track-changes t))
;;   (elpaca--continue-build e))
;;
;; (cl-defun --elpaca-build-track-changes ()
;;   (append (butlast (if (file-exists-p (expand-file-name "track-changes" elpaca-builds-directory))
;;                        elpaca--pre-built-steps
;;                      elpaca-default-build-steps))
;;           (list #'--elpaca-unload-track-changes #'elpaca--activate-package)))

(use-package track-changes
  :ensure nil
  ;; :ensure `(track-changes
  ;;           ;; :build ,(--elpaca-build-track-changes)
  ;;           :host github
  ;;           :repo "emacs-straight/track-changes"
  ;;           :branch "master")
  :demand t)

(use-package elec-pair
  :ensure nil
  :config
  (electric-pair-mode)
  :hook
  (prog-mode-hook . (lambda ()
                      (add-to-list 'electric-pair-pairs '(?< . ?>)))))

(use-package eww
  :ensure nil
  :commands eww
  :after config-theme
  :custom-face
  (eww-form-submit
   ((default . (:weight bold
                :inherit sol-light-background-i))))
  (eww-form-textarea
   ((default . (:inherit sol-foreground))))
  (eww-form-text
   ((default . (:inherit sol-light-foreground))))
  (eww-form-select
   ((default . (:foreground ,sol-green))))
  (eww-form-file
   ((default . (:inherit sol-foreground))))
  (eww-form-checkbox
   ((default . (:inherit sol-light-foreground
                :box t)))))

(use-package replace
  :ensure nil
  :after config-theme
  :custom-face
  (match
   ((default (:background unspecified
              :distant-foreground unspecified
              :inverse-video nil
              :foreground ,sol-orange))
    (((type nil)) (:underline t
                   :foreground ,sol-termcol-orange)))))

(use-package re-builder
  :ensure nil
  :after config-theme
  :custom-face
  (reb-match-0
   ((default . (:foreground ,sol-cyan
                :background unspecified))
    (((type nil)) . (:foreground ,sol-termcol-cyan))))
  (reb-match-1
   ((default . (:foreground ,sol-blue
                :background unspecified))
    (((type nil)) . (:foreground ,sol-termcol-blue))))
  (reb-match-2
   ((default . (:foreground ,sol-violet
                :background unspecified))
    (((type nil)) . (:foreground ,sol-termcol-violet))))
  (reb-match-3
   ((default . (:foreground ,sol-magenta
                :background unspecified))
    (((type nil)) . (:foreground ,sol-termcol-magenta)))))

(use-package table
  :ensure nil
  :after config-theme
  :custom-face
  (table-cell
   ((default . (:inherit sol-foreground)))))

(use-package sh-script
  :ensure nil
  :commands shell-script-mode
  :after config-theme
  :custom-face
  (sh-heredoc
   ((default . (:foreground ,sol-green))))
  (sh-quoted-exec
   ((default . (:foreground ,sol-green)))))

(use-package queue
  :ensure (:host github :repo "emacs-straight/queue" :branch "master"))

(use-package ielm
  :ensure nil
  :commands ielm
  :init
  (with-eval-after-load 'evil
    (evil-ex-define-cmd "repl" 'ielm)))

(use-package dired
  :ensure nil
  :after (config-theme evil)
  :hook
  (dired-mode-hook . hl-line-mode)
  (dired-mode-hook . dired-async-mode)
  (dired-mode-hook . dired-hide-details-mode)
  :custom
  ;; (dired-create-destination-dirs-on-trailing-dirsep nil)
  (dired-hide-details-hide-symlink-targets nil)
  (dired-create-destination-dirs 'ask)
  (dired-vc-rename-file t)
  (dired-recursive-copies 'always)
  (dired-recursive-deletes 'always)
  (dired-dwim-target t)
  (dired-filter-stack nil)
  :custom-face
  (dired-directory
   ((default . (:bold t :inherit sol-foreground))
    (((type nil)) . (:inherit sol-foreground))))
  (dired-broken-symlink
   ((default . (:background unspecified
                :foreground ,sol-red
                :strike-through t
                :inherit sol-foreground))))
  :general
  (dired-mode-map
   :states 'normal
   "-" 'dired-up-directory
   "d" 'dired-create-directory
   "Y" #'(lambda () (interactive)
           (dired-copy-filename-as-kill 0))
   "C-r" #'dired-kill-subdir)
  (dired-mode-map
   :states 'normal
   :prefix my-default-evil-leader-key
   "<SPC>" 'execute-extended-command)
  :config
  (cl-defun --dired-disable-space ()
    (general-define-key
     :keymaps 'dired-mode-map
     :states 'normal
      "<SPC>" nil ;; was shadowing leader key bindings
      "SPC" nil)) ;; was shadowing leader key bindings
  ;; run this after evil-collections
  (add-hook 'elpaca-after-init-hook #'--dired-disable-space)
  (with-eval-after-load 'blackout
    (with-eval-after-load 'dired-async
      (blackout 'dired-async-mode))
    (with-eval-after-load 'dired-filter
      (blackout 'dired-filter-mode)))
  :init
  (with-eval-after-load 'dired-aux
    (general-define-key
     :keymaps 'dired-mode-map
     "C-=" #'dired-create-empty-file))
  (with-eval-after-load 'evil
    (with-eval-after-load 'config-evil
      (--evil-define-splits "dired" #'dired))
    (evil-ex-define-cmd "Ex[plore]" 'dired-jump)
    (evil-ex-define-cmd "Sex[plore]" #'(lambda () (interactive)
                                         (call-interactively 'evil-window-split)
                                         (dired-jump)))
    (evil-ex-define-cmd "Vex[plore]" #'(lambda () (interactive)
                                         (call-interactively 'evil-window-vsplit)
                                         (dired-jump)))
    (evil-ex-define-cmd "Tex[plore]" #'(lambda () (interactive)
                                         (tab-bar-new-tab)
                                         (dired-jump)))))

(use-package outline
  :ensure nil
  :after (config-theme)
  :custom-face
  (outline-1
   ((default . (:bold t
                :foreground unspecified
                :inherit sol-superstrong-foreground))))
  (outline-2
   ((default . (:foreground unspecified
                :inherit sol-superstrong-foreground))))
  (outline-3
   ((default . (:foreground unspecified
                :inherit sol-superstrong-foreground))))
  (outline-4
   ((default . (:foreground unspecified
                :inherit sol-superstrong-foreground))))
  (outline-5
   ((default . (:foreground unspecified
                :inherit sol-superstrong-foreground))))
  (outline-6
   ((default . (:foreground unspecified
                :inherit sol-superstrong-foreground))))
  (outline-7
   ((default . (:foreground unspecified
                :inherit sol-superstrong-foreground))))
  (outline-8
   ((default . (:foreground unspecified
                :inherit sol-superstrong-foreground)))))

(use-package dired-async
  :ensure nil
  :after (async config-theme) ;; part of this package
  :commands dired-async-mode
  :custom-face
  (dired-async-failures
   ((default . (:foreground ,sol-red))))
  (dired-async-message
   ((default . (:foreground unspecified
                :inherit sol-foreground))))
  (dired-async-mode-message
   ((default . (:foreground unspecified
                :inherit sol-foreground)))))

(use-package dired-auto-readme
  :disabled t
  :after dired
  :ensure (:host github :repo "amno1/dired-auto-readme")
  :commands (dired-auto-readme-mode)
  :general
  (dired-mode-map
   :states 'normal
   ")" '--toggle-dired-auto-readme-mode)
  :init
  (cl-defun --toggle-dired-auto-readme-mode ()
    (interactive)
    (if dired-auto-readme-mode
        (dired-auto-readme-mode -1)
      (dired-auto-readme-mode)))
  (add-hook 'dired-mode-hook 'dired-auto-readme-mode 99)
  :config
  (with-eval-after-load 'consult
    (define-advice consult-imenu (:around (func) toggle-dired-auto-readme-mode)
      (dired-auto-readme-mode -1)
      (condition-case err
          (funcall func)
        (t (dired-auto-readme-mode 1))
        (:success (dired-auto-readme-mode 1))))))

(use-package imenu
  :ensure nil
  :custom
  (imenu-flatten 'prefix)
  (imenu-auto-rescan t)
  :config
  (with-eval-after-load 'evil
    (add-hook 'imenu-after-jump-hook #'evil-set-jump)))

(use-package dired-imenu
  :after dired
  :init
  (add-hook 'dired-mode-hook
            #'(lambda ()
                (add-hook 'imenu-after-jump-hook #'dired-find-file nil t))))

(use-package eldoc
  :ensure nil
  :blackout t
  :custom
  (eldoc-echo-area-use-multiline-p t)
  (eldoc-echo-area-prefer-doc-buffer nil)
  :config
  (global-eldoc-mode))

(use-package eldoc-box
  :if (or (display-graphic-p)
          (require 'tty-tip nil t))
  :after evil
  :ensure (:host github :repo "casouri/eldoc-box" :branch "master")
  :commands eldoc-box-help-at-point
  :init
  (setq evil-lookup-func #'eldoc-box-help-at-point)
  :custom-face
  (eldoc-box-body ((default . (:inherit sol-superlight-background))))
  (eldoc-box-border ((t . (:inherit sol-superstrong-background)))))

(use-package eglot-signature-eldoc-talkative
  :disabled t
  :ensure (:host codeberg :repo "mekeor/eglot-signature-eldoc-talkative")
  :after (eglot eldoc)
  :config
  (advice-add #'eglot-signature-eldoc-function
              :override #'eglot-signature-eldoc-talkative))

(use-package flymake
  :ensure (:host github :repo "emacs-straight/flymake" :branch "master")
  :after config-theme
  :init
  (push '(before-string . nil) (get :note 'flymake-overlay-control))
  (push '(before-string . nil) (get :warning 'flymake-overlay-control))
  (push '(before-string . nil) (get :error 'flymake-overlay-control))
  ;; (cl-defun --maybe-flymake-mode ()
  ;;   (if (buffer-file-name)
  ;;       (flymake-mode 1)
  ;;     (flymake-mode -1)))
  ;; :hook
  ;; (prog-mode-hook . --maybe-flymake-mode)
  :config
  (when (fboundp 'flymake--highlight-line)
    (define-advice flymake--highlight-line (:around (orig-fun &rest args) remove-before-string-prop)
      "Remove `before-string' from the overlay returned by `flymake--highlight-line'."
      ;; `flymake-overlay-control' didn't seem to be working.
      (let ((overlay (apply orig-fun args)))
        (when (overlayp overlay)
          (overlay-put overlay 'before-string nil))
        overlay)))
  :custom-face
  (flymake-error ((default . (:foreground unspecified
                              :box nil
                              :italic nil
                              :underline t))))
                              ;; :inherit sol-superlight-background))
  (flymake-error-echo ((default . (:inherit flymake-error))))
  (flymake-error-echo-at-eol ((default . (:height 0.8
                                          :inverse-video nil
                                          :inherit (sol-light-foreground
                                                    sol-superlight-background)))))
  (flymake-note ((default . (:underline t
                             :inherit sol-light-foreground))))
  (flymake-note-echo ((default . (:inherit flymake-note))))
  (flymake-note-echo-at-eol ((default . (:height 0.8
                                         :underline nil
                                         :inherit flymake-note))))
  (flymake-warning ((default . (:underline t
                                :bold nil))))
                                ;; :inherit sol-superlight-background))))
  (flymake-warning-echo ((t . (:inherit flymake-warning))))
  (flymake-warning-echo-at-eol ((t . (:height 0.8
                                      ;; :foreground ,sol-termcol-violet
                                      :inherit sol-light-foreground))))
  :custom
  (flymake-mode-line-format nil)
  (flymake-error-bitmap nil)
  (flymake-warning-bitmap nil)
  (flymake-note-bitmap nil)
  (flymake-fringe-indicator-position nil)
  (flymake-indicator-type nil)
  (flymake-margin-indicator-position nil)
  (flymake-margin-indicators-string '((error "")
                                      (warning "")
                                      (note "")))
  (flymake-show-diagnostics-at-end-of-line 'short)
  :init
  (with-eval-after-load 'evil
    (evil-ex-define-cmd "fly[make]" #'(lambda () (interactive)
                                        (flymake-mode (if flymake-mode -1 1))))
    (evil-ex-define-cmd "feb" #'flymake-show-buffer-diagnostics)
    (evil-ex-define-cmd "leb" "feb")
    (with-eval-after-load 'consult
      (evil-ex-define-cmd "fe" #'consult-flymake)
      (evil-ex-define-cmd "fq" "fe"))))
  ;; :init
  ;; ;; solve the overlay problem
  ;; (setq flymake-overlay-control
  ;;       '(:error (before-string . nil)
  ;;         :warning (before-string . nil)
  ;;         :note (before-string . nil))))

(use-package jsonrpc
  :ensure (:host github :repo "emacs-straight/jsonrpc" :branch "master"))

(use-package eglot
  :ensure (:host github :repo "emacs-straight/eglot" :branch "master")
  :after (project jsonrpc config-theme evil flymake)
  :custom
  (eglot-prefer-plaintext t)
  (eglot-extend-to-xref t)
  (eglot-code-action-indications '(eldoc-hint margin mode-line))
  (eglot-code-action-indicator "@")
  (eglot-report-progress nil)
  :custom-face
  (eglot-highlight-symbol-face
   ((default . (:weight unspecified
                :inherit sol-superlight-background))))
  (eglot-inlay-hint-face
   ((default . (:height unspecified
                :inherit sol-light-foreground))
    (((supports (:italic)) (supports (:weight))) .
     (:italic t :weight semi-light))))
  (eglot-mode-line
   ((default . (:bold nil
                :inherit sol-light-foreground))))
  (eglot-code-action-indicator
   ((default . (:foreground unspecified
                :bold t
                :inherit sol-strong-foreground))))
  (eglot-semantic-property
   ((default . (:foreground unspecified
                :inherit sol-foreground))))
  (eglot-semantic-method
   ((default . (:foreground unspecified
                :inherit sol-foreground))))
  (eglot-semantic-operator
   ((default . (:foreground unspecified
                :inherit sol-foreground))))
  (eglot-semantic-modification
   ((default . (:foreground unspecified
                :inherit sol-foreground))))
  (eglot-semantic-modifier
   ((default . (:foreground unspecified
                :inherit sol-foreground))))
  (eglot-semantic-event
   ((default . (:foreground unspecified
                :inherit sol-foreground))))
  (eglot-semantic-number
   ((default . (:foreground unspecified
                :inherit eglot-semantic-string))))
  (eglot-semantic-parameter
   ((default . (:foreground unspecified
                :inherit eglot-semantic-variable-face))))
  (eglot-semantic-function
   ((default . (:foreground unspecified))))
  (eglot-semantic-static
   ((default . (:foreground unspecified))))
  (eglot-semantic-declaration
   ((default . (:foreground ,sol-cyan))
    (((type nil)). (:foreground ,sol-termcol-cyan))))
  (eglot-semantic-documentation
   ((default . (:extend t
                :inherit font-lock-doc-face))))
  (eglot-semantic-enumMember
   ((default . (:inherit eglot-semantic-enum-face))))
  (eglot-semantic-defaultLibrary-face
   ((default . ())))
  (eglot-semantic-decorator
   ((default . (:inherit sol-foreground))))
  (eglot-semantic-variable
   ((default . (:foreground ,sol-cyan))
    (((type nil)). (:foreground ,sol-termcol-cyan))))
  :hook
  (eglot-managed-mode-hook . (lambda ()
                               "Disable inlay hints by default"
                               (eglot-inlay-hints-mode -1)))
  (eglot-managed-mode-hook . (lambda ()
                               (when (eglot-managed-p)
                                 (when (featurep 'rust-mode)
                                   (setq-local rust-format-on-save nil))
                                 (add-hook 'before-save-hook #'eglot-format-buffer nil t))))
  :config
  (setf (plist-get eglot-events-buffer-config :size) 0)
  ;; https://gluer.org/blog/improving-eglot-performance/
  (advice-add 'jsonrpc--log-event :override #'ignore)
  :general
  (eglot-mode-map
   :states 'normal
    "K" nil ;; unbind `eldoc-doc-buffer'
    "g r" nil  ;; unbind `xref-find-references'
    "g 5" nil  ;; unbind `xref-find-definitions-other-frame'
    "g D" nil) ;; unbind `xref-find-definitions-other-window'
  :init
  (evil-ex-define-cmd "eg" #'eglot)
  ;; (evil-ex-define-cmd "lmm"
  ;;                     #'(lambda ()
  ;;                         ;; Sometimes as consult loads flymake gets a bit trigger-happy linting.
  ;;                         ;; This resets the overlay.
  ;;                         (interactive)
  ;;                         (flymake-mode -1)
  ;;                         (flymake-mode 1)))
  (evil-ex-define-cmd "ll" #'eglot-code-actions)
  (evil-ex-define-cmd "lq" #'eglot-code-action-quickfix)
  (evil-ex-define-cmd "lw" #'eglot-code-action-rewrite)
  (evil-ex-define-cmd "le" #'eglot-code-action-extract)
  (evil-ex-define-cmd "li" #'eglot-code-action-inline)
  (evil-ex-define-cmd "lr" #'eglot-rename)
  (evil-ex-define-cmd "lm" #'eglot-inlay-hints-mode)
  (evil-ex-define-cmd "lo" #'eglot-code-action-organize-imports)
  :config
  (define-advice eglot-rename (:after (&rest _) --save-renamed-files)
    "`eglot-rename' doesn't automatically save all files it edited. Change that."
    (save-some-buffers t #'save-some-buffers-root)))

  ;; (add-to-list 'eglot-server-programs
  ;;              '((rust-ts-mode rust-mode) .
  ;;                ("rust-analyzer"
  ;;                 :initializationOptions
  ;;                 (:check (:command "check") ;; or "clippy"
  ;;                  :cargo (:allTargets t
  ;;                          :features "all")
  ;;                  :completion (:fullFunctionSignatures (:enable t)
  ;;                               :privateEditable (:enable t)
  ;;                               :termSearch (:enable t))
  ;;                  :references (:excludeTests t)
  ;;                  :document (:symbol (:search (:excludeLocals :json-false)))
  ;;                  :diagnostics (:styleLints (:enable t))
  ;;                  :hover (:actions (:references (:enable t)))
  ;;                  :assist (:emitMustUse t
  ;;                           :preferSelf t)
  ;;                  :workspace (:symbol (:search (:scope "workspace"
  ;;                                                :kind "all_symbols")))
  ;;                  :inlayHints (:bindingModeHints (:enable t)
  ;;                               :closingBraceHints (:minLines 1)
  ;;                               :closureCaptureHints (:enable t)
  ;;                               ;; :closureReturnTypeHints (:enable "with_block")
  ;;                               :closureReturnTypeHints (:enable "always")
  ;;                               :discriminantHints (:enable "always")
  ;;                               :expressionAdjustmentHints (:enable "reborrow")
  ;;                               :parameterHints (:missingArguments (:enable t))
  ;;                               :genericParameterHints (:lifetime (:enable t)
  ;;                                                       :type (:enable t))
  ;;                               :implicitDrops (:enable t)
  ;;                               :lifetimeElisionHints (:enable "skip_trivial"
  ;;                                                      :useParameterNames t)
  ;;                               :rangeExclusiveHints (:enable t)))))))

(use-package eglot-booster
  :after eglot
  :ensure (:host github :repo "jdtsmith/eglot-booster" :branch "main")
  ;; cargo install emacs-lsp-booster
  :if (executable-find "emacs-lsp-booster")
  :custom
  (eglot-booster-io-only t)
  :config
  (eglot-booster-mode))

(use-package eglot-codelens
  :ensure (:host github :repo "Gavinok/eglot-codelens" :branch "master")
  :after eglot
  :hook
  (eglot-managed-mode-hook . eglot-codelens-mode))

(use-package consult-eglot
  :after (eglot consult)
  :commands (consult-eglot-symbols)
  :ensure (:host github :repo "mohkale/consult-eglot" :branch "master")
  :init
  (with-eval-after-load 'config-evil
    (evil-set-command-property #'consult-eglot-symbols :jump t)
    (--evil-define-splits "lf" #'(lambda () (interactive)
                                   (let ((completion-ignore-case t))
                                     (consult-eglot-symbols))))
    (--evil-define-splits "fl" "lf")))

(use-package consult-eglot-embark
  :after (embark consult-eglot)
  :config
  (consult-eglot-embark-mode))

(use-package dired-git-info
  :disabled t
  :ensure (:host github :repo "clemera/dired-git-info")
  :after (dired config-theme)
  :hook
  (dired-after-readin-hook . dired-git-info-auto-enable)
  :custom-face
  (dgi-commit-message-face
   ((default . (:inherit sol-foreground)))))

(use-package recentf
  :ensure nil
  :custom
  (recentf-max-saved-items nil)
  :config
  (recentf-mode)
  (with-eval-after-load 'consult
    (evil-ex-define-cmd "recent" 'consult-recent-file)))

(use-package autoinsert
  :ensure nil
  :config
  (auto-insert-mode))

(use-package bookmark
  :ensure nil
  :after config-theme
  :custom
  (bookmark-fringe-mark nil)
  (bookmark-save-flag 1 "Write to bookmark file immediately")
  :custom-face
  (bookmark-face
   ((default . (:inherit sol-subtle)))))
  ;; :config
  ;; (cl-defun config-define-bookmark (name path &optional overwrite annotation)
  ;;   "Programmatically creates and stores bookmarks into the bookmark file. We do
  ;;  this here because as of 2019-04-01T16:13:14+0800 we have no idea if there is an
  ;;  existing interface to do this. If one is found this will be marked obsolete and
  ;;  we'll move to that instead.

  ;;  The bookmark list format is found at `bookmark-alist'.

  ;;  NAME - Name of the bookmark. PATH - filepath of the bookmark. OVERWRITE - if
  ;;  true, overwrite an existing bookmark of the same name if one currently exists.
  ;;  ANNOTATION - Optional annotation of the bookmark.

  ;;  If PATH does not point to anywhere valid, this function is a no-op and no
  ;;  bookmark will be created."
  ;;   (require 'bookmark)
  ;;   (when (file-exists-p path)
  ;;     (let* ((annot (if annotation annotation ""))
  ;;            (alist `((filename . ,path)
  ;;                     (front-context-string . "")
  ;;                     (rear-context-string . "")
  ;;                     (position . 0)
  ;;                     (annotation . ,annot))))
  ;;       (bookmark-store name alist overwrite))))
  ;; (config-define-bookmark "init" user-init-file)
  ;; (config-define-bookmark "local" user-local-file))

(use-package remember
  :ensure nil
  :after (config-evil-helpers)
  :general
  (remember-mode-map
   [remap evil-save-and-close]          'remember-finalize
   [remap evil-save-modified-and-close] 'remember-finalize
   [remap evil-quit]                    'remember-destroy)
  :custom
  (remember-time-format "%F %H:%M:%S %z %a %b")
  (remember-notes-initial-major-mode 'org-mode)
  (remember-handler-functions '(remember-append-in-data-directory))
  :hook
  (remember-mode-hook . evil-insert-state)
  :init
  (evil-ex-define-cmd "rem" #'remember)
  (--evil-define-splits "reb" #'remember-notes))
  ;; (evil-ex-define-cmd "cc" #'remember)
  ;; (--evil-define-splits "cf" #'remember-notes))

(use-package diff
  :ensure nil
  :after config-theme
  :custom
  (diff-font-lock-syntax nil)
  :custom-face
  (diff-header
   ((default . (:background unspecified
                :inherit sol-foreground))))
  (diff-file-header
   ((default . (:background unspecified
                :inherit sol-strong-foreground))))
  (diff-context
   ((default . (:extend t
                :inherit (sol-foreground
                          sol-superlight-background)))))
  (diff-added
   ((default . (:foreground ,sol-green
                :background unspecified
                :inherit diff-context))))
  (diff-removed
   ((default . (:foreground ,sol-red
                :background unspecified
                :inherit diff-context))))
  (diff-refine-changed
   ((default . (:foreground unspecified
                :inherit diff-changed))))
  (diff-refine-removed
   ((default . (:background ,sol-red
                :strike-through nil
                :inherit sol-foreground-i))))
  (diff-refine-added
   ((default . (:bold nil
                :background ,sol-green
                :inherit sol-foreground-i))))
  (diff-changed-unspecified
   ((default . (:background unspecified
                :inherit (diff-changed sol-superlight-background)))))
  (diff-error
   ((default . (:background unspecified
                :foreground ,sol-red))))
  (diff-indicator-added
   ((default . (:foreground ,sol-green
                :inherit diff-context))))
  (diff-indicator-changed
   ((default . (:foreground unspecified
                :inherit diff-context))))
  (diff-indicator-removed
   ((default . (:foreground ,sol-red
                :inherit diff-context)))))

(use-package whitespace
  :ensure nil
  :commands whitespace-mode
  :after config-theme
  :custom-face
  (whitespace-line
   ((default . (:foreground ,sol-violet))))
  (whitespace-newline
   ((default . (:foreground unspecified
                :inherit sol-light-foreground))))
  (whitespace-space
   ((default . (:foreground unspecified
                :background unspecified
                :inherit (sol-light-foreground))))))

(use-package ediff
  :ensure nil
  :commands (ediff ediff3)
  :after config-theme
  :custom
  (ediff-split-window-function 'split-window-horizontally)
  (ediff-merge-split-window-function 'split-window-horizontally)
  (ediff-window-setup-function 'ediff-setup-windows-plain)
  :custom-face
  ;; A
  (ediff-current-diff-A
   ((default . (:background unspecified
                :foreground ,sol-red
                :inherit sol-superlight-background))))
  (ediff-fine-diff-A
   ((default . (:background unspecified
                :inherit ediff-current-diff-A
                :bold t))))
  (ediff-even-diff-A
   ((default . (:background unspecified
                :foreground ,sol-red))))
  (ediff-odd-diff-A
   ((default . (:background unspecified
                :foreground ,sol-red))))
  ;; Ancestor
  (ediff-current-diff-Ancestor
   ((default . (:background unspecified
                :foreground ,sol-blue
                :inherit sol-superlight-background))))
  (ediff-fine-diff-Ancestor
   ((default . (:background unspecified
                :inherit ediff-current-diff-Ancestor
                :bold t))))
  (ediff-even-diff-Ancestor
   ((default . (:background unspecified
                :foreground ,sol-blue))))
  (ediff-odd-diff-Ancestor
   ((default . (:background unspecified
                :foreground ,sol-blue))))

  ;; B
  (ediff-current-diff-B
   ((default . (:background unspecified
                :foreground ,sol-green
                :inherit sol-superlight-background))))
  (ediff-fine-diff-B
   ((default . (:background unspecified
                :inherit ediff-current-diff-B
                 :bold t))))
  (ediff-even-diff-B
   ((default . (:background unspecified
                :foreground ,sol-green))))
  (ediff-odd-diff-B
   ((default . (:background unspecified
                :foreground ,sol-green))))

   ;; C
  (ediff-current-diff-C
   ((default . (:background unspecified
                :foreground ,sol-yellow
                :inherit sol-superlight-background))))
  (ediff-fine-diff-C
   ((default . (:background unspecified
                :inherit ediff-current-diff-C
                :bold t))))
  (ediff-even-diff-C
   ((default . (:background unspecified
                :foreground ,sol-yellow))))
  (ediff-odd-diff-C
   ((default . (:background unspecified
                :foreground ,sol-yellow)))))


(use-package calendar
  :ensure nil
  :commands calendar
  :custom
  (calendar-week-start-day 1 "monday"))

(use-package tab-bar
  :ensure nil
  :after (general evil config-theme)
  :custom
  (tab-bar-close-last-tab-choice 'delete-frame)
  (tab-bar-new-tab-choice t)
  (tab-bar-close-button-show nil)
  (tab-bar-new-button-show nil)
  (tab-bar-close-tab-select 'left)
  (tab-bar-new-button nil)
  (tab-bar-new-tab-to 'right)
  (tab-bar-tab-name-function #'tab-bar-tab-name-truncated)
  :custom-face
  (tab-bar ((default . (:foreground unspecified
                        :background unspecified
                        :inverse-video nil
                        :underline nil
                        :inherit sol-superlight-foreground))))
  (tab-bar-tab ((default . (:foreground unspecified
                            :background unspecified
                            :underline unspecified
                            :bold nil
                            :box unspecified
                            :inherit (sol-superlight-background
                                      sol-foreground)))))
  (tab-bar-tab-inactive ((default . (:foreground unspecified
                                     :background unspecified
                                     :bold nil
                                     :inverse-video nil
                                     :inherit sol-light-foreground))))
  (tab-line ((default . (:inverse-video nil
                         :foreground unspecified
                         :background unspecified
                         :inherit sol-light-foreground))))
  (tab-bar-tab-highlight ((default . (:box t
                                      :foreground unspecified
                                      :background unspecified
                                      :inherit sol-superlight-background))))
  :general
  (:keymaps 'evil-window-map
   ;; single window in tab gets moved into frame
   "g f" #'(lambda ()
             (interactive)
             (unless (= 1 (length (window-list)))
               (tab-window-detach))
             (tab-detach))
   "g w" "g f"
   ;; entire tab gets moved into frame
   "g F" 'tab-detach
   "g W" "g F")
  ;; (:states 'normal
  ;;  "] t" #'tab-bar-switch-to-next-tab
  ;;  "[ t" #'tab-bar-switch-to-prev-tab)
  :init
  (cl-defun --new-tab-group-fn ()
    (cond
     ;; ((file-remote-p (pwd)) (tramp-file-name-host (tramp-dissect-file-name (pwd))))
     ((project-current) (project-root (project-current)))
     (t nil)))
  (setq tab-bar-new-tab-group #'--new-tab-group-fn)

  (evil-ex-define-cmd "gt" 'tab-bar-switch-to-next-tab)
  (evil-ex-define-cmd "gT" 'tab-bar-switch-to-prev-tab)
  (evil-define-command my-tab-bar-tab-edit (file)
    (interactive "<f>")
    (let ((tab-bar-new-tab-choice (if file file "*scratch*")))
      (tab-bar-new-tab)))
  (evil-ex-define-cmd "tabn[ew]" 'my-tab-bar-tab-edit)
  (evil-ex-define-cmd "tabe[dit]" 'tab-bar-new-tab)
  (evil-ex-define-cmd "tabc[lose]" 'tab-bar-close-tab)
  (evil-ex-define-cmd "tabo[ther]" 'tab-bar-close-other-tabs)
  (evil-define-command --tab-bar-rename-tab (name)
    (interactive "<a>")
    (tab-bar-rename-tab name))
  (evil-ex-define-cmd "tabr[ename]" '--tab-bar-rename-tab)
  (evil-ex-define-cmd "tr" 'tab-bar-rename-tab)
  (evil-ex-define-cmd "tab[s]" 'tab-bar-select-tab-by-name)
  (evil-ex-define-cmd "tt" "tabs")
  (evil-ex-define-cmd "tabm[ove]+" 'tab-bar-move-tab)
  (evil-ex-define-cmd "tabm[ove]-" 'tab-bar-move-tab-right)
  (evil-ex-define-cmd "tabd[etach]" 'tab-detach)
  :config
  (tab-bar-mode)
  (tab-bar-history-mode)
  ;; (cl-defun --tab-bar-tab-name-fn ()
  ;;   (require 'project)
  ;;   (let ((buffer-name (-> (minibuffer-selected-window)
  ;;                          (window-buffer)
  ;;                          (buffer-name))))
  ;;     (if-let* ((project-info (project-current)))
  ;;         (format "%s<%s>" buffer-name (project-root project-info))
  ;;       (format "%s" buffer-name))))
  ;; (customize-set-value 'tab-bar-tab-name-function #'--tab-bar-tab-name-fn)

  (define-advice delete-frame (:around (oldfun &rest _old_args)
                                       --tab-bar-delete-tab-or-emacs)
    (interactive)
    (let* ((tabs (cl-find-if (lambda (elem) (eq 'tabs (car elem)))
                          (frame-parameters)))
           (num-tabs (length (cdr tabs))))
      (if (eq num-tabs 1)
          (call-interactively oldfun)
        (tab-bar-close-tab)))))

  ;; (with-eval-after-load 'transient
  ;;   (transient-define-prefix --tab-bar ()
  ;;     [["Search"
  ;;       ("t" "Select tab by name" tab-bar-select-tab-by-name)]
  ;;      ["Move"
  ;;       (">>" "Move right" tab-bar-move-tab :transient t)
  ;;       ("<<" "Move left" tab-bar-move-tab-backward :transient t)]
  ;;      ["Manipulate"
  ;;       ("r" "Rename" tab-bar-rename-tab)
  ;;       ("c" "Close" tab-bar-close-tab)
  ;;       ("g" "Group" tab-bar-change-tab-group)]])
  ;;   (evil-ex-define-cmd "tt" '--tab-bar)))

(use-package grep
  :ensure nil
  :config
  (with-eval-after-load 'evil
    (evil-ex-define-cmd "lgr" #'lgrep)
    (with-eval-after-load 'consult
      (evil-set-command-property #'consult-grep :jump t)
      (evil-ex-define-cmd "gr" #'(lambda ()
                                   (interactive)
                                   (command-execute
                                    (if (file-remote-p default-directory)
                                        #'grep
                                      #'consult-grep)))))))

(use-package autorevert
  :ensure nil
  :custom
  (global-auto-revert-non-file-buffers t)
  :config
  (global-auto-revert-mode))

;; (use-package apropos
;;   :ensure nil
;;   :custom
;;   (apropos-do-all t)
;;   :init
;;   (with-eval-after-load 'evil
;;     (evil-define-command my-apropos (pattern)
;;       (interactive "<a>")
;;       (if pattern
;;           (apropos pattern)
;;         (info)))
;;     (evil-ex-define-cmd "h[elp]" 'my-apropos)))

(use-package ibuffer
  :ensure nil
  :hook
  (ibuffer-mode-hook . hl-line-mode))

(use-package compile
  :ensure nil
  :after config-theme
  :commands (compile recompile)
  :custom
  (compilation-auto-jump-to-first-error nil)
  (compilation-ask-about-save nil)
  (compilation-max-output-line-length nil)
  (compilation-always-kill t)
  (compilation-environment '("INSIDE_EMACS='true'"
                             "NEXTEST_SHOW_PROGRESS=counter"))
  (compile-command "" "Set the default to nothing")
  :custom-face
  (compilation-mode-line-run
   ((default . (:inherit sol-foreground))))
  (compilation-info
   ((default . (:foreground unspecified
                :bold nil
                :inherit sol-info))))
  (compilation-warning
   ((default . (:foreground unspecified
                :bold nil
                :inherit sol-warning))))
  (compilation-error
   ((default . (:foreground unspecified
                :underline t
                :inherit sol-warning))))
  (compilation-line-number
   ((default . (:foreground unspecified
                :background unspecified
                :inherit sol-light-foreground))))
  (compilation-column-number
   ((default . (:inherit compilation-line-number))))
  (compilation-mode-line-fail
   ((default . (:foreground unspecified
                :inherit compilation-error))))
  (compilation-mode-line-exit
   ((default . (:foreground unspecified
                :inherit sol-foreground))))
  :config
  (with-eval-after-load 'savehist
    (add-to-list 'savehist-additional-variables 'compile-history)
    (add-to-list 'savehist-additional-variables 'compile-command))
  (with-eval-after-load 'consult
    (general-define-key
     :keymaps 'compilation-mode-map
     :states 'normal
     "f f" #'consult-compile-error))
  ;; (defun my-colorize-completion-buffer ()
  ;;   (require 'ansi-color)
  ;;   (let ((inhibit-read-only t))
  ;;     (ansi-color-apply-on-region compilation-filter-start (point))))
  :general
  (compilation-mode-map
   :states 'normal
   "] ]" #'compilation-next-error
   "[ [" #'compilation-previous-error)
  :hook
  ;; (compilation-filter-hook . my-colorize-completion-buffer)
  (compilation-mode-hook . hl-line-mode)
  (compilation-mode-hook . visual-line-mode))

(use-package abbrev
  :ensure nil
  :blackout t
  :custom
  (save-abbrevs 'silently)
  (only-global-abbrevs t)
  :general
  (edit-abbrevs-mode-map
   [remap evil-save] 'abbrev-edit-save-buffer)
  (:states '(normal visual)
   :prefix my-default-evil-leader-key
   "a a" 'inverse-add-global-abbrev)
  :init
  ;; This makes it active globally
  (setq-default abbrev-mode t)
  (customize-set-variable 'abbrev-file-name (locate-user-emacs-file "abbrevs.el"))
  (with-eval-after-load 'evil
   (evil-define-command my-inverse-add-global-abbrev (beg end _type)
     "Generates an abbrev for the given visual selection."
     (interactive "<v>")
     (require 'abbrev)
     ;; nil if there is no visual region; the number of words in the
     ;; region otherwise
     ;; (add-global-abbrev
     ;;  (if (and beg end)
     ;;      (-> (buffer-substring-no-properties beg end)
     ;;          (split-string)
     ;;          (length))
     ;;    1))))
     ;; (evil-define-command ex-abbreviation (arg)
     ;;   "Attempts to replicate the :abbreviate function in vim.
     ;; :ab - Shows you the abbreviation tables
     ;; :ab A B [C D E] - Expands \"A\" to \"B C D E\". At least 2 arguments
     ;; must be given, otherwise it's a no-op."
     ;;   (interactive "<a>")
     ;;   ;; TODO: figure out what happens if we want the expansion to have
     ;;   ;; variable space length. We currently don't care, because odds are
     ;;   ;; we want our expansion to look like good english anyway.
     ;;   (if (not arg)
     ;;       (edit-abbrevs)
     ;;     (let* ((arguments (split-string arg))
     ;;            (size (safe-length arguments)))
     ;;       (cond
     ;;        ((= size 1) nil) ;; no op, as far as I can tell
     ;;        (t (let ((expansion (mapconcat 'identity (cdr arguments) " ")))
     ;;             (define-global-abbrev (car arguments) expansion)))))))
     ;; (evil-ex-define-cmd "ab[breviate]" 'ex-abbreviation))
     ;; (if (and beg end)
     ;;     (let ((current-prefix-arg 0))
     ;;       (call-interactively 'add-global-abbrev))
     ;;   (call-interactively 'inverse-add-global-abbrev))
     (let* ((name (if (region-active-p)
                      (buffer-substring-no-properties beg end)
                    (thing-at-point 'word)))
            (exp (read-string (format "abbrev for \"%s\": " name))))
       (define-abbrev global-abbrev-table (downcase name) exp)))))

(use-package comint
  :ensure nil
  :custom
  ;; Make cursor always move to end when entering insert mode in
  ;; comint modes
  (comint-scroll-to-bottom-on-input t)
  (comint-prompt-read-only t)
  :general
  (comint-mode-map
   :states '(normal insert)
   "C-l" #'comint-clear-buffer))

;; Make shell open in same window
;; - Related Spacemacs Issue :: https://github.com/syl20bnr/spacemacs/issues/6820
;; - Make shell mode update working directory :: https://emacs.stackexchange.com/questions/5589/automatically-update-default-directory-when-pwd-changes-in-shell-mode-and-term-m
(use-package shell
  :ensure nil
  :commands shell
  :config
  (with-eval-after-load 'evil
    (general-define-key
     :keymaps 'shell-command-mode-map
     :states 'normal
      "q" #'kill-current-buffer)
    (add-to-list 'evil-normal-state-modes 'shell-command-mode))
  :init
  (defun my-buffer-specific-shell ()
    (interactive)
    (let ((name (format "*shell<%s>*" (buffer-name))))
      (shell name)))
  (with-eval-after-load 'evil
    (--evil-define-splits "term" #'my-buffer-specific-shell))
  (add-to-list 'display-buffer-alist '("\\*shell\\*" . (display-buffer-same-window . nil)))
  :hook
  (shell-mode-hook . shell-dirtrack-mode)
  (shell-mode-hook . ansi-color-for-comint-mode-on)
  :config
  (with-eval-after-load 'org
   (org-babel-do-load-languages 'org-babel-load-languages '((shell . t)))))

(use-package eshell
  :ensure nil
  :commands eshell
  :after config-theme
  :custom-face
  (eshell-prompt
   ((default . (:foreground ,sol-green)))))

(use-package isearch
  :ensure nil
  :after config-theme
  :custom-face
  (isearch
   ((default . (:background unspecified
                :foreground ,sol-green
                :inherit sol-superlight-background))))
  (lazy-highlight
   ((default . (:distant-foreground unspecified
                :background unspecified
                :inherit match)))))

(use-package simple
  :ensure nil
  :after config-theme
  :custom
  (completion-auto-select nil)
  :custom-face
  (separator-line ((default . (:underline nil
                               :foreground unspecified))))
  :hook
  (find-file-hook . --easy-quit-shell-command-output-buffer)
  :config
  (cl-defun --easy-quit-shell-command-output-buffer ()
    (when (or (string-equal shell-command-buffer-name (buffer-name))
              (string-equal shell-command-buffer-name-async (buffer-name)))
      (general-define-key
       :keymaps 'local
       :states 'normal
       "q" #'kill-current-buffer)))

  ;; not a thing in older emacs versions
  (when (facep 'blink-matching-paren-offscreen)
    (custom-set-faces
     `(blink-matching-paren-offscreen
       ((default . (:inherit sol-strong-background))
        (((supports (:bold))) . (:bold t)))))))

(use-package so-long
  :ensure nil
  :custom
  (so-long-threshold 5000)
  :config
  (global-so-long-mode))

(use-package calc
  :ensure nil
  :commands calc
  :general
  (calc-edit-mode-map
   "C-c C-k" '(lambda () (interactive) (kill-buffer (current-buffer)))))

(use-package gud
  :ensure nil
  :after (evil transient)
  :mode ("\\.gdb\\'" . gdb-script-mode)
  :custom
  (gud-highlight-current-line t)
  :init
  (cl-defun --invoke-gdb ()
    (interactive)
    (require 'project)
    (if-let* ((project (project-current t))
              (default-directory (project-root project)))
        (call-interactively 'gdb)
      (gdb)))
  (evil-ex-define-cmd "gdb"
                      #'(lambda () (interactive)
                          (require 'gud)
                          ;; if `gud-break' is not defined, then we haven't
                          ;; called `gdb' at least once. For the sake of the
                          ;; transient, fast-forward to the invocation.
                          (if (not (fboundp 'gud-break))
                              (--invoke-gdb)
                            (command-execute '--gdb))))
  (evil-ex-define-cmd "gud" "gdb")
  :config
  (transient-define-prefix --gdb ()
   ["`gdb-mi' command dispatcher.\n"
    ["Debugger"
     ("RET" "Start debugging" --invoke-gdb)
     ("g r" "Refresh" gud-refresh)]

    ["Point-based commands"
     ("b" "Set breakpoint" gud-break)
     ("t" "Set temporary breakpoint" gud-tbreak)
     ("d" "Remove breakpoint" gud-remove)
     ("p" "Evaluate expression" gud-remove)
     ("u" "Execute to this line" gud-until)]

    ["Repl manipulation"
     ("f u" "Up frame" gud-up :transient t)
     ("f d" "Down frame" gud-down :transient t)
     ("n" "Step skipping functions" gud-next :transient t)
     ("s" "Step" gud-step :transient t)
     ("c" "Continue" gud-cont)]])

  (cl-defun --gdb-point-to-linespec ()
    "Generate a linespec compatible with gdb's `break' <FILENAME>:<LINE>"
    (interactive)
    (let* ((filename (file-name-nondirectory (buffer-file-name)))
           (line-num (line-number-at-pos (point) t))
           (linespec (format "%s:%s" filename line-num)))
      (kill-new linespec)
      (message "%s" linespec)))
  (cl-defun --gdb-linespec-to-point ()
    "From a linespec, find the originating file.
It's quite stupid at the moment, and assumes the line starts with `break'"
    (interactive)
    (require 'project)
    (let* ((line (thing-at-point 'line :no-properties))
           (_ (string-match "break \\(.*\\):\\([0-9]+\\)" line))
           (filename (match-string 1 line))
           (num (string-to-number (match-string 2 line)))
           (matches (seq-filter (lambda (f)
                                  (string-suffix-p filename f))
                                (project-files (project-current))))
           (match (if (length= matches 1)
                      (car matches)
                    (--completing-read "File: " matches :require-match t))))
      (find-file match)
      (goto-line num))))

(use-package smerge-mode
  :ensure nil
  :after (transient evil config-theme)
  :commands smerge-mode
  :custom-face
  (smerge-markers
   ((default . (:foreground ,sol-cyan
                :background unspecified
                :inherit (sol-light-foreground
                          sol-superlight-background)))))
  (smerge-base
   ((default . (:background unspecified
                :foreground ,sol-blue
                :inherit (sol-superlight-background)))))
  (smerge-lower
   ((default . (:background unspecified
                :foreground ,sol-yellow
                :inherit (sol-superlight-background)))))
  (smerge-upper
   ((default . (:background unspecified
                :foreground ,sol-violet
                :inherit (sol-superlight-background)))))
  (smerge-refined-added
   ((default . (:background unspecified
                :foreground ,sol-green
                :inherit (sol-superlight-background)))))
  (smerge-refined-removed
   ((default . (:background unspecified
                :foreground ,sol-red
                :inherit (sol-superlight-background)))))
  :init
  (transient-define-prefix --smerge ()
    ["Smerge mode command dispatcher."
     ["Navigation"
      ("k" "Previous hunk" (lambda ()
                             (interactive)
                             (smerge-prev)
                             (recenter)) :transient t)
      ("j" "Next hunk" (lambda () (interactive)
                         (smerge-next)
                         (recenter)) :transient t)]
     ["Selection"
      ("u" "Keep upper hunk" smerge-keep-upper :transient t)
      ("l" "Keep lower hunk" smerge-keep-lower :transient t)
      ("a" "Keep all hunks" smerge-keep-all :transient t)
      ("b" "Keep base hunk" smerge-keep-base :transient t)
      ("c" "Keep hunk at point" smerge-keep-current :transient t)
      ("s" "Resolve ('intelligently')" smerge-resolve :transient t)]
     ["Display"
      ("r" "Cycle Refine view" smerge-refine :transient t)
      ("d u" "Diff base/upper" smerge-diff-base-upper :transient t)
      ("d l" "Diff base/lower" smerge-diff-base-lower :transient t)
      ("d c" "Diff upper/lower" smerge-diff-upper-lower :transient t)]
     ["???? What are these commands"
      ("m" "Combine with Next" smerge-combine-with-next)]])
  (evil-ex-define-cmd "smerge" #'--smerge)
  :hook
  (after-save-hook . smerge-auto-leave))
  ;; (smerge-mode-hook . (lambda ()
  ;;                       (when (and (not smerge-mode) smerge-auto-leave)
  ;;                         (message "Auto-leaving smerge-mode")))))

(use-package rst
  :ensure nil
  :custom-face
  (rst-level-1
   ((default . (:background unspecified
                :inherit outline-1))))
  (rst-level-2
   ((default . (:background unspecified
                :inherit outline-2))))
  (rst-level-3
   ((default . (:background unspecified
                :inherit outline-3))))
  (rst-level-4
   ((default . (:background unspecified
                :inherit outline-4))))
  (rst-level-5
   ((default . (:background unspecified
                :inherit outline-5))))
  (rst-level-6
   ((default . (:background unspecified
                :inherit outline-6)))))

(use-package term
  :ensure nil
  :after config-theme
  :commands term
  :custom-face
  (term-color-red
   ((default . (:foreground ,sol-red
                :background ,sol-red))
    (((type nil)) . (:foreground ,sol-red
                     :background ,sol-red))))
  (term-color-green
   ((default . (:foreground ,sol-green
                :background ,sol-green))
    (((type nil)) . (:foreground ,sol-termcol-green
                     :background ,sol-termcol-green))))
  (term-color-yellow
   ((default . (:foreground ,sol-yellow
                :background ,sol-yellow))
    (((type nil)) . (:foreground ,sol-termcol-yellow
                     :background ,sol-termcol-yellow))))
  (term-color-green
   ((default . (:foreground ,sol-green
                :background ,sol-green))
    (((type nil)) . (:foreground ,sol-termcol-green
                     :background ,sol-termcol-green))))
  (term-color-blue
   ((default . (:foreground ,sol-blue
                :background ,sol-blue))
    (((type nil)) . (:foreground ,sol-termcol-blue
                     :background ,sol-termcol-blue))))
  (term-color-magenta
   ((default . (:foreground ,sol-magenta
                :background ,sol-magenta))
    (((type nil)) . (:foreground ,sol-termcol-magenta
                     :background ,sol-termcol-magenta))))
  (term-color-cyan
   ((default . (:foreground ,sol-cyan
                :background ,sol-cyan))
    (((type nil)) . (:foreground ,sol-termcol-cyan
                     :background ,sol-termcol-cyan))))
  (term-color-white
   ((default . (:foreground ,sol-base2
                :background ,sol-base2))
    (((type nil)) . (:foreground ,sol-termcol-base2
                     :background ,sol-termcol-base2)))))

;; this is done primarily for vterm, so if we're not using vterm these
;; values might be wrong
(use-package ansi-color
  :ensure nil
  :after config-theme
  :custom-face
  (ansi-color-bright-black
   ((default . (:foreground ,sol-base03
                :background ,sol-base03))
    (((type nil)) . (:foreground ,sol-termcol-base03
                     :background ,sol-termcol-base03))))
  (ansi-color-black
   ((default . (:foreground ,sol-base02
                :background ,sol-base02))
    (((type nil)) . (:foreground ,sol-termcol-base02
                     :background ,sol-termcol-base02))))
  (ansi-color-bright-blue
   ((default . (:foreground ,sol-base0
                :background ,sol-base0))
    (((type nil)) . (:foreground ,sol-termcol-base0
                     :background ,sol-termcol-base0))))
  (ansi-color-blue
   ((default . (:foreground ,sol-blue
                :background ,sol-blue))
    (((type nil)) . (:foreground ,sol-termcol-blue
                     :background ,sol-termcol-blue))))
  (ansi-color-bright-cyan
   ((default . (:foreground ,sol-base1
                :background ,sol-base1))
    (((type nil)) . (:foreground ,sol-termcol-base1
                     :background ,sol-termcol-base1))))
  (ansi-color-cyan
   ((default . (:foreground ,sol-cyan
                :background ,sol-cyan))
    (((type nil)) . (:foreground ,sol-termcol-cyan
                     :background ,sol-termcol-cyan))))
  (ansi-color-bright-green
   ((default . (:foreground ,sol-base01
                :background ,sol-base01))
    (((type nil)) . (:foreground ,sol-termcol-base01
                     :background ,sol-termcol-base01))))
  (ansi-color-green
   ((default . (:foreground ,sol-green
                :background ,sol-green))
    (((type nil)) . (:foreground ,sol-termcol-green
                     :background ,sol-termcol-green))))
  (ansi-color-bright-magenta
   ((default . (:foreground ,sol-violet
                :background ,sol-violet))
    (((type nil)) . (:foreground ,sol-termcol-violet
                     :background ,sol-termcol-violet))))
  (ansi-color-magenta
   ((default . (:foreground ,sol-magenta
                :background ,sol-magenta))
    (((type nil)) . (:foreground ,sol-termcol-magenta
                     :background ,sol-termcol-magenta))))
  (ansi-color-bright-red
   ((default . (:foreground ,sol-orange
                :background ,sol-orange))
    (((type nil)) . (:foreground ,sol-termcol-orange
                     :background ,sol-termcol-orange))))
  (ansi-color-red
   ((default . (:foreground ,sol-red
                :background ,sol-red))
    (((type nil)) . (:foreground ,sol-termcol-red
                     :background ,sol-termcol-red))))
  (ansi-color-bright-white
   ((default . (:foreground ,sol-base3
                :background ,sol-base3))
    (((type nil)) . (:foreground ,sol-termcol-base3
                     :background ,sol-termcol-base3))))
  (ansi-color-bright-yellow
   ((default . (:foreground ,sol-base00
                :background ,sol-base00))
    (((type nil)) . (:foreground ,sol-termcol-base00
                     :background ,sol-termcol-base00))))
  (ansi-color-yellow
   ((default . (:foreground ,sol-yellow
                :background ,sol-yellow))
    (((type nil)) . (:foreground ,sol-termcol-yellow
                     :background ,sol-termcol-yellow)))))

(use-package xref
  :ensure nil
  :config
  (when (executable-find "rg")
    (setq xref-search-program 'ripgrep))
  (setq xref-show-definitions-function #'xref-show-definitions-completing-read))

(use-package pulse
  :ensure nil
  :after config-theme
  :custom-face
  (pulse-highlight-start-face
   ((default . (:background unspecified
                :inherit sol-superlight-background)))))

(use-package info
  :ensure nil
  :after (config-theme general evil link-hint)
  :general
  (Info-mode-map
   :states 'normal
   "f" 'link-hint-open-link
   "]]" 'Info-next
   "[[" 'Info-prev)
  :config
  (with-eval-after-load 'consult
    (evil-ex-define-cmd "h[elp]" #'consult-info)
    (with-eval-after-load 'config-evil-helpers
      (--evil-define-splits "info" #'info)))
  :custom-face
  (info-node
   ((default . (:inherit sol-foreground)))))

(use-package shortdoc
  :ensure nil
  :after evil
  :commands shortdoc
  :init
  (evil-ex-define-cmd "cheatsheet" 'shortdoc)
  (evil-ex-define-cmd "cs" "cheatsheet")
  (evil-ex-define-cmd "hh" "cheatsheet"))

(use-package cus-edit
  :ensure nil
  :after config-theme
  :custom-face
  (custom-variable-tag
   ((default . (:foreground unspecified
                :inherit sol-strong-foreground)))))

(use-package diff-mode
  :ensure nil
  :hook
  (diff-mode-hook . font-lock-mode))

(use-package vc-hooks
  :ensure nil
  :after tramp
  :custom
  (vc-ignore-dir-regexp (format "\\(%s\\)\\|\\(%s\\)"
                                vc-ignore-dir-regexp
                                tramp-file-name-regexp)))

(use-package winner
  :ensure nil
  :config
  (winner-mode))

(use-package xclip
  :ensure (:host github :repo "emacs-straight/xclip" :branch "master")
  :config
  (xclip-mode))

;; When using the terminal, if it supports ssh, yank to clipboard directly. This somehow bypasses
;; ssh.
;; https://gist.github.com/aont/76b6060e592acf076dc3588d6a9afbf1
(defun --copy-to-osc52 (text)
  "Send TEXT to the system clipboard via OSC52."
  (require 'dash nil t)
  (unless (display-graphic-p)
    (--> text
         (string-trim it)
         (encode-coding-string it 'utf-8)
         (base64-encode-string it t)
         (concat "\e]52;c;" it "\a")
         (send-string-to-terminal it))))
 
(defun --osc52-copy-last-kill ()
  "Copy last killed text via OSC52."
  (when kill-ring (--copy-to-osc52 (car kill-ring))))

;; Hook into the standard kill commands
(define-advice kill-new (:after (&rest _) --osc52-enable) (--osc52-copy-last-kill))
(define-advice kill-append (:after (&rest _) --osc52-enable) (--osc52-copy-last-kill))

(provide 'config-emacs)
