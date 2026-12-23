;; -*- lexical-binding: nil; -*-

;;; config-qol.el --- Packages that add quality of life to existing emacs packages

(require 'config-emacs)
(eval-when-compile (when (locate-library "evil")
                     (let ((after-load-alist nil)
                           (after-load-functions nil))
                       (require 'evil)))) ;; evil-define-command, etc.

(use-package context-transient
  :ensure (:host github :repo "licht1stein/context-transient.el")
  :after transient
  :commands context-transient
  :general
  (:states 'normal
   "|" #'context-transient))

(use-package fancy-compilation
  :after compile
  :ensure (:host github :repo "emacsmirror/fancy-compilation" :branch "master")
  :custom
  (fancy-compilation-override-colors nil)
  (fancy-compilation-scroll-output 'first-error)
  (fancy-compilation-quiet-prolog nil)
  (fancy-compilation-quiet-prelude nil)
  :config
  (fancy-compilation-mode))

(use-package which-key
  :ensure nil
  :demand t
  :init
  (with-eval-after-load 'evil
    (customize-set-value 'which-key-allow-evil-operators t)
    ;; note that this is marked as *experimental*
    (customize-set-value 'which-key-show-operator-state-maps t))
  :custom
  (which-key-use-C-h-commands nil)
  (which-key-is-verbose t)
  (which-key-popup-type 'minibuffer)
  (which-key-side-window-max-width 0.33)
  (which-key-max-display-columns nil)
  (which-key-show-docstrings t)
  (which-key-show-remaining-keys t)
  (which-key-show-prefix 'top)
  (which-key-side-window-location 'bottom)
  (which-key-lighter "")
  ;; :general
  ;; (:states 'normal
  ;;  "C-h M-k" 'which-key-show-keymap
  ;;  "C-h M-m" 'which-key-show-full-major-mode)
  :config
  (which-key-mode))

(use-package hl-todo
  ;; :ensure (:host github :repo "tarsius/hl-todo")
  :demand t
  :blackout t
  :config
  (global-hl-todo-mode)
  (with-eval-after-load 'evil
    (evil-ex-define-cmd "it" #'(lambda ()
                                 (interactive)
                                 (command-execute #'hl-todo-insert)
                                 (evil-insert-state))))
  :hook ((prog-mode-hook  . hl-todo-mode)
         (yaml-mode-hook  . hl-todo-mode))
  :custom
  (hl-todo-keyword-faces `(("TODO"  . sol-strong-foreground)
                           ("DEBUG" . sol-strong-foreground)
                           ;; ("NOTE"  . sol-strong-foreground)
                           ("FIXME" . sol-strong-foreground)))
  :general
  ;; (:states 'normal
  ;;  :prefix my-default-evil-leader-key
  ;;  "t t" 'my-helm-swoop-hl-todo)
  (:keymaps 'evil-normal-state-map
   "[ t"  'hl-todo-previous
   "] t"  'hl-todo-next))
;; :init
;;TODO: Make this search for regexes
;; (defun my-helm-swoop-hl-todo () (interactive)
;;        (require 'helm-swoop)
;;        (helm-swoop :$query hl-todo-regexp :$multiline 4)))
;; Stolen from https://github.com/emacs-helm/helm/wiki/Developing. Convenient!
;; Not used because we don't incrementally search for todos
;; (defun my-helm-hl-todo-items ()
;;   "Show `hl-todo'-keyword items in buffer."
;;   (interactive)
;;   (hl-todo--setup)
;;   (helm :sources (helm-build-in-buffer-source "hl-todo items"
;;                    :data (current-buffer)
;;                    :candidate-transformer (lambda (candidates)
;;                                             (cl-loop for c in candidates
;;                                                      when (string-match hl-todo--regexp c)
;;                                                      collect c))
;;                    :get-line #'buffer-substring)
;;         :buffer "*helm hl-todo*"))

(use-package consult-todo
  :after hl-todo
  :config
  (cl-defun --consult-todo ()
    (interactive)
    (require 'project)
    (require 'dash)
    (consult-todo (-filter #'buffer-file-name
                           (project-buffers (project-current)))))
  (with-eval-after-load 'evil
    (evil-set-command-property #'consult-todo :jump t)
    (evil-set-command-property #'--consult-todo :jump t)))

;; TODO: update `dired-collapse--create-ov' to not hardcode the shadow
;; face. This should be a PR
(use-package dired-hacks
  :after dired
  :ensure (:host github :repo "Fuco1/dired-hacks")
  :hook ((dired-mode-hook . dired-collapse-mode)
         (dired-mode-hook . --maybe-activate-dired-filter-mode))
  :init
  (cl-defun --maybe-activate-dired-filter-mode ()
    (unless (file-remote-p default-directory)
      (dired-filter-mode)))
  :custom
  (dired-subtree-use-backgrounds t)
  (dired-subtree-line-prefix "    ")
  :general
  (dired-mode-map
   :states 'normal
   "<TAB>" #'dired-subtree-toggle)
  :custom-face
  (dired-subtree-depth-1-face
   ((default . (:foreground unspecified
                :inherit sol-superlight-background))))
  (dired-subtree-depth-2-face
   ((default . (:foreground unspecified
                :inherit sol-background))))
  (dired-subtree-depth-3-face
   ((default . (:foreground unspecified
                :inherit sol-superlight-background))))
  (dired-subtree-depth-4-face
   ((default . (:foreground unspecified
                :inherit sol-background))))
  (dired-subtree-depth-5-face
   ((default . (:foreground unspecified
                :inherit sol-superlight-background))))
  (dired-subtree-depth-6-face
   ((default . (:foreground unspecified
                :inherit sol-background)))))

(use-package trashed
  :commands (trashed)
  :custom
  (trashed-action-confirmer 'y-or-n-p)
  (trashed-use-header-line t)
  (trashed-sort-key '("Date deleted" . t))
  (trashed-date-format "%Y-%m-%d %H:%M:%S"))

(use-package dumb-jump
  :ensure (:host github :repo "jacktasia/dumb-jump")
  :config
  (add-to-list 'xref-backend-functions #'dumb-jump-xref-activate))

(use-package helpful
  :ensure (:host github :repo "Wilfred/helpful")
  :defer 2
  :general
  ("C-h k"   'helpful-key
   "C-h f"   'helpful-callable
   "C-h x"   'helpful-command
   "C-h v"   'helpful-variable
   "C-h o"   'helpful-symbol
   "C-h RET" 'helpful-at-point
   "C-h M-k" '--helpful-keymap)
  :init
  (defun --helpful-keymap ()
    (interactive)
    (require 'helpful)
    (let ((sym (--completing-read "Keymap: " obarray
                                  :predicate #'(lambda (sym)
                                                 (and (boundp sym)
                                                      (keymapp (symbol-value sym))))
                                  :require-match t)))
      (-> sym (intern) (helpful-symbol))))
  :config
  (general-define-key
   :keymaps 'helpful-mode-map
   :states 'normal
   "f" 'link-hint-open-link
   "y f" 'link-hint-copy-link))
;; (helpful-mode-map
;;  :states 'normal
;;  "f" 'ace-link-help
;;  "F" 'ace-link-help))

(use-package elisp-demos
  :after (helpful)
  :ensure (:host github :repo "xuchunyang/elisp-demos"
           :files (:defaults "elisp-demos.org"))
  :config
  (with-eval-after-load 'helpful
    (advice-add 'helpful-update :after #'elisp-demos-advice-helpful-update))
  (advice-add 'describe-function-1 :after #'elisp-demos-advice-describe-function-1))

(use-package writeroom-mode
  :ensure (:host github :repo "joostkremers/writeroom-mode")
  :commands (writeroom-mode)
  :custom
  (writeroom-mode-line t)
  (writeroom-bottom-divider-width 0)
  (writeroom-maximize-window nil)
  (writeroom-fullscreen-effect 'maximized)
  (writeroom-width 100)
  (writeroom-restore-window-config nil)
  ;; :general
  ;; (:states 'normal
  ;;  "g z" 'writeroom-mode)
  :init
  (with-eval-after-load 'evil
    (evil-ex-define-cmd "writeroom" 'writeroom-mode)))
;; :hook
;; ((writeroom-mode-hook . (lambda () (require 'focus)
;;                      (if writeroom-mode
;;                          (progn (focus-init)
;;                                 (when display-line-numbers-mode
;;                                   (display-line-numbers-mode -1)))
;;                        (focus-terminate)
;;                        (unless display-line-numbers-mode
;;                          (display-line-numbers-mode)))))))

(use-package rainbow-mode
  :ensure (:host github :repo "emacs-straight/rainbow-mode" :branch "master"))

(use-package cursor-flash
  :disabled t
  ;; very laggy on large files.
  ;; TODO (pangt): figure out a way to conditionally disable
  :ensure (:host github :repo "Boruch-Baum/emacs-cursor-flash")
  :after config-theme
  :custom-face
  (cursor-flash-face ((default . (:foreground ,sol-green
                                  :background unspecified))))
  :config
  (cursor-flash-mode))

;; whitespace
(use-package whitespace-cleanup-mode
  :ensure (:host github
           :repo "purcell/whitespace-cleanup-mode"
           :branch "main")
  :config
  (global-whitespace-cleanup-mode))

(use-package flycheck
  :disabled t
  :if (not (boundp 'flymake-show-diagnostics-at-end-of-line))
  :ensure (:host github :repo "flycheck/flycheck")
  :after config-theme
  :custom
  (flycheck-mode-line nil)
  (flycheck-indication-mode 'left-margin)
  (flycheck-auto-display-errors-after-checking nil)
  (flycheck-display-errors-function nil)
  :custom-face
  (flycheck-error-list-highlight
   ((default . (:extend t :inherit sol-superlight-background))))
  (flycheck-error
   ((default . (:underline nil
                :inherit sol-error))))
  (flycheck-info
   ((default . (:underline nil
                :inherit sol-info))))
  (flycheck-warning
   ((default . (:underline nil
                :inherit sol-warning))))
  ;; :hook
  ;; (prog-mode-hook . flycheck-mode)
  :config
  (when (featurep 'eglot)
    (global-flycheck-eglot-mode))

  (define-advice flycheck-mode-line-status-text
      (:filter-return (text) --flycheck-mute-modeline-colors)
    "Make the modeline coloring of flycheck warnings/errors less striking."
    (put-text-property 0 (length text) 'face 'default text)
    text))

(use-package consult-flycheck
  :disabled t
  :if (not (boundp 'flymake-show-diagnostics-at-end-of-line))
  :after flycheck
  :commands (consult-flycheck)
  :init
  (with-eval-after-load 'evil
    (evil-ex-define-cmd "fe" #'consult-flycheck)
    (evil-ex-define-cmd "fq" "fe")
    (evil-ex-define-cmd "feb" #'flycheck-list-errors)))

(use-package engine-mode
  :disabled t
  :commands defengine
  :after (evil general)
  :init
  (evil-define-command --ddg-search (beg end _type)
    (interactive "<v>")
    (require 'engine-mode)
    (unless (boundp 'engine/search-duckduckgo)
      (defengine duckduckgo
        "https://duckduckgo.com/?q=%s"))
    (let* ((query-region (when (use-region-p)
                           (buffer-substring beg end)))
           (query-params (when (evil-ex-p)
                           evil-ex-argument))
           (query-args (list query-params query-region))
           (query (if (-none-p 'identity query-args)
                      (read-string "Search: " nil nil
                                   (thing-at-point 'word))
                    (s-join " " query-args))))
      (engine/search-duckduckgo query)))
  ;; (evil-ex-define-cmd "ddg" '--ddg-search)
  :general
  (:states '(normal motion visual)
   "K" '--ddg-search))

(use-package persistent-scratch
  :demand t
  :ensure (:host github :repo "Fanael/persistent-scratch" :branch "master")
  :after evil
  :hook
  ;; (after-init-hook . persistent-scratch-setup-default)
  (elpaca-after-init-hook . persistent-scratch-setup-default)
  (after-change-major-mode-hook . (lambda ()
                                    (when (persistent-scratch-default-scratch-buffer-p)
                                      (persistent-scratch-mode))))
  :general
  (persistent-scratch-mode-map
   :states 'normal
   [remap evil-write] 'persistent-scratch-save
   [remap revert-file] 'persistent-scratch-restore)
  :custom
  (persistent-scratch-backup-directory (file-name-concat user-emacs-directory "var" "scratch"))
  :config
  (with-eval-after-load 'context-transient
    (context-transient-define scratch
                              :doc "Scratch buffer operations."
                              :buffer "*scratch*"
                              :menu
                              ["Persistent Scratch"
                               [("w" "Write" persistent-scratch-save)
                                ("e" "Read" persistent-scratch-restore)
                                ("n" "New buffer" persistent-scratch-new-backup)]
                               [("f w" "Write to file" persistent-scratch-save-to-file)
                                ("f e" "Read from file" persistent-scratch-restore-from-file)]])))

(use-package link-hint
  :after (avy evil)
  :commands (link-hint-open-link
             link-hint-open-link-at-point
             link-hint-copy-link
             link-hint-copy-link-at-point)
  :custom
  ;; With no link at point, pick one with avy instead.
  (link-hint-action-fallback-commands
   (list :open #'link-hint-open-link
         :copy #'link-hint-copy-link))
  :init
  (with-eval-after-load 'evil
    (evil-ex-define-cmd "yx" #'link-hint-copy-link-at-point)
    (evil-ex-define-cmd "fx"  'link-hint-open-link)
    (evil-ex-define-cmd "fy"  'link-hint-copy-link))
  :general
  (:states 'normal
   "g x" #'link-hint-open-link-at-point
   "g X" #'link-hint-copy-link-at-point)
  (:keymaps 'help-mode-map
   :states '(motion normal)
   "f" 'link-hint-open-link
   "y f" 'link-hint-copy-link))

(use-package highlight-indent-guides
  :disabled t
  :commands (highlight-indent-guides-mode)
  :after (general config-theme)
  :blackout t
  :general
  (:states 'normal
   :prefix my-default-evil-leader-key
   "|" #'(lambda () (interactive)
           (when (featurep 'display-fill-column-indicator)
             (display-fill-column-indicator-mode 'toggle))
           (when (featurep 'highlight-indent-guides)
             (highlight-indent-guides-mode 'toggle))))
  :custom
  (highlight-indent-guides-auto-enabled nil)
  ;; (highlight-indent-guides-method 'character)
  (highlight-indent-guides-method 'column)
  (highlight-indent-guides-responsive 'stack)
  :custom-face
  (highlight-indent-guides-even-face
   ((t . (:inherit sol-foreground))))
  (highlight-indent-guides-stack-even-face
   ((t . (:inherit sol-superlight-background))))
  (highlight-indent-guides-top-even-face
   ((t . (:inherit sol-superlight-background))))

  (highlight-indent-guides-odd-face
   ((t . (:inherit sol-foreground))))
  (highlight-indent-guides-stack-odd-face
   ((t . (:inherit sol-superlight-background))))
  (highlight-indent-guides-top-odd-face
   ((t . (:inherit sol-superlight-background))))

  (highlight-indent-guides-character-face
   ((t . (:inherit sol-superlight-foreground))))
  (highlight-indent-guides-top-character-face
   ((t . (:inherit sol-superlight-foreground))))
  (highlight-indent-guides-stack-character-face
   ((t . (:inherit sol-superlight-background))))
  ;; :init
  ;; (cl-defun --maybe-highlight-indent-guides-mode ()
  ;;   (when (display-graphic-p)
  ;;     (require 'highlight-indent-guides)
  ;;     (highlight-indent-guides-mode)))
  :hook
  ;; (prog-mode-hook . --maybe-highlight-indent-guides-mode))
  (prog-mode-hook . highlight-indent-guides-mode)
  (yaml-mode-hook . highlight-indent-guides-mode)
  (yaml-ts-mode-hook . highlight-indent-guides-mode))

(use-package fill-function-arguments
  :ensure (:host github :repo "davidshepherd7/fill-function-arguments")
  :after general
  :commands (fill-function-arguments-dwim)
  :custom (fill-function-arguments-indent-after-fill t)
  :general
  (:states 'normal
   "g *" 'fill-function-arguments-dwim))

(use-package macrostep
  :commands (macrostep-expand)
  :after config-theme
  :custom-face
  (macrostep-expansion-highlight-face
   ((default . (:inherit sol-light-background
                :foreground ,sol-green)))))

(use-package eros
  :after config-theme
  :custom-face
  (eros-result-overlay-face ((t . (:box nil
                                   :background unspecified
                                   :inherit shadow))))
  :config
  (eros-mode))

;; https://github.com/Silex/docker.el
(use-package docker
  :disabled t ;; can't find aio mirror on github
  :commands docker
  :after evil
  :init
  (evil-ex-define-cmd "docker" #'docker))

(use-package svg-lib
  :ensure (:host github :repo "rougier/svg-lib"))

(use-package svg-tag-mode
  :after svg-lib)

;; https://github.com/akermu/emacs-libvterm
;;
;; Ensure that `libtool` is installed. On Ubuntu this can be done via
;; `libtool-bin`.
(use-package vterm
  :disabled t
  :if (not (eq system-type 'windows-nt))
  :after (evil config-evil-helpers)
  :preface
  (setq vterm-always-compile-module t)
  :custom
  (vterm-environment '("INSIDE_EMACS=true"))
  (vterm-max-scrollback 100000 "maximum allowed without editing source file.")
  (vterm-always-compile-module t)
  :config
  ;; ;; helper function to set up bacon
  ;; (defun --launch-terminal-application-in-project (program &optional display-name)
  ;;   (interactive)
  ;;   (if-let* ((project (project-current))
  ;;             (project-root (project-root project))
  ;;             (project-name (file-name-nondirectory (directory-file-name project-root)))
  ;;             (buffer-name (format "*vterm - %s - %s*" project-name (if display-name display-name program))))
  ;;       (cond
  ;;        ;; ((not (file-exists-p (expand-file-name "Cargo.toml" project-root)))
  ;;        ;;  (message "Project has no Cargo.toml"))
  ;;        ((get-buffer buffer-name) (switch-to-buffer buffer-name))
  ;;        (t (let ((default-directory project-root))
  ;;             (vterm buffer-name)
  ;;             (switch-to-buffer buffer-name)
  ;;             (vterm-send-string program)
  ;;             (vterm-send-return))))
  ;;     (message "Not inside a project")))
  ;; (when (executable-find "bacon")
  ;;   (--evil-define-splits "bacon" #'(lambda ()
  ;;                                     (interactive)
  ;;                                     (--launch-terminal-application-in-project "bacon"))))
  (defun --vterm-maybe-export-editor ()
    "Run `with-editor-export-editor' in vterm buffers, except claude-code ones."
    (unless (and (fboundp 'claude-code--buffer-p)
                 (claude-code--buffer-p (current-buffer)))
      (with-editor-export-editor)))
  (with-eval-after-load 'with-editor
    ;; Drop any bare `with-editor-export-editor' left over from a previous
    ;; revision of this config; it would otherwise run unconditionally
    ;; alongside the wrapper below.
    (remove-hook 'vterm-mode-hook #'with-editor-export-editor)
    (add-hook 'vterm-mode-hook #'--vterm-maybe-export-editor))
  (--evil-define-splits "term" #'vterm))

(use-package multi-vterm
  :disabled t
  :if (not (eq system-type 'windows-nt))
  :after (vterm evil config-evil)
  :preface
  (setq vterm-always-compile-module t)
  :custom
  (multi-vterm-buffer-name "vterm")
  :general
  (general-define-key
   :keymaps 'project-prefix-map
   "s" '--multi-vterm-project) ;; overrides `project-shell'
  :init
  (--evil-define-splits "term" #'multi-vterm)
  (cl-defun --multi-vterm-project ()
    (interactive)
    (require 'multi-vterm)
    (cl-letf (((symbol-function 'switch-to-buffer-other-window)
               #'switch-to-buffer))
      (command-execute #'multi-vterm-project))))

(use-package dwim-shell-command
  :disabled t ;; find a use for this eventually... maybe
  :ensure (:host github :repo "xenodium/dwim-shell-command"))

(use-package scopeline
  :disabled t
  :if (and (fboundp 'treesit-available-p)
           (treesit-available-p))
  :ensure (:host github :repo "meain/scopeline.el" :branch "master")
  :after (treesit config-theme)
  :hook (prog-mode-hook . scopeline-mode)
  :blackout t
  :custom
  (scopeline-overlay-prefix " ^^^ ")
  (scopeline-overlay-prefix " ")
  (scopeline-min-lines 10)
  :custom-face
  (scopeline-face
   ((default . (:weight ultra-light
                :inherit sol-light-foreground))))
  :config
  (with-eval-after-load 'eglot
    (custom-set-faces
     `(scopeline-face
       ((default . (:inherit eglot-inlay-hint-face)))))))

;; Don't forget to set =chatgpt-shell-openai-key= somewhere.
(use-package chatgpt-shell
  :disabled t
  :ensure (:host github :repo "xenodium/chatgpt-shell")
  :after (dash evil)
  :commands chatgpt-shell-prompt
  :general
  (chatgpt-shell-mode-map
   "RET" nil
   "C-<return>" 'comint-send-input)
  :custom
  (chatgpt-shell-request-timeout 300)
  (chatgpt-shell-insert-queries-inline nil)
  (chatgpt-shell-history-path no-littering-var-directory)
  (chatgpt-shell-display-function
   #'(lambda (buf)
       (pop-to-buffer buf #'display-buffer-pop-up-window)))
  (chatgpt-shell-prompt-query-response-style 'shell)
  :hook
  (chatgpt-shell-mode-hook . (lambda ()
                               (when (bound-and-true-p parinfer-rust-mode)
                                 (parinfer-rust-mode 0))))
  :config
  (setq chatgpt-shell-system-prompt
        (-find-index (lambda (elem)
                       (string-equal "Programming" (car elem)))
                     chatgpt-shell-system-prompts))
  (setq chatgpt-shell-model-version
        (-find-index (lambda (elem)
                       (string-equal "gpt-4-turbo-preview" elem))
                     chatgpt-shell-model-versions))
  (setq chatgpt-shell-welcome-function
        #'(lambda (config)
            "Adapted from `shell-maker-welcome-function'"
            (format
             "Welcome to %s shell\n\n  Type %s and press %s for details.\n\n"
             (propertize (shell-maker-config-name config)
                         'font-lock-face 'font-lock-comment-face)
             (propertize "help" 'font-lock-face 'italic)
             (shell-maker--propertize-key-binding "-shell-submit" config))))
  :init
  (evil-define-command --evil-gpt-cmd (prompt)
    (interactive "<a>")
    (require 'chatgpt-shell)
    (if prompt
        (chatgpt-shell-send-to-buffer prompt)
      (chatgpt-shell)))
  (evil-ex-define-cmd "gpt" #'--evil-gpt-cmd))

(use-package exec-path-from-shell
  :if (not (eq system-type 'windows-nt))
  :config
  (exec-path-from-shell-initialize))

(use-package sudo-edit
  :if (not (eq system-type 'windows-nt))
  :commands sudo-edit)

(use-package restart-emacs
  :if (not (eq system-type 'darwin))
  :ensure (:host github :repo "iqbalansari/restart-emacs")
  :commands (restart-emacs restart-emacs-start-new-emacs)
  :after evil
  :init
  (evil-ex-define-cmd "restart" 'restart-emacs)
  (evil-ex-define-cmd "restarttest" 'restart-emacs-start-new-emacs))

;; currently just for claude
(use-package eat
  :if (not (eq system-type 'windows-nt))
  :after (config-evil-helpers)
  :ensure (:type git
           :host github
           :repo "emacsmirror/eat"
           :files ("*.el" ("term" "term/*.el") "*.texi"
                   "*.ti" ("terminfo/e" "terminfo/e/*")
                   ("terminfo/65" "terminfo/65/*")
                   ("integration" "integration/*")
                   (:exclude ".dir-locals.el" "*-tests.el")))
  :commands (eat eat-project)
  :general
  (:states 'normal
   "g RET" #'--toggle-eat
   "g \\"  #'--toggle-eat)
  (eat-mode-map
   :states 'normal
   "q" #'delete-window)
  (eat-mode-map
   :states 'insert
   "M-y" #'eat-yank-from-kill-ring)
  ;; Unbind C-[ from eat's semi-char mode so evil can return to normal
  ;; mode. Use C-c C-z to toggle sending ESC to the terminal when needed.
  (eat-semi-char-mode-map
   "C-[" nil)
  :hook
  (eat-mode-hook . eat-blink-mode)
  (eshell-load-hook . eat-eshell-mode)
  (eshell-load-hook . eat-eshell-visual-command-mode)
  :custom
  (eat-shell-prompt-annotation-position 'right-margin)
  (eat-term-scrollback-size nil)
  (eat-term-inside-emacs "true")
  (eat-enable-yank-to-terminal t)
  :init
  (defun --toggle-eat ()
    "Toggle an eat terminal buffer. Dismiss if already in one."
    (interactive)
    (if (derived-mode-p 'eat-mode)
        (delete-window)
      (pop-to-buffer
       (or (let ((root (when-let* ((proj (project-current)))
                         (project-root proj))))
             (cl-find-if
              (lambda (b) (and (string-search "\*eat" (buffer-name b))
                               (with-current-buffer b
                                 (and (derived-mode-p 'eat-mode)
                                      (or (null root)
                                          (string-prefix-p root default-directory))))))
              (buffer-list)))
           (save-window-excursion
             (if (project-current) (eat-project) (eat))
             (current-buffer))))
      (eat-semi-char-mode)
      (evil-insert-state))))
;; (--evil-define-splits "term" #'(lambda () (interactive)
;;                                  (if (project-current)
;;                                      (eat-project)
;;                                    (eat)))))
;; (--evil-define-splits "nterm" #'(lambda () (interactive)
;;                                   (if (project-current)
;;                                       (eat-project t)
;;                                     (eat nil t)))))
;; (--evil-define-splits "ps" "term")
;; (--evil-define-splits "ss" "term"))
;; (--evil-define-splits "bacon"
;;                       #'(lambda () (interactive)
;;                           (when-let* ((project (project-current))
;;                                       (eat-buffer-name (format "*bacon<%s>*"
;;                                                                (project-root project))))
;;                             (eat "bacon")))))

(use-package kubernetes
  :disabled t ;; seems like it got hacked; wait for it to fix itself
  :commands kubernetes-dispatch
  :after evil
  :init
  (evil-ex-define-cmd "k" #'kubernetes-dispatch)
  (evil-ex-define-cmd "k8s" "k")
  (evil-ex-define-cmd "kube" "k8s"))

(use-package kubernetes-vars
  :ensure nil
  :no-require t
  :after (kubernetes config-theme)
  :custom-face
  (kubernetes-namespace
   ((default . (:foreground ,sol-green))))
  (kubernetes-json-key
   ((default . (:bold t
                :inherit sol-foreground))))
  (kubernetes-selector
   ((default . (:inherit sol-light-background-i)))))

(use-package k8s-mode
  :commands k8s-mode
  :ensure (:host github :repo "TxGVNN/emacs-k8s-mode" :branch "master"))

;; (use-package kubernetes-evil
;;   :after kubernetes)

(use-package plz
  :ensure (:host github :repo "emacs-straight/plz" :branch "master")
  :if (executable-find "curl")
  :commands plz)

(use-package casual-suite
  :disabled t ;; load time reasons
  :ensure t)

(use-package buffer-box
  :if (not (display-graphic-p))
  :after evil
  :ensure (:host github :repo "rougier/buffer-box" :branch "master")
  :commands buffer-box
  :custom
  (buffer-box-style-inactive 'default)
  :custom-face
  (buffer-box-face-active
   ((default . (:foreground unspecified
                :background unspecified
                :inherit sol-light-foreground))))
  (buffer-box-face-inactive
   ((default . (:foreground unspecified
                :background unspecified
                :inherit sol-light-foreground))))
  :init
  (evil-ex-define-cmd "bbox" #'buffer-box))
;; :hook
;; (eat-mode-hook . buffer-box-on)
;; (helpful-mode-hook . buffer-box-on)
;; (dired-mode-hook . buffer-box-on))
;; (vterm-mode-hook . buffer-box-on)
;; ;; (compilation-mode-hook . buffer-box-on)
;; (sql-interactive-mode-hook . buffer-box-on)
;; (gptel-mode-hook . buffer-box-on))
;; ;; (with-editor-mode-hook . buffer-box-on))
;; ;; (comint-mode-hook . buffer-box-on))

;; [SLOP] Author: Claude. GitHub mirror of Codeberg's
;; ideasman42/emacs-idle-highlight-mode: the corporate firewall only
;; allows github.com.
(use-package idle-highlight-mode
  :ensure (:host github :repo "emacsmirror/idle-highlight-mode")
  :config
  (idle-highlight-global-mode)
  :custom-face
  (idle-highlight
   ((default . (:inherit sol-superlight-background)))))

(use-package refine
  :ensure (:host github :repo "Wilfred/refine")
  :general
  (refine-mode-map
   :states 'normal
   "q" #'(lambda () (interactive) (kill-current-buffer))
   "g r" #'refine-update

   "e" #'refine-edit
   "RET" #'refine-edit

   "d d" #'refine-delete

   "a" #'refine-insert-after
   "i" #'refine-insert

   "j" #'refine-next
   "k" #'refine-previous
   "M-j" #'refine-next
   "M-k" #'refine-previous))

(use-package buffer-terminator
  :ensure (:host github :repo "jamescherti/buffer-terminator.el" :branch "main")
  :config
  (buffer-terminator-mode))

(use-package flamegraph
  :ensure (:host github :repo "dgutov/emacs-flamegraph" :branch "main")
  :commands
  (flamegraph-profiler-report flamegraph-find-profile))

(use-package hyperbole
  :disabled t
  :ensure (:host github :repo "rswgnu/hyperbole" :branch "master")
  :config
  (hyperbole-mode))

(use-package hywiki
  :disabled t
  :after hyperbole
  :ensure nil
  :config
  (hywiki-mode))

(use-package apheleia
  :ensure (:host github :repo "radian-software/apheleia" :branch "main")
  :config
  (with-eval-after-load 'rust-ts-mode
    ;; disable autoformatting in rust modes because using rustfmt
    ;; directly is terrible; eglot buffers use the `--eglot' formatter
    ;; instead (see below).
    (add-to-list 'apheleia-inhibit-functions
                 #'(lambda () (and (derived-mode-p 'rust-mode 'rust-ts-mode)
                                   (not (eq apheleia-formatter '--eglot))))))
  ;; upstream only maps bash-ts-mode
  (add-to-list 'apheleia-mode-alist '(sh-mode . shfmt))

  (with-eval-after-load 'eglot
    (cl-defun --apheleia-eglot-format (&key buffer scratch callback &allow-other-keys)
      "Apheleia formatter using BUFFER's eglot server (textDocument/formatting).
The server formats its own view of BUFFER, so this must run first in a
formatter chain."
      (condition-case err
          (with-current-buffer buffer
            (let ((linepos eglot-move-to-linepos-function))
              (eglot--signal-textDocument/didChange)
              (jsonrpc-async-request
               (eglot--current-server-or-lose)
               :textDocument/formatting
               (list :textDocument (eglot--TextDocumentIdentifier)
                     :options (list :tabSize tab-width
                                    :insertSpaces (if indent-tabs-mode :json-false t)
                                    :insertFinalNewline (if require-final-newline t :json-false)
                                    :trimFinalNewlines (if delete-trailing-lines t :json-false)))
               :success-fn
               (lambda (edits)
                 (funcall callback
                          (condition-case err
                              (with-current-buffer scratch
                                ;; The server's position encoding is buffer-local to BUFFER.
                                (setq-local eglot-move-to-linepos-function linepos)
                                (refactor-apply-text-edits (eglot--convert-lsp-edits edits)
                                                           :silent t)
                                nil)
                            (error err))))
               :error-fn
               (lambda (err)
                 (funcall callback (list 'error (plist-get err :message))))
               :timeout-fn
               (lambda ()
                 (funcall callback '(error "eglot formatting request timed out"))))))
        ;; Apheleia waits on CALLBACK forever if we signal instead.
        (error (funcall callback err))))

    (setf (alist-get '--eglot apheleia-formatters) #'--apheleia-eglot-format)

    (defun --eglot-setup-formatting ()
      "Format eglot buffers on save via apheleia, or `eglot-format-buffer' if remote.
Apheleia refuses remote buffers under `apheleia-remote-algorithm' `cancel'."
      (when (and (eglot-managed-p) (featurep 'rust-mode))
        (setq-local rust-format-on-save nil))
      (cond
       ((not (and (eglot-managed-p)
                  (eglot-server-capable :documentFormattingProvider)))
        (remove-hook 'before-save-hook #'eglot-format-buffer t)
        (when (eq apheleia-formatter '--eglot)
          (kill-local-variable 'apheleia-formatter)
          ;; Fall back to whatever apheleia would have chosen without eglot.
          (when (and apheleia-mode
                     (run-hook-with-args-until-success 'apheleia-inhibit-functions))
            (apheleia-mode -1))))
       ((file-remote-p (or buffer-file-name default-directory))
        (add-hook 'before-save-hook #'eglot-format-buffer -10 t))
       (t
        (setq-local apheleia-formatter '--eglot)
        ;; `apheleia-inhibit-functions' is only consulted when
        ;; `apheleia-mode' turns on, which precedes eglot connecting.
        (when (and apheleia-global-mode (not apheleia-mode))
          (apheleia-mode-maybe)))))

    (add-hook 'eglot-managed-mode-hook #'--eglot-setup-formatting)

    (defun --eglot-toggle-autoformat-for-buffer ()
      (interactive)
      (cond
       ((not (eglot-managed-p))
        (message "Buffer not managed by eglot"))
       ((memq #'eglot-format-buffer before-save-hook)
        (remove-hook 'before-save-hook #'eglot-format-buffer t)
        (message "Removed eglot-format-buffer"))
       ((file-remote-p (or buffer-file-name default-directory))
        (add-hook 'before-save-hook #'eglot-format-buffer -10 t)
        (message "Added eglot-format-buffer"))
       (t
        ;; `apheleia-inhibit' keeps `--eglot-setup-formatting' from
        ;; re-enabling it on reconnect.
        (setq-local apheleia-inhibit apheleia-mode)
        (apheleia-mode (if apheleia-inhibit -1 1))
        (message "apheleia-mode %s" (if apheleia-mode "enabled" "disabled")))))

    (evil-ex-define-cmd "lformat" #'--eglot-toggle-autoformat-for-buffer))

  (apheleia-global-mode))

;; ghostel

(use-package ghostel
  :ensure (:host github :repo "dakra/ghostel" :branch "main"
           :files (:defaults "etc" "src" "vendor" "build.zig" "build.zig.zon"
                   "symbols.map" "extensions/*/*.el"))
  :custom
  (ghostel-enable-osc52 t)
  (ghostel-status-mode-line-labels 'words)
  (ghostel-tramp-shell-integration nil)
  (ghostel-module-auto-install 'download)
  :config
  (defun --ghostel-exec (name program &rest args)
    "Show buffer NAME, starting PROGRAM with ARGS unless already running."
    (let ((buf (get-buffer-create name)))
      ;; Display first so `ghostel-exec' sizes the pty to the window.
      (switch-to-buffer buf)
      (unless (process-live-p (buffer-local-value 'ghostel--process buf))
        (ghostel-exec buf program args))
      buf))
  (with-eval-after-load 'claude-code
    (setq claude-code-terminal-backend 'ghostel)))

(use-package ghostel-eshell
  :ensure nil
  :after ghostel
  :hook (eshell-load-hook . ghostel-eshell-visual-command-mode))

(use-package ghostel-compile
  :ensure nil
  :after ghostel
  :config
  (with-eval-after-load 'rg
    (add-to-list 'ghostel-compile-global-mode-excluded-modes 'rg-mode))
  ;; Stock `recompile' (evil-collection's `g r') runs in the global
  ;; `compilation-directory', which ghostel never sets buffer-locally.
  (with-eval-after-load 'evil
    (evil-define-key 'normal ghostel-compile-view-mode-map
      (kbd "g r") #'ghostel-recompile))
  (ghostel-compile-global-mode))

(use-package ghostel-shell-command
  :ensure nil
  :after ghostel
  :config
  (ghostel-shell-command-global-mode))

(use-package ghostel-status
  :ensure nil
  :after (ghostel evil)
  :config
  ;; [SLOP] Finalizing a compile switches the buffer to
  ;; `ghostel-compile-view-mode', which wipes its status records
  ;; without running `ghostel-program-status-functions', so the
  ;; indicator kept showing e.g. a finished compile's [error].
  (advice-add 'ghostel-compile--finalize :after
              #'ghostel-status--update-indicator)
  (ghostel-status-indicator-mode)
  ;; [SLOP] Not "s[next]": that also claims `:s' (`evil-ex-substitute').
  (evil-ex-define-cmd "sn[ext]" #'ghostel-status-next))

(use-package ghostel-comint
  :ensure nil
  :after ghostel
  :config
  (ghostel-comint-global-mode))

(use-package ghostel-org
  :ensure nil
  :after (ghostel org))

(use-package evil-ghostel
  :ensure nil
  :after (ghostel evil)
  :hook
  (ghostel-mode-hook . evil-ghostel-mode))

(use-package consult-ghostel
  :ensure nil
  :after (ghostel consult evil)
  :init
  (--evil-define-splits "fss" #'consult-ghostel)
  (--evil-define-splits "fs" "fss")
  :config
  (consult-ghostel-mode))

;; needs libmupdf-dev or similar
;; [SLOP] Author: Claude. GitHub mirror of Codeberg's MonadicSheep/emureader:
;; the corporate firewall only allows github.com.
(use-package emureader
  :ensure (:host github :repo "emacsmirror/emureader"
           :files (:defaults "Makefile" "render")))

(provide 'config-qol)
