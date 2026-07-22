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
  (dired-subtree-use-backgrounds nil)
  :general
  (dired-mode-map
   :states 'normal
    "<TAB>" #'dired-subtree-toggle))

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
  (define-advice flycheck-mode-line-status-text
      (:filter-return (text) --flycheck-mute-modeline-colors)
    "Make the modeline coloring of flycheck warnings/errors less striking."
    (put-text-property 0 (length text) 'face 'default text)
    text))

(use-package flycheck-eglot
  :disabled t
  :if (not (boundp 'flymake-show-diagnostics-at-end-of-line))
  :after (flycheck eglot)
  :config
  (global-flycheck-eglot-mode))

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
  ;; :custom
  ;; (link-hint-action-fallback-commands
  ;;  (list :open
  ;;    (lambda ()
  ;;      (cond
  ;;       ((eq last-command 'link-hint-open-link-at-point) (link-hint-open-link))
  ;;       ((eq last-command 'link-hint-copy-link-at-point) (link-hint-copy-link))))))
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
   "y f" 'link-hint-copy-link)
  :config
  (cl-defun --link-hint-open-link-fallback (&rest _)
    (condition-case nil
        (apply #'link-hint-open-link-at-point)
      (error (link-hint-open-link))))
  (advice-add 'link-hint-open-link-at-point :around
              #'--link-hint-open-link-fallback)
  (cl-defun --link-hint-copy-link-fallback (&rest _)
    (condition-case nil
        (apply #'link-hint-copy-link-at-point)
      (error (link-hint-copy-link))))
  (advice-add 'link-hint-copy-link-at-point :around
              #'--link-hint-copy-link-fallback))

(use-package highlight-indent-guides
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
  :if (not (eq system-type 'windows-nt))
  :after (evil config-evil-helpers)
  :preface
  (setq vterm-always-compile-module t)
  :custom
  (vterm-environment '("INSIDE_EMACS=true"))
  (vterm-max-scrollback 100000 "maximum allowed without editing source file.")
  (vterm-always-compile-module t)
  :config
  ;; helper function to set up bacon
  (defun --launch-terminal-application-in-project (program &optional display-name)
    (interactive)
    (if-let* ((project (project-current))
              (project-root (project-root project))
              (project-name (file-name-nondirectory (directory-file-name project-root)))
              (buffer-name (format "*vterm - %s - %s*" project-name (if display-name display-name program))))
        (cond
         ;; ((not (file-exists-p (expand-file-name "Cargo.toml" project-root)))
         ;;  (message "Project has no Cargo.toml"))
         ((get-buffer buffer-name) (switch-to-buffer buffer-name))
         (t (let ((default-directory project-root))
              (vterm buffer-name)
              (switch-to-buffer buffer-name)
              (vterm-send-string program)
              (vterm-send-return))))
      (message "Not inside a project")))
  (when (executable-find "bacon")
    (--evil-define-splits "bacon" #'(lambda ()
                                      (interactive)
                                      (--launch-terminal-application-in-project "bacon"))))
  (when (executable-find "aider")
    (--evil-define-splits "aider" #'(lambda ()
                                      (interactive)
                                      (--launch-terminal-application-in-project "aider"))))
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
  (with-eval-after-load 'undo-tree
    (add-to-list 'undo-tree-incompatible-major-modes 'vterm-mode))
  (--evil-define-splits "term" #'vterm))

(use-package multi-vterm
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

(use-package gptel
  :after (general evil config-evil-helpers)
  :custom
  ;; prompts are under `gptel-directives'
  ;; (gptel-model "gpt-4-1106-preview")
  (gptel-display-buffer-action '(display-buffer-same-window))
  (gptel-confirm-tool-calls t)
  (gptel-prompt-prefix-alist
   '((markdown-mode . "# ") (org-mode . "* ") (text-mode . "# ")))
  (gptel-use-context 'user)
  :general
  (gptel-mode-map
   :keymaps 'gptel-mode-map
    "C-c C-c" #'(lambda () (interactive)
                  (goto-char (point-max))
                  (gptel-send)))
  ;; (gptel-mode-map
  ;;  :states 'insert
  ;;  "C-RET" #'gptel-send)
  (gptel-mode-map
   :states 'normal
    "q" #'quit-window)
  :hook
  (gptel-mode-hook . visual-line-mode)
  ;; (gptel-mode-hook . (lambda ()
  ;;                      (require 'visual-fill-column)
  ;;                      (visual-line-fill-column-mode 1)))
  :init
  (--evil-define-splits "us" 'gptel)
  (--evil-define-splits "uu" #'gptel-menu) ;; trial
  (evil-ex-define-cmd "ud" #'gptel-context-remove-all)
  (evil-ex-define-cmd "ua" #'gptel-add)
  (evil-ex-define-cmd "uf" #'gptel-add-file)
  :config
  (setq gptel-expert-commands t)
  (defun --update-gptel-position (start end)
    (goto-char start)
    (forward-line -2)
    (recenter 0)
    (end-of-line))
  (add-to-list 'gptel-post-response-functions #'--update-gptel-position))

  ;; :config
  ;; (define-advice gptel (:filter-args (args) --lint-dynamic-buffer-name)
  ;;   "Refer to `gptel' for argument list."
  ;;   (require 's)
  ;;   (pcase-let ((`(,name ,a ,b ,c) args))
  ;;     (unless (s-contains-p (format "<")))
  ;;     (setq name (format "*<%s>%s*" gptel-model name))
  ;;     (list name a b c))))

(use-package gptel-autocomplete
  :ensure (:host github :repo "JDNdeveloper/gptel-autocomplete" :branch "main")
  :after gptel
  :commands (gptel-complete
             gptel-accept-completion))

(use-package gptel-watch
  :after gptel
  :ensure (:host github :repo "ISouthRain/gptel-watch" :branch "master")
  :custom
  (gptel-watch-trigger-patterns '("use llm" "use ai"))
  :config
  (gptel-watch-global-mode))

(use-package gptel-context
  :ensure nil
  :no-require t
  :after (gptel config-theme)
  :defer t
  :custom-face
  (gptel-context-deletion-face
   ((default . (:foreground unspecified
                :underline unspecified))))
  (gptel-context-highlight-face
   ((default . (:foreground unspecified
                :underline unspecified)))))

(use-package gptel-rewrite
  :ensure nil
  :no-require t
  :after (gptel config-theme evil)
  :defer t
  :commands gptel-rewrite
  :init
  (evil-ex-define-cmd "ur" #'gptel-rewrite)
  :custom-face
  (gptel-rewrite-highlight-face
   ((default . (:foreground ,sol-yellow))
    (((type nil)) . (:foreground ,sol-termcol-yellow)))))

(use-package gptel-quick
  :after (evil gptel)
  :ensure (:host github :repo "karthink/gptel-quick" :branch "master")
  :custom
  (gptel-quick-display nil)
  (gptel-quick-word-count 23)
  :commands gptel-quick
  :init
  (evil-ex-define-cmd "uq" #'gptel-quick))

(use-package aidermacs
  :ensure (:host github :repo "MatthewZMD/aidermacs" :branch "main")
  :commands (aidermacs-transient-menu aidermacs-run)
  :after config-evil
  :custom
  (aidermacs-program "aider") ;; default seems to be `aider-ce'?
  (aidermacs-default-chat-mode 'ask)
  :init
  (evil-ex-define-cmd "ui" #'aidermacs-transient-menu))
  ;; (evil-ex-define-cmd "aider" #'aidermacs-transient-menu))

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
      (evil-insert-state)))
  (--evil-define-splits "term" #'(lambda () (interactive)
                                   (if (project-current)
                                       (eat-project)
                                     (eat))))
  (--evil-define-splits "nterm" #'(lambda () (interactive)
                                    (if (project-current)
                                        (eat-project t)
                                      (eat nil t)))))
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
  :after evil
  :ensure (:host github :repo "rougier/buffer-box" :branch "master")
  :commands buffer-box
  :custom-face
  (buffer-box-face-active
   ((default . (:foreground unspecified
                :background unspecified
                :inherit sol-foreground))))
  (buffer-box-face-inactive
   ((default . (:foreground unspecified
                :background unspecified
                :inherit sol-superlight-foreground))))
  :init
  (evil-ex-define-cmd "bbox" #'buffer-box))
  ;; :hook
  ;; (vterm-mode-hook . buffer-box-on)
  ;; ;; (compilation-mode-hook . buffer-box-on)
  ;; (sql-interactive-mode-hook . buffer-box-on)
  ;; (gptel-mode-hook . buffer-box-on))
  ;; ;; (with-editor-mode-hook . buffer-box-on))
  ;; ;; (comint-mode-hook . buffer-box-on))

(use-package idle-highlight-mode
  :ensure t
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

(use-package claude-code
  :if (executable-find "claude")
  :after config-evil-helpers
  :ensure (:host github :repo "stevemolitor/claude-code.el" :branch "main")
  :custom
  (claude-code-terminal-backend 'eat)
  ;; (claude-code-terminal-backend 'vterm) ;; claude buffers can get verrrrry big
  (claude-code-toggle-auto-select nil)
  (claude-code-optimize-window-resize nil)
  (claude-code-display-window-fn
   ;; note this expects something `windowp' to be returned
   #'(lambda (buffer) (get-buffer-window
                       (switch-to-buffer buffer '((display-buffer-same-window))))))
  :init
  (defcustom claude-code-send-display-buffer nil
    "When non-nil, display the Claude buffer after sending commands."
    :type 'boolean
    :group 'claude-code)

  (define-advice claude-code-switch-to-buffer (:override (&optional arg) --replace-pop-to-buffer)
    "`claude-code-switch-to-buffer' hardcodes `pop-to-buffer', which we very much do not want."
    (interactive "P")
    (if arg
        ;; With prefix arg, show all Claude instances
        (claude-code--switch-to-all-instances-helper)
      ;; Without prefix arg, use normal behavior
      (if-let ((claude-code-buffer (claude-code--get-or-prompt-for-buffer)))
          (funcall claude-code-display-window-fn claude-code-buffer)
        (claude-code--show-not-running-message))))

  (define-advice claude-code--do-send-command (:around (orig-fn cmd) suppress-display)
    "Suppress `display-buffer' unless `claude-code-send-display-buffer' is non-nil."
    (if claude-code-send-display-buffer
        (funcall orig-fn cmd)
      (cl-letf (((symbol-function 'display-buffer) #'ignore))
        (funcall orig-fn cmd))))

  (define-advice claude-code--do-send-command (:before (cmd) auto-start)
    "Auto-start a Claude Code session if none exists for the current project."
    (unless (claude-code--get-or-prompt-for-buffer)
      (save-window-excursion
        (claude-code))
      (sit-for 2)))

  (evil-define-command --claude-code-send-command (prompt)
    "Send PROMPT to Claude with file/line context always appended.
If PROMPT is omitted, read it from the minibuffer."
    (interactive "<a>")
    (let* ((cmd (if (and prompt (not (string-empty-p prompt)))
                    prompt
                  (read-string "Claude command: " nil 'claude-code-command-history)))
           ;; TODO: if this isn't backed by a file then we need to
           ;; actually paste the region
           (file-ref (if (use-region-p)
                         (claude-code--format-file-reference
                          nil
                          (line-number-at-pos (region-beginning) t)
                          (line-number-at-pos (region-end) t))
                       (claude-code--format-file-reference)))
           (text (if file-ref (format "%s\n%s" cmd file-ref) cmd)))
      (claude-code--do-send-command text)))

  (evil-ex-define-cmd "c1"       #'claude-code-send-1)
  (evil-ex-define-cmd "c2"       #'claude-code-send-2)
  (evil-ex-define-cmd "c3"       #'claude-code-send-3)
  (evil-ex-define-cmd "ccc"      #'claude-code-send-command)
  (evil-ex-define-cmd "cc"       #'--claude-code-send-command)
  (evil-ex-define-cmd "cq"       #'claude-code-fix-error-at-point)
  (evil-ex-define-cmd "claude"   #'claude-code-transient)
  (evil-ex-define-cmd "cl"       #'(lambda () (interactive) (claude-code--do-send-command "/clear")))
  (evil-ex-define-cmd "ccr"      #'(lambda () (interactive)
                                     (let* ((has-region (use-region-p))
                                            (beg (if has-region (region-beginning) (line-beginning-position)))
                                            (end (if has-region (region-end) (line-end-position)))
                                            (file (buffer-file-name))
                                            (prompt (read-string "Instructions for Claude: "))
                                            (ref (if file
                                                     (format "@%s:%d-%d"
                                                             file
                                                             (line-number-at-pos beg)
                                                             (line-number-at-pos end))
                                                   (buffer-substring-no-properties beg end)))
                                            (text (format "%s\n\n%s" prompt ref)))
                                       (claude-code--do-send-command text))))
  (evil-ex-define-cmd "ce"       #'claude-code-send-escape)
  (evil-ex-define-cmd "clt"      #'claude-code-toggle)
  (--evil-define-splits "clc"    #'--claude-code)
  (--evil-define-splits "clb"    #'--claude-code)
  (--evil-define-splits "cb"     "clb")
  (evil-ex-define-cmd "ct"       #'claude-code-toggle)

  (defun --claude-code ()
    "Spins up a claude code instance if there isn't one associated
with the project. Switch to it otherwise. Delete the window if
already on a claude code buffer."
    (interactive)
    (let* ((dir (or (when (project-current)
                      (project-root (project-current)))
                    default-directory))
           (buffers
            (->> (buffer-list)
                 (seq-filter
                  #'(lambda (buf)
                      (and (claude-code--buffer-p buf)
                           (file-in-directory-p
                            (buffer-local-value 'default-directory buf)
                            dir)))))))
      (if buffers
          (claude-code-switch-to-buffer)
        (claude-code))))

  :config
  ;; Override the global `(eat-term-scrollback-size nil)' (unlimited)
  ;; just for claude-code buffers. Unlimited scrollback in eat can lag
  ;; 500k is the README's recommended ceiling.
  (add-hook 'claude-code-start-hook
            (lambda ()
              (when (eq claude-code-terminal-backend 'eat)
                (setq-local eat-term-scrollback-size 500000)))))

(use-package monet
  :disabled t
  :ensure (:host github :repo "stevemolitor/monet" :branch "main")
  :after claude-code
  :custom
  (monet-diff-tool nil) ;; disable diffing; the random popups are very annoying
  ;; (monet-diff-tool #'monet-ediff-tool)
  ;; (monet-diff-cleanup-tool #'monet-ediff-cleanup-tool)
  :hook
  (claude-code-process-environment-functions . monet-start-server-function)
  :config
  (defun --monet-cleanup-session-for-buffer ()
    "Stop monet sessions whose originating buffer is being killed."
    (let ((dying (current-buffer)))
      (maphash
       (lambda (key session)
         (when (eq (monet--session-originating-buffer session) dying)
           (monet-stop-server key)))
       monet--sessions)))
  (add-hook 'claude-code-start-hook
            (lambda ()
              (add-hook 'kill-buffer-hook
                        #'--monet-cleanup-session-for-buffer nil t))))

;; (use-package claude-code-ide
;;   :if (executable-find "claude")
;;   :after (evil eat)
;;   :ensure (:host github :repo "manzaltu/claude-code-ide.el" :branch "main")
;;   :custom
;;   (claude-code-ide-terminal-backend 'eat)
;;   :init
;;   (evil-ex-define-cmd "cl[aude]" #'claude-code-ide-menu)
;;   (evil-ex-define-cmd "cc" #'claude-code-ide-send-prompt)
;;   (evil-ex-define-cmd "ce" #'claude-code-ide-send-escape)
;;   :config
;;   (claude-code-ide-emacs-tools-setup))

(use-package buffer-terminator
  :ensure (:host github :repo "jamescherti/buffer-terminator.el" :branch "main")
  :config
  (buffer-terminator-mode))

(use-package flamegraph
  :ensure (:host github :repo "dgutov/emacs-flamegraph" :branch "main")
  :commands
  (flamegraph-profiler-report flamegraph-find-profile))

(use-package hyperbole
  :ensure (:host github :repo "rswgnu/hyperbole" :branch "master")
  :config
  (hyperbole-mode))

(use-package hywiki
  :after hyperbole
  :ensure nil
  :config
  (hywiki-mode))

(provide 'config-qol)
