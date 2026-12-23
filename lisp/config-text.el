;; -*- lexical-binding: nil; -*-

;;; config-text.el --- Text related packages

;; Loaded at runtime inside `with-eval-after-load' blocks below.
(declare-function evil-ex-define-cmd "evil-ex")

(use-package smartparens
  :ensure (:host github :repo "Fuco1/smartparens")
  :disabled t
  :demand t
  :blackout t
  :after config-theme
  :hook
  ;; TODO: make this not just hooked on prog-mode
  (prog-mode-hook . (lambda () (interactive)
                      (require 'smartparens-config) ;; load some default configurations
                      (require 'smartparens)
                      (smartparens-mode)))
  :custom-face
  (sp-pair-overlay-face ((default (:background unspecified
                                   :underline nil))))
  :general
  (:states 'normal
   :prefix my-default-evil-leader-key
   "," 'smartparens-mode)
  :custom
  (sp-cancel-autoskip-on-backward-movement
   nil
   "We want to maintain the chomp-like behavior of electric-pair")
  (sp-autoskip-closing-pair
   'always
   "Maintain chomp-like behavior of electric-pair")
  :config
  (smartparens-global-mode)
  (cl-defun --double-newline-and-indent-braces (_opening_delimiter
                                                _action
                                                _context)
    "adds that cool vim indent thing we always wanted, Refer to WHEN
      segment of `sp-pair' documentation on what each parameter does"
    (newline)
    (indent-according-to-mode)
    (previous-line)
    (indent-according-to-mode))
  (sp-local-pair 'prog-mode "{" nil :post-handlers '((--double-newline-and-indent-braces "RET")))
  (sp-local-pair 'prog-mode "[" nil :post-handlers '((--double-newline-and-indent-braces "RET")))
  (sp-local-pair 'prog-mode "(" nil :post-handlers '((--double-newline-and-indent-braces "RET"))))

(use-package aggressive-fill-paragraph
  :ensure (:host github :repo "davidshepherd7/aggressive-fill-paragraph-mode")
  :commands (aggressive-fill-paragraph-mode)
  :hook (org-mode-hook . aggressive-fill-paragraph-mode)
  :general
  (:states 'normal
   :prefix my-default-evil-leader-key
   "g w" 'aggressive-fill-paragraph-mode))

(use-package visual-fill-column
  :after general
  :ensure
  (:host github :repo "emacsmirror/visual-fill-column" :branch "master"))

(use-package aggressive-indent
  :ensure (:host github :repo "malabarba/aggressive-indent-mode")
  :commands (aggressive-indent-mode)
  :custom
  (aggressive-indent-comments-too t)
  :general
  (:states 'normal
   :prefix my-default-evil-leader-key
   "=" 'aggressive-indent-mode))

(use-package yasnippet
  :disabled t
  :ensure (:host github :repo "joaotavora/yasnippet")
  :commands (yas-minor-mode
             yas-expand-snippet)
  :hook
  ((prog-mode-hook . yas-minor-mode)
   (org-mode-hook . yas-minor-mode))
  :general
  (yas-keymap
   "C-j" 'yas-next-field-or-maybe-expand
   "C-k" 'yas-prev-field)
  (:states '(normal visual)
   :prefix my-default-evil-leader-key
   "s s" 'yas-insert-snippet
   "s n" 'yas-new-snippet
   "s f" 'yas-visit-snippet-file)
  (snippet-mode-map
   [remap evil-save-and-close]          'yas-load-snippet-buffer-and-close
   [remap evil-save-modified-and-close] 'yas-load-snippet-buffer-and-close
   [remap evil-quit]                    'kill-this-buffer)
  :custom
  (yas-snippet-dirs (list (file-name-as-directory
                           (locate-user-emacs-file "snippets"))))
  (yas-indent-line 'auto)
  (yas-also-auto-indent-first-line t)
  :config
  (with-eval-after-load 'blackout
    (blackout--handle-minor-mode 'yas-minor-mode))
  (defun yas-with-comment (str)
    ;; TODO: note that this is a hack; the proper way should be
    ;; something as written in the comment box. That said, the
    ;; "proper" way is also not working.

    ;; (with-temp-buffer
    ;;   (format "%s" str)
    ;; this might explain why this function seems to bug out sometimes.
    ;;   (comment-normalize-vars)
    ;;   (comment-region (point-min) (point-max))
    ;;   (buffer-string)))
    (let ((comment-start (cond ((eq major-mode 'emacs-lisp-mode) ";; ")
                               ((eq major-mode 'terraform-mode) "# ")
                               (t comment-start))))
      ;; if we are already within a comment then skip comment char
      ;; insertion.
      (if (save-excursion (comment-beginning))
          (format "%s" str)
        (format "%s%s%s" comment-start str comment-end))))
  (yas-global-mode))

(use-package yasnippet-capf
  :disabled t
  :after (cape yasnippet)
  :custom
  (yasnippet-capf-lookup-by 'name)
  :config
  (add-to-list 'completion-at-point-functions #'yasnippet-capf))

(use-package auto-yasnippet
  :disabled t
  :ensure (:host github :repo "abo-abo/auto-yasnippet")
  :blackout t
  :after yasnippet
  :commands (aya-create
             aya-expand)
  :custom
  (aya-case-fold t "smartcasing"))

;; template syntax
;; https://github.com/minad/tempel?tab=readme-ov-file#template-syntax
(use-package tempel
  :ensure (:host github :repo "minad/tempel")
  :after config-theme
  :custom-face
  (tempel-field ((default . (:inherit sol-foreground
                             :foreground ,sol-violet
                             :background unspecified))))
  (tempel-form ((default . (:inherit sol-foreground
                            :foreground ,sol-orange
                            :background unspecified))))
  (tempel-default ((default . (:inherit sol-light-foreground
                               :box t
                               :foreground unspecified
                               :background unspecified))))
  :general
  (tempel-map
   ;; "TAB"       #'--tempel-maybe-expand-or-jump
   "<backtab>" #'tempel-previous
   "M-SPC"     #'tempel-kill
   "M-l"       #'tempel-next
   "M-j"       #'tempel-next
   "M-h"       #'tempel-previous
   "M-k"       #'tempel-previous
   "M-q"       #'tempel-abort)
  (markdown-mode-map
   :states 'insert
   "TAB" #'--tempel-markdown-tab)
  (markdown-ts-mode-map
   :states 'insert
   "TAB" #'--tempel-markdown-tab)
  ;; :config
  ;; (global-tempel-abbrev-mode)
  :init
  ;; turn it into a list so we can define local configs
  (setq tempel-path (list (locate-user-emacs-file "templates.eld")))
  ;; `cursor' face on a 1px space renders as a full block on TTY.
  (defface --tempel-mark
    `((((type tty)) (:foreground ,sol-violet :inherit sol-superstrong-foreground))
      (t :inherit cursor))
    "Face for `tempel-mark'.")
  (setq tempel-mark
        (propertize "%" 'display '(when (display-graphic-p) . (space :width (1)))
                    'face '--tempel-mark))
  ;; Setup completion at point
  (cl-defun --tempel-setup-capf ()
    ;; Add the Tempel Capf to `completion-at-point-functions'.
    ;; `tempel-expand' only triggers on exact matches. Alternatively use
    ;; `tempel-complete' if you want to see all matches, but then you
    ;; should also configure `tempel-trigger-prefix', such that Tempel
    ;; does not trigger too often when you don't expect it. NOTE: We add
    ;; `tempel-expand' *before* the main programming mode Capf, such
    ;; that it will be tried first.
    (setq-local completion-at-point-functions
                (cons #'tempel-expand
                      completion-at-point-functions)))

  (cl-defun --tempel-maybe-expand-or-jump ()
    (interactive)
    (if-let ((templates (tempel--templates))
             (bounds (tempel--prefix-bounds))
             (name (buffer-substring-no-properties
                    (car bounds) (cdr bounds)))
             (sym (intern-soft name))
             (template (assq sym templates)))
        (tempel-expand template)
      (tempel-next 1)))

  (cl-defun --tempel-markdown-tab ()
    "Expand tempel template or fall back to `markdown-cycle'."
    (interactive)
    (if-let ((templates (tempel--templates))
             (bounds (tempel--prefix-bounds templates))
             (name (buffer-substring-no-properties
                    (car bounds) (cdr bounds)))
             (sym (intern-soft name))
             (template (assq sym templates)))
        (tempel-expand template)
      (if tempel--active
          (tempel-next 1)
        (markdown-cycle))))

  (cl-defun --tempel-maybe-comment ()
    (unless (save-excursion (comment-beginning))
      (cond ((derived-mode-p 'emacs-lisp-mode) ";; ")
            ((derived-mode-p 'terraform-mode) "# ")
            (t comment-start))))
  :config
  ;; Upstream clamps the search to `point-max', but `overlays-in' only
  ;; counts an empty overlay at END when END is the end of the whole
  ;; buffer. A `q' field at the end of a narrowed region was therefore
  ;; never found, so the template never finished.
  (cl-defun --tempel-find-overlay-widened (fn &rest args)
    (save-restriction
      (widen)
      (apply fn args)))
  (advice-add 'tempel--find-overlay :around #'--tempel-find-overlay-widened)
  :hook
  (conf-mode-hook . --tempel-setup-capf)
  (prog-mode-hook . --tempel-setup-capf)
  (text-mode-hook . --tempel-setup-capf)
  (eglot-managed-mode-hook . --tempel-setup-capf))

;; For M1 machines, we have to clone
;; https://github.com/eraserhd/parinfer-rust.git, build the =.dylib=, and
;; rename the extension to =.so=:
;;
;; ```
;; cargo build --release --features emacs
;; cp target/release/libparinfer_rust.dylib ~/.emacs.d/parinfer-rust/parinfer-rust-darwin.so
;; ```
;;
;; Note that dired filters might/will hide files with the `.so' extension so
;; you're going to have to check that that isn't happening.
;;
;; parinfer-rust-mode requires track-changes 1.1
(use-package parinfer-rust-mode
  :blackout t
  :commands parinfer-rust-mode
  :general
  (:states 'motion
   "g p" 'parinfer-rust-toggle-paren-mode)
  :custom
  (parinfer-rust-troublesome-modes nil)
  (parinfer-rust-auto-download t)
  (parinfer-rust-dim-parens nil)
  :hook
  (emacs-lisp-mode-hook . parinfer-rust-mode)
  (racket-mode-hook . parinfer-rust-mode)
  (clojure-mode-hook . parinfer-rust-mode)
  (hy-mode-hook . parinfer-rust-mode))

(use-package prism
  :disabled t ;; see if I can live without this for a bit
  :ensure (:host github :repo "alphapapa/prism.el")
  :commands (prism-mode
             prism-whitespace-mode)
  :hook
  ((racket-mode-hook . prism-mode)
   (clojure-mode-hook . prism-mode)
   (json-mode-hook . prism-mode)
   (emacs-lisp-mode-hook . prism-mode)
   (hy-mode-hook . prism-mode))
  :preface
  (use-package anaphora
    :ensure (:host github :repo "rolandwalker/anaphora")))

(use-package breadcrumb
  :ensure (:host github :repo "joaotavora/breadcrumb")
  :custom-face
  (breadcrumb-imenu-leaf-face
   ((default . (:inherit breadcrumb-imenu-crumbs-face))))
  :config
  (breadcrumb-mode)
  (define-advice breadcrumb--header-line (:filter-return (line) --add-spaces)
    (concat "  " line))
  (with-eval-after-load 'so-long
    (add-hook 'so-long-mode-hook #'(lambda ()
                                     (breadcrumb-local-mode -1)))))

(use-package wgrep
  :ensure (:host github :repo "mhayashi1120/Emacs-wgrep")
  :after config-theme
  :commands (wgrep-change-to-wgrep-mode)
  :custom (wgrep-auto-save-buffer t)
  :custom-face
  (wgrep-face
   ((default . (:foreground ,sol-green
                :background unspecified))))
  (wgrep-file-face
   ((default . (:foreground unspecified
                :background unspecified
                :inherit wgrep-face))))
  (wgrep-done-face
   ((default . (:foreground ,sol-blue))))
  (wgrep-reject-face
   ((default . (:foreground ,sol-red))))
  (wgrep-delete-face
   ((default . (:inherit wgrep-face
                :foreground unspecified
                :background unspecified
                :strike-through t)))))

(use-package rg
  :if (executable-find "rg")
  :ensure (:host github :repo "dajva/rg.el")
  :commands rg-menu
  :after (evil general config-evil-helpers consult)
  :custom
  (rg-ignore-case 'smart)
  (rg-keymap-prefix "")
  (rg-default-alias-fallback "everything")
  (rg-buffer-name #'(lambda () (format "*rg<%s>*" (buffer-name))))
  :general
  (rg-mode-map
   :states '(motion normal)
   "gg" 'evil-goto-first-line)
  (rg-mode-map
   :states 'normal
   "M-j" "C-j"
   "M-k" "C-k")
  (grep-mode-map
   :states '(motion normal)
   "n" 'evil-ex-search-next
   "N" 'evil-ex-search-previous)
  (:states '(normal motion visual)
   "C-+" 'rg-menu)
  :init
  (evil-ex-define-cmd "rg" #'rg-menu)
  (--evil-define-splits "rr" #'(lambda ()
                                 (interactive)
                                 (if (file-remote-p default-directory)
                                     (command-execute #'grep)
                                   (consult-ripgrep))))
  (--evil-define-splits "rl"
                        ;; we can't do regions because ex-commands
                        ;; always widen to the line
                        #'(lambda () (interactive)
                            (require 'thingatpt)
                            (consult-ripgrep nil
                                             (thing-at-point 'symbol))))
  ;; (evil-ex-define-cmd "rf" #'(lambda () (interactive)
  ;;                              (require 'rg)
  ;;                              (--rg-search-file)))
  (--evil-define-splits "rd" #'(lambda () (interactive)
                                 (require 'rg)
                                 (--rg-search-dir (read-string "Regex: "))))
  (--evil-define-splits "rf" #'(lambda () (interactive)
                                 (require 'rg)
                                 (--rg-search-file (read-string "Regex: "))))
  ;; (evil-ex-define-cmd "prg" 'rg-project)
  :config
  (rg-enable-menu)
  ;; (transient-remove-suffix 'rg-menu "d")
  (transient-remove-suffix 'rg-menu "c")
  ;; (transient-remove-suffix 'rg-menu "f")

  ;; Note that this is not a true 1-file search. It's all the files with the
  ;; same name within the directory
  ;; https://github.com/dajva/rg.el/issues/91
  (rg-define-search --rg-search-file
                    :files (funcall #'(lambda () (file-name-nondirectory (buffer-file-name))))
                    :dir current
                    :query ask
                    :menu ("Search" "f" "File"))
  (rg-define-search --rg-search-dir
                    :files "everything"
                    :dir current
                    :query ask
                    ;; :query (funcall #'--thing-at-point-or-region-or-user-input)
                    :menu ("Search" "d" "Directory"))
  (with-eval-after-load 'hl-todo
    (rg-define-search search-hl-todo-keywords
                      "Uses the everything filter for project searches"
                      :query (-> (mapcar 'car hl-todo-keyword-faces)
                                 (string-join "|"))
                      :format regexp
                      :files "everything" ;; make this "all" maybe?
                      :dir project
                      :menu ("Custom" "hl" "`hl-todo' Keywords"))
    (evil-ex-define-cmd "hl-todo" 'search-hl-todo-keywords)))

(use-package treesit
  :if (and (fboundp 'treesit-available-p)
           (treesit-available-p)
           (not (eq system-type 'windows-nt)))
  :ensure nil
  :custom
  (treesit-font-lock-level 4))

;; `]f' / `[f' motions and `af' / `if' text objects are now defined in
;; `config-evil.el' using built-in `treesit-defun-at-point' and
;; `beginning-of-defun', avoiding a query-syntax bug in the bundled
;; rust query that trips Emacs' `treesit-query-capture'.  The package
;; itself is kept around in case we want other text objects (class,
;; parameter, etc.) where the bundled queries do work.
(use-package evil-textobj-tree-sitter
  :ensure (:host github
           :repo "meain/evil-textobj-tree-sitter"
           :files (:defaults "queries" "treesit-queries"))
  :after (evil general (:or treesit tree-sitter)))

(use-package treesit-auto
  :disabled t
  :after treesit
  :custom
  (treesit-auto-install nil)
  :config
  (global-treesit-auto-mode))

(use-package treesit-fold
  :after treesit
  :ensure (:host github :repo "emacs-tree-sitter/treesit-fold" :branch "master")
  :after config-theme
  :custom-face
  (treesit-fold-replacement-face
   ((default . (:inherit sol-superlight-background
                :box unspecified
                :foreground unspecified))))
  (treesit-fold-replacement-mouse-face
   ((default . (:inherit sol-superlight-background
                :box unspecified
                :foreground unspecified))))
  :general
  (:states 'normal
   "za" #'treesit-fold-toggle
   "zc" #'treesit-fold-close
   "zC" #'treesit-fold-close-recursively
   "zo" #'treesit-fold-open
   "zO" #'treesit-fold-open-recursively
   "zm" #'treesit-fold-close-all
   "zr" #'treesit-fold-open-all)
  :config
  (global-treesit-fold-mode))

;; [SLOP] Author: Claude. `when' rather than `:if': Elpaca installs
;; regardless of `:if', and an installed elisp-tree-sitter gets loaded by
;; `evil-textobj-tree-sitter', whose tsc then downloads its module from
;; GitHub release assets (blocked here).
(when (eq system-type 'windows-nt)
  (use-package tree-sitter
    :blackout t
    :commands (tree-sitter-hl-mode tree-sitter-mode)
    :hook ((tree-sitter-after-on-hook . tree-sitter-hl-mode))
    :after config-theme
    :custom-face
    (tree-sitter-hl-face:function.call
     ((default (:inherit font-lock-function-name-face))))
    :config
    (global-tree-sitter-mode))

  (use-package tree-sitter-langs
    :after tree-sitter))

;; dice rolling and the like
(use-package decide)

;; Zebra patterns for buffer
(use-package stripe-buffer
  :commands stripe-buffer-mode
  :after config-theme
  :custom-face
  (stripe-highlight
   ((default . (:extend t
                :background unspecified
                :inherit sol-superlight-background)))))

(use-package dogears
  :disabled t ;; we don't use this.
  :after (evil-ex)
  :commands (dogears-list dogears-remember dogears-go)
  :custom
  (dogears-idle 10)
  (dogears-position-delta 500)
  (dogears-ellipsis "...")
  :general
  (dogears-list-mode-map
   :states 'normal
   "RET" 'dogears-list-go
   "o" 'tabulated-list-sort
   "d d" 'dogears-list-delete
   "M-l" 'tabulated-list-next-column
   "M-h" 'tabulated-list-previous-column)
  :init
  (evil-ex-define-cmd "da" 'dogears-list)
  (evil-ex-define-cmd "dr" 'dogears-remember)
  (evil-ex-define-cmd "dd" #'(lambda () (interactive)
                               (let ((prefix-arg 1))
                                 (command-execute #'dogears-go))))
  (evil-ex-define-cmd "dn" 'dogears-forward)
  (evil-ex-define-cmd "dp" 'dogears-back)
  ;; note that ":di" is bound to "display", which is an alias for "registers"
  ;; which displays current register contents.
  :config
  (dogears-mode)
  (add-to-list 'dogears-hooks 'xref-after-jump-hook)
  (add-to-list 'dogears-hooks 'bookmark-after-jump-hook)
  (with-eval-after-load 'elpaca
    (add-to-list 'dogears-ignore-modes 'elpaca-log-mode))
  (with-eval-after-load 'git-commit
    (add-to-list 'dogears-ignore-modes 'git-commit-mode))
  (with-eval-after-load 'magit-status
    (add-to-list 'dogears-ignore-modes 'magit-status-mode)))

(use-package focus
  :commands focus-mode
  :after (evil-ex config-theme)
  :init
  (evil-ex-define-cmd "focus" 'focus-mode)
  ;; (evil-ex-define-cmd "fou" 'focus-unpin)
  ;; (evil-ex-define-cmd "fop" 'focus-pin)
  ;; (with-eval-after-load 'embark
  ;;   (with-eval-after-load 'general
  ;;     (general-define-key
  ;;      :keymaps 'embark-defun-map
  ;;       "f f" 'focus-mode
  ;;       "f u" 'focus-unpin
  ;;       "f p" 'focus-pin)))
  :custom-face
  (focus-unfocused
   ((default . (:inherit sol-superlight-foreground)))))

(use-package avy
  :after config-theme
  :custom
  (avy-timeout-seconds 0.5)
  :custom-face
  (avy-background-face
   ((default . (:foreground unspecified
                :inherit match))))
  (avy-goto-char-timer-face
   ((default . (:inherit avy-background-face))))
  (avy-lead-face
   ((default . (:foreground unspecified
                :background unspecified
                :inherit (highlight avy-background-face)))))
  (avy-lead-face-0
   ((default . (:foreground unspecified
                :background unspecified
                :inherit (highlight avy-background-face)))))
  (avy-lead-face-1
   ((default . (:foreground unspecified
                :background unspecified
                :inherit (highlight avy-background-face)))))
  (avy-lead-face-2
   ((default . (:foreground unspecified
                :background unspecified
                :inherit (highlight avy-background-face))))))

(use-package ace-window
  :after (evil avy general config-theme)
  :custom
  (aw-keys '(?a ?s ?d ?f ?g ?h ?j ?k ?l))
  :general
  (evil-window-map
   "SPC" #'ace-swap-window
   "/"   #'ace-select-window)
  :custom-face
  (aw-background-face
   ((default . (:inherit sol-superlight-foreground))))
  (aw-leading-char-face
   ((default . (:bold t
                :foreground ,sol-red)))))

(use-package code-cells
  :ensure (:host github :repo "astoff/code-cells.el" :branch "master"))

(use-package kirigami
  :ensure (:host github :repo "jamescherti/kirigami.el" :branch "main")
  :after evil
  :general
  (:states 'normal
   "zo" #'kirigami-open-fold
   "zO" #'kirigami-open-fold-rec
   "zc" #'kirigami-close-fold
   "za" #'kirigami-toggle-fold
   "zr" #'kirigami-open-folds
   "zm" #'kirigami-close-folds)
  :config
  (kirigami-global-mode))

(use-package jinx
  :after (config-theme evil)
  :ensure (:host github :repo "minad/jinx")
  :demand t
  :custom-face
  (jinx-misspelled
   ((default . (:underline t))))
  :general
  ("M-$" 'jinx-correct
   ;; [ s
   [remap evil-prev-flyspell-error] #'jinx-previous
   ;; ] s
   [remap evil-next-flyspell-error] #'jinx-next
   ;; z=
   [remap ispell-word] #'jinx-correct)
  (:states 'normal
   "zg" #'my-jinx-good-word
   "zw" #'my-jinx-wrong-word
   "zG" #'my-jinx-good-session-word
   "zuG" #'my-jinx-undo-session-word)
  :init
  (evil-ex-define-cmd "spell" #'jinx-correct)
  :config
  (global-jinx-mode)
  ;; Vim's `zg' family.  Enchant has no neutral remove (its remove also
  ;; excludes) and jinx has no session exclude, so `zug', `zuw', `zW' and
  ;; `zuW' are left out.  Relies on jinx internals (`jinx--save-*'), so
  ;; recheck after jinx updates.
  (defun my-jinx-save-word (save action &optional count)
    "Call jinx save function SAVE with ACTION on the word at point.
COUNT selects the dictionary in `jinx--dicts', as with Vim's `zg'."
    (let* ((bounds (or (jinx--bounds-of-word) (user-error "No word at point")))
           (word (buffer-substring-no-properties (car bounds) (cdr bounds))))
      ;; Each leading key char selects the next dictionary.
      (funcall save action ?@ (concat (make-string (1- (or count 1)) ?@) word))
      ;; `jinx--recheck-overlays' only clears overlays; refontify so that
      ;; newly wrong words get highlighted too.
      (jinx--cleanup)))
  (defun my-jinx-good-word (count)
    "Add the word at point to the COUNTth personal dictionary, like Vim's `zg'."
    (interactive "p")
    (my-jinx-save-word #'jinx--save-personal 'add count))
  (defun my-jinx-wrong-word (count)
    "Exclude the word at point via the COUNTth personal dictionary, like Vim's `zw'."
    (interactive "p")
    (my-jinx-save-word #'jinx--save-personal 'remove count))
  (defun my-jinx-good-session-word ()
    "Accept the word at point in this buffer, like Vim's `zG'."
    (interactive)
    (my-jinx-save-word #'jinx--save-session 'add))
  (defun my-jinx-undo-session-word ()
    "Undo `my-jinx-good-session-word' in this buffer, like Vim's `zuG'."
    (interactive)
    (my-jinx-save-word #'jinx--save-session 'remove))
  (with-eval-after-load 'embark
    (general-define-key
     :keymaps 'embark-identifier-map
     "$" #'jinx-correct-word)
    ;; jinx prompts for the correction; don't prefill it with the word.
    (add-to-list 'embark-target-injection-hooks
                 '(jinx-correct-word embark--ignore-target))
    (add-to-list 'embark-pre-action-hooks
                 '(jinx-correct-word embark--beginning-of-target))))

(use-package dtrt-indent
  :ensure (:host github :repo "jscheid/dtrt-indent" :branch "master")
  :config
  ;; When `rust-mode' derives from `rust-ts-mode', `rust-indent-offset'
  ;; is never defined and dtrt-indent signals `void-variable'.
  (with-eval-after-load 'rust-ts-mode
    (add-to-list 'dtrt-indent-hook-mapping-list
                 '(rust-mode c/c++/java rust-ts-indent-offset)))
  ;; The formatter on save reads `tab-width'.
  (add-to-list 'dtrt-indent-hook-mapping-list
               '(yaml-ts-mode default (yaml-ts-indent-offset tab-width)))
  (dtrt-indent-global-mode))

(provide 'config-text)
