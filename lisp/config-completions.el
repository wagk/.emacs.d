;; -*- lexical-binding: nil; -*-

(require 'use-package)

(eval-when-compile
  (require 'general nil t))    ;; `general-define-key' macro

;; Runtime-only references for native-compile cleanliness.
(declare-function evil-ex-define-cmd            "evil-ex")
(declare-function evil-set-command-property     "evil-common")
(declare-function evil-collection-consult-mark  "evil-collection-consult")
(declare-function evil-collection-consult-setup "evil-collection-consult")
(declare-function rg-menu                       "rg-menu")
(declare-function --evil-define-splits          "config-evil-helpers")

;; TODO: Figure out how to delete an entry from the completion
;; history
(use-package vertico
  :demand t
  :functions vertico-reverse-mode
  :custom
  (vertico-count 10)
  (vertico-preselect 'first)
  :general
  (vertico-map
   "M-j" 'vertico-previous
   "C-j" 'vertico-previous
   "M-k" 'vertico-next
   "C-k" 'vertico-next)
  ;; this sounds weird but "scroll down" here means "go back", which
  ;; visually looks like scrolling _up_. Swap up and down to be more
  ;; intuitive
  (vertico-map
   :states '(insert normal)
   "C-u" 'vertico-scroll-up
   "C-d" 'vertico-scroll-down)
  (vertico-grid-map
   :states '(insert normal)
   "M-j" 'vertico-grid-scroll-down
   "C-j" 'vertico-grid-scroll-down
   "M-k" 'vertico-grid-scroll-up
   "C-k" 'vertico-grid-scroll-up
   "M-l" 'vertico-grid-right
   "M-h" 'vertico-grid-left)
  :config
  (vertico-reverse-mode)
  (vertico-mode))
;; :general
;; (vertico-map
;;  "M-j" 'vertico-next
;;  "C-j" 'vertico-next
;;  "M-k" 'vertico-previous
;;  "C-k" 'vertico-previous)
;; ;; this sounds weird but "scroll down" here means "go back", which
;; ;; visually looks like scrolling _up_. Swap up and down to be more
;; ;; intuitive
;; (vertico-map
;;  :states '(insert normal)
;;  "C-u" 'vertico-scroll-down
;;  "C-d" 'vertico-scroll-up)
;; :config
;; (vertico-mode))

(use-package orderless
  :after config-theme
  :functions
  (--orderless-consult-suffix
   --orderless-consult-dispatch)
  :custom
  (orderless-matching-styles '(orderless-literal
                               orderless-regexp
                               orderless-initialism
                               orderless-prefixes
                               orderless-flex))
  :custom-face
  (orderless-match-face-0 ((default . (:foreground ,sol-green))))
  (orderless-match-face-1 ((default . (:foreground ,sol-blue))))
  (orderless-match-face-2 ((default . (:foreground ,sol-cyan))))
  (orderless-match-face-3 ((default . (:foreground ,sol-violet))))
  :config
  (with-eval-after-load 'consult
    ;; Adapted from
    ;; https://github.com/minad/consult/wiki#user-content-minads-orderless-configuration
    (cl-defun --orderless-consult-suffix ()
      "Regexp which matches the end of string with Consult tofu support."
      (if (and (boundp 'consult--tofu-char) (boundp 'consult--tofu-range))
          (format "[%c-%c]*$"
                  consult--tofu-char
                  (+ consult--tofu-char consult--tofu-range -1))
        "$"))
    (cl-defun --orderless-consult-dispatch (word _index _total)
      (cond
       ;; Ensure that $ works with Consult commands, which add disambiguation suffixes
       ((string-suffix-p "$" word)
        `(orderless-regexp . ,(concat (substring word 0 -1)
                                      (--orderless-consult-suffix))))
       ;; File extensions
       ((and (or minibuffer-completing-file-name
                 (derived-mode-p 'eshell-mode))
             (string-match-p "\\`\\.." word))
        `(orderless-regexp . ,(concat "\\."
                                      (substring word 1)
                                      (--orderless-consult-suffix))))))
    (add-to-list 'orderless-style-dispatchers #'--orderless-consult-dispatch))

  ;; (add-to-list 'completion-styles 'orderless)
  (setq completion-styles '(orderless basic))
  (setq completion-category-defaults nil)
  (add-to-list 'completion-category-overrides
               '((file
                  (styles basic partial-completion)))))

(use-package vertico-carousel
  :after vertico
  :ensure (:host github :repo "kn66/vertico-carousel" :branch "main")
  :config
  (vertico-carousel-mode))

(use-package prescient
  :disabled t
  :ensure (:host github
           :repo "radian-software/prescient.el"
           :files (:defaults "/*.el"))
  :config
  (with-eval-after-load 'vertico
    (vertico-prescient-mode))
  (with-eval-after-load 'corfu
    (corfu-prescient-mode)))

(use-package consult
  :demand t
  :after (config-theme evil project config-evil-helpers config-evil)
  :functions
  (consult-imenu
   consult-imenu-multi
   consult-info
   consult-find-file-with-preview
   consult-project-find-file-with-preview
   --consult-line-or-maybe-grep)
  :general
  (:states 'normal
   "g /" #'consult-line)
  (:states 'normal
   :prefix my-default-evil-leader-key
   "f f" #'consult-line)
  :custom
  (consult-narrow-key ">")
  (consult-widen-key "<")
  :custom-face
  (consult-separator
   ((default . (:inherit sol-superlight-foreground))))
  (consult-line-number-wrapped
   ((default . (:inherit line-number))))
  (consult-file
   ((((type tty)) . (:underline nil))))
  :config
  (add-to-list 'consult-async-split-styles-alist
               '(slashperl :initial "/" :function consult--split-perl))
  (setq consult-async-split-style 'slashperl)

  (evil-set-command-property #'consult-buffer      :jump t)
  (evil-set-command-property #'consult-bookmark    :jump t)
  (evil-set-command-property #'consult-goto-line   :jump t)
  (evil-set-command-property #'consult-recent-file :jump t)
  (evil-set-command-property #'consult-imenu       :jump t)
  (evil-set-command-property #'consult-imenu-multi :jump t)
  (evil-set-command-property #'consult-line        :jump t)
  (evil-set-command-property #'consult-line-multi  :jump t)
  (evil-set-command-property #'consult-info        :jump t)
  (evil-set-command-property #'consult-ripgrep     :jump t)
  (evil-set-command-property #'consult-mark        :jump t)


  ;; https://github.com/minad/consult/wiki#previewing-files-in-find-file
  (setq read-file-name-function #'consult-find-file-with-preview)
  (defun consult-find-file-with-preview (prompt &optional dir default mustmatch initial pred)
    (interactive)
    (let ((default-directory (or dir default-directory))
          (minibuffer-completing-file-name t))
      (consult--read #'read-file-name-internal :state (consult--file-preview)
                     :prompt prompt
                     :initial initial
                     :require-match mustmatch
                     :predicate pred)))

  ;; https://github.com/minad/consult/wiki#previewing-files-for-project-find-file
  (setq project-read-file-name-function #'consult-project-find-file-with-preview)
  (defun consult-project-find-file-with-preview (prompt all-files &optional pred hist _mb)
    ;; Names may arrive relative, absolute, or mixed depending on the
    ;; caller and the version control backend — `project-files-relative-names'
    ;; is a permission, not a guarantee (e.g. vc-jj ignores it).  Detect via
    ;; `cl-some', which short-circuits and costs ≪1 ms even on 40 k-entry
    ;; lists, whereas `mapcar #'file-relative-name' over that many takes ~2 s.
    (let* ((absolutep (cl-some #'file-name-absolute-p all-files))
           (prompt (if absolutep
                       prompt
                     (concat prompt
                             (format " in %s"
                                     (consult--fast-abbreviate-file-name default-directory)))))
           (minibuffer-completing-file-name t))
      (consult--read (if absolutep
                         ;; normalize
                         (mapcar (lambda (f)
                                   (if (file-name-absolute-p f)
                                       (file-relative-name f)
                                     f))
                                 all-files)
                       all-files)
                     :state (consult--file-preview)
                     :prompt (concat prompt ": ")
                     :require-match t
                     :history hist
                     :category 'file
                     :predicate pred)))

  (--evil-define-splits "mb" #'consult-bookmark)
  ;; `consult-bookmark' silently creates a bookmark on unmatched input.
  (define-advice consult-bookmark (:before-while (name) --confirm-create)
    (require 'bookmark)
    (bookmark-maybe-load-default-file)
    (or (bookmark-get-bookmark name 'noerror)
        (yes-or-no-p (format "Add bookmark %S? " name))))
  (--evil-define-splits "fb" #'consult-buffer)
  ;; (--evil-define-splits "fb" #'(lambda () (interactive)
  ;;                                (if (project-current)
  ;;                                    (consult-project-buffer)
  ;;                                  (consult-buffer))))

  (with-eval-after-load 'evil-collection-consult
    (evil-collection-consult-setup)
    (--evil-define-splits "fm" #'evil-collection-consult-mark))
  ;; (--evil-define-splits "fj" #'evil-collection-consult-jump-list))

  (--evil-define-splits "bb" "fb")
  ;; (with-eval-after-load 'consult-todo
  ;;   ;; use `:pt' for project level todos
  ;;   (--evil-define-splits "ft" #'consult-todo))
  (evil-ex-define-cmd "mr"  'consult-recent-file)
  (evil-ex-define-cmd "mf"  'consult-recent-file)
  ;; (evil-ex-define-cmd "fn"  'consult-goto-line)
  ;; :fo is currently used by focus-mode, and I sort of like it that way right
  ;; now.
  ;; (--evil-define-splits "fol" 'consult-outline)
  (--evil-define-splits "fi"  #'(lambda () (interactive)
                                  (condition-case err (consult-imenu)
                                    (imenu-unavailable (consult-outline)))))
  ;; (--evil-define-splits "ii"  'consult-imenu-multi)
  (evil-ex-define-cmd "fp"  'consult-yank-from-kill-ring) ;; p for paste
  (evil-ex-define-cmd "fr"  'consult-register)
  ;; (evil-ex-define-cmd "fl" '(lambda () (interactive)
  ;;                             (consult-line (thing-at-point 'symbol))))
  ;; (evil-ex-define-cmd "fa"  'consult-line-multi)

  (defun --consult-line-or-maybe-grep (&optional initial)
    (interactive)
    (let* ((big (>= (buffer-size) (* 10 (expt 2 30))))
           (remote (when buffer-file-name (file-remote-p buffer-file-name)))
           (rg (executable-find "rg")))
      ;; (compressed (jka-compr-get-compression-info buffer-file-name)))
      (cond
       ((and big
             remote) (rg-menu))
       ((and big
             rg
             (not remote)) (consult-ripgrep initial))
       ((and big
             (not rg)
             (not remote)) (consult-grep initial))
       (t (consult-line initial)))))
  (evil-set-command-property #'--consult-line-or-maybe-grep :jump t)

  (--evil-define-splits "ff" #'--consult-line-or-maybe-grep)
  (--evil-define-splits "ffs" #'(lambda ()
                                  (interactive)
                                  (--consult-line-or-maybe-grep
                                   (thing-at-point 'symbol))))
  (--evil-define-splits "fsf" "ffs")

  (when (executable-find "rg")
    (--evil-define-splits "fa" #'consult-ripgrep)
    (--evil-define-splits "fas" #'(lambda () (interactive) (consult-ripgrep nil (thing-at-point 'symbol))))
    (--evil-define-splits "faa" "fas")
    (--evil-define-splits "fs" "fas"))

  (unless (executable-find "rg")
    (--evil-define-splits "ff" 'consult-line)
    (--evil-define-splits "fa" 'consult-grep))

  (--evil-define-splits "pcf"  'consult-compile-error)
  (evil-ex-define-cmd "fo" 'consult-focus-lines)
  (evil-ex-define-cmd "fu" 'consult-outline)

  (advice-add 'repeat-complex-command :override #'consult-complex-command)
  (setq completion-in-region-function #'(lambda (&rest args)
                                          (apply (if vertico-mode
                                                     #'consult-completion-in-region
                                                   #'completion--in-region)
                                                 args))))
;;   (when (executable-find "rg")
;;     (cl-defun --consult-ripgrep-single-file ()
;;       "Call `consult-ripgrep' for the current buffer (a single file).

;; Lifted from https://github.com/minad/consult/issues/407#issuecomment-1868143867"
;;       (interactive)
;;       (let ((consult-project-function (lambda (x) nil)))
;;         (consult-ripgrep (list (shell-quote-argument buffer-file-name)))))
;;     (evil-set-command-property #'--consult-ripgrep-single-file :jump t)
;;     (evil-ex-define-cmd "ff"  '--consult-ripgrep-single-file)
;;     (evil-ex-define-cmd "fa"  'consult-ripgrep)))

(use-package consult-xref
  :ensure nil
  :no-require t
  :after (:all consult xref)
  :config
  (setq xref-show-xrefs-function 'consult-xref))

(use-package consult-dir
  :after (config-evil-helpers)
  :commands consult-dir
  :custom
  (consult-dir-default-command #'consult-dir-dired)
  :init
  (with-eval-after-load 'config-evil-helpers
    (--evil-define-splits "mm" #'consult-dir)))

(use-package consult-omni
  :after consult
  :ensure (:host github
           :repo "armindarvish/consult-omni"
           :branch "main"
           :files (:defaults "sources/*.el"))
  :commands (consult-omni --consult-omni-project-find)
  :config
  ;; Backend helpers: route everything through project.el.
  ;;
  ;; The previous projectile fallback ladder was removed when projectile
  ;; was disabled in `config-project.el'. If projectile is re-enabled
  ;; later (flipping `:disabled' off), these helpers will still produce
  ;; correct results via project.el — they will just skip projectile's
  ;; cache. Restore the `(if (fboundp 'projectile-project-p) ...)' arms
  ;; here if the cache matters.
  (defun --consult-omni--project-root ()
    "Return the current project root, or nil."
    (when-let ((proj (project-current)))
      (project-root proj)))

  (defun --consult-omni--project-files ()
    "Return list of absolute file paths in the current project."
    (when (--consult-omni--project-root)
      (project-files (project-current))))

  (defun --consult-omni--project-dirs ()
    "Return list of absolute directory paths in the current project."
    (when (--consult-omni--project-root)
      (delete-dups
       (mapcar #'file-name-directory
               (project-files (project-current))))))

  (defun --consult-omni--match-tokens-p (query str)
    "Return non-nil if all whitespace-separated tokens in QUERY match STR."
    (let ((tokens (split-string query nil t)))
      (or (null tokens)
          (cl-every (lambda (tok) (string-match-p (regexp-quote tok) str))
                    tokens))))

  ;; Source: Project Files (narrow ?f)
  (cl-defun --consult-omni--project-files-request (input &rest args &key callback &allow-other-keys)
    "Fetch project files matching INPUT."
    (pcase-let* ((`(,query . _) (consult-omni--split-command input (seq-difference args (list :callback callback))))
                 (root (--consult-omni--project-root))
                 (files (--consult-omni--project-files)))
      (when (and root files)
        (cl-loop for path in files
                 when (--consult-omni--match-tokens-p query path)
                 collect (let* ((rel (file-relative-name path root))
                                (str (propertize rel 'face 'consult-omni-default-face)))
                           (add-text-properties 0 1
                                                `(:source "Project Files" :title ,path :query ,query) str)
                           str)))))

  (consult-omni-define-source "Project Files"
                              :narrow-char ?f
                              :type 'sync
                              :category 'file
                              :request #'--consult-omni--project-files-request
                              :min-input 0
                              :state (lambda ()
                                       (let ((preview (consult--file-preview)))
                                         (lambda (action cand)
                                           (funcall preview action
                                                    (and cand (get-text-property 0 :title cand))))))
                              :on-callback (lambda (cand)
                                             (when-let ((path (get-text-property 0 :title cand)))
                                               (find-file path)))
                              :preview-key consult-omni-preview-key
                              :search-hist 'consult-omni--search-history
                              :select-hist 'consult-omni--selection-history
                              :group #'consult-omni--group-function
                              :sort t
                              :enabled (lambda () (--consult-omni--project-root))
                              :annotate nil)

  ;; Source: Project Dirs (narrow ?d)
  (cl-defun --consult-omni--project-dirs-request (input &rest args &key callback &allow-other-keys)
    "Fetch project directories matching INPUT."
    (pcase-let* ((`(,query . _) (consult-omni--split-command input (seq-difference args (list :callback callback))))
                 (root (--consult-omni--project-root))
                 (dirs (--consult-omni--project-dirs)))
      (when (and root dirs)
        (cl-loop for path in dirs
                 when (--consult-omni--match-tokens-p query path)
                 collect (let* ((rel (file-relative-name path root))
                                (str (propertize rel 'face 'consult-omni-default-face)))
                           (add-text-properties 0 1
                                                `(:source "Project Dirs" :title ,path :query ,query) str)
                           str)))))

  (consult-omni-define-source "Project Dirs"
                              :narrow-char ?d
                              :type 'sync
                              :category 'file
                              :request #'--consult-omni--project-dirs-request
                              :min-input 0
                              :state (lambda ()
                                       (let ((preview (consult--file-preview)))
                                         (lambda (action cand)
                                           (funcall preview action
                                                    (and cand (get-text-property 0 :title cand))))))
                              :on-callback (lambda (cand)
                                             (when-let ((path (get-text-property 0 :title cand)))
                                               (dired path)))
                              :preview-key consult-omni-preview-key
                              :search-hist 'consult-omni--search-history
                              :select-hist 'consult-omni--selection-history
                              :group #'consult-omni--group-function
                              :sort t
                              :enabled (lambda () (--consult-omni--project-root))
                              :annotate nil)

  ;; Source: Project Buffers (narrow ?b)
  (cl-defun --consult-omni--project-buffers-request (input &rest args &key callback &allow-other-keys)
    "Fetch project buffers matching INPUT."
    (pcase-let* ((`(,query . _) (consult-omni--split-command input (seq-difference args (list :callback callback))))
                 (root (--consult-omni--project-root)))
      (when root
        (cl-loop for buf in (buffer-list)
                 for file = (buffer-file-name buf)
                 for name = (buffer-name buf)
                 when (and file (string-prefix-p root file)
                           (--consult-omni--match-tokens-p query name))
                 collect (let ((str (propertize name 'face 'consult-omni-default-face)))
                           (add-text-properties 0 1
                                                `(:source "Project Buffers" :title ,name :query ,query) str)
                           str)))))

  (consult-omni-define-source "Project Buffers"
                              :narrow-char ?b
                              :type 'sync
                              :category 'buffer
                              :request #'--consult-omni--project-buffers-request
                              :min-input 0
                              :state (lambda ()
                                       (let ((preview (consult--buffer-preview)))
                                         (lambda (action cand)
                                           (funcall preview action
                                                    (and cand (get-text-property 0 :title cand))))))
                              :on-callback (lambda (cand)
                                             (when-let* ((name (get-text-property 0 :title cand))
                                                         (buf (get-buffer name)))
                                               (switch-to-buffer buf)))
                              :preview-key consult-omni-preview-key
                              :search-hist 'consult-omni--search-history
                              :select-hist 'consult-omni--selection-history
                              :group #'consult-omni--group-function
                              :sort t
                              :enabled (lambda () (--consult-omni--project-root))
                              :annotate nil)

  ;; Combined command
  (defun --consult-omni-project-find ()
    "Search project files, directories, and buffers."
    (interactive)
    (consult-omni-multi nil nil
                        ;; '("Project Buffers" "Project Files" "Project Dirs"))))
                        '("Project Dirs" "Project Files" "Project Buffers"))))

(use-package marginalia
  :after consult
  :demand t
  :custom-face
  (marginalia-documentation ((((type tty)) . (:underline nil))))
  :config (marginalia-mode))

(use-package corfu
  :disabled t
  ;; normal tab-completion seems to beat this with how it does
  ;; incremental completions
  :if (or (display-graphic-p)
          (require 'tty-tip nil t))
  :demand t
  :after config-theme
  :custom
  (corfu-auto nil)
  (corfu-auto-delay 0.2)
  (corfu-auto-prefix 3)
  (corfu-cycle t)
  (corfu-on-exact-match 'insert)
  (corfu-quit-at-boundary nil)
  (corfu-quit-no-match 'separator)
  :config
  (unless (display-graphic-p)
    (tty-tip-mode))
  (global-corfu-mode)
  :commands
  (corfu-mode
   global-corfu-mode)
  :general
  (corfu-map
   :states 'insert
   "<return>" #'corfu-complete
   "RET" #'corfu-complete)
  :custom-face
  (corfu-current ((default . (:inverse-video t
                              :inherit sol-light-foreground))))
  (corfu-bar ((t . (:inherit region))))
  (corfu-default ((t . (:inherit (sol-superlight-background sol-foreground)))))
  (corfu-border ((t . (:inherit corfu-default
                       :background unspecified))))
  (corfu-deprecated ((t . (:inherit shadow :strike-through nil)))))

(use-package embark
  :after vertico
  :commands (embark-act
             embark-dwim
             embark-bindings
             embark-prefix-help-command)
  :custom
  (prefix-help-command #'embark-prefix-help-command)
  :general
  (vertico-map
   "C-<SPC>" 'embark-act
   "C-\\"    'embark-act)
  (:states 'motion
   "C-<SPC>" 'embark-act
   "C-\\"    'embark-act)
  :config
  (with-eval-after-load 'config-project
    ;; `--compile-command-remove' is defined in config-project.el.
    (defvar-keymap --embark-compile-history-map
      :parent embark-general-map
      "d" #'--compile-command-remove)
    (add-to-list 'embark-keymap-alist
                 '(compile-history . --embark-compile-history-map))
    ;; Stay in the prompt and refresh candidates after removal.
    (unless (consp embark-quit-after-action)
      (setq embark-quit-after-action `((t . ,embark-quit-after-action))))
    (setf (alist-get '--compile-command-remove embark-quit-after-action) nil)
    (add-to-list 'embark-post-action-hooks
                 '(--compile-command-remove embark--restart))))

(use-package embark-consult
  :after embark)

(use-package cape
  :demand t
  :functions cape-keyword
  :config
  (add-to-list 'completion-at-point-functions #'cape-abbrev)
  (add-to-list 'completion-at-point-functions #'cape-dabbrev)
  (add-to-list 'completion-at-point-functions #'cape-file)
  (add-to-list 'completion-at-point-functions #'cape-history)
  (add-to-list 'completion-at-point-functions #'cape-keyword)
  (add-to-list 'completion-at-point-functions #'cape-line)
  (add-to-list 'completion-at-point-functions #'cape-dict)
  (with-eval-after-load 'evil
    (customize-set-value 'evil-complete-next-line-func
                         #'(lambda (_arg)
                             (cape-line t)))))

(use-package flash
  :ensure (:host github :repo "Prgebish/flash" :branch "main")
  :demand t
  :after (config-evil-helpers config-theme)
  :init
  (evil-ex-define-cmd "f" #'flash-jump)
  ;; (defun --flash-goto-definition ()
  ;;   "Use flash to select a symbol, then jump to its definition."
  ;;   (interactive)
  ;;   (require 'flash)
  ;;   (when (flash-jump)
  ;;     (if-let ((sym (thing-at-point 'symbol t)))
  ;;         (xref-find-definitions sym)
  ;;       (user-error "No symbol at flash target"))))
  ;; (--evil-define-splits "fs" #'--flash-goto-definition)
  :general
  (:states 'normal
   "g s" #'flash-treesitter) ;; see how this fits
  ;;  ;; "g s" is bound by default
  :custom
  (flash-autojump nil)
  (flash-backdrop nil)
  (flash-multi-window nil)
  ;; :config
  ;; ;; Defines "g s"
  ;; (flash-evil-setup t)
  ;; (flash-isearch-mode)
  :custom-face
  (flash-match
   ((default . (:inherit match))))
  (flash-label
   ((default . (:foreground unspecified
                :background unspecified
                :bold t
                :inherit (match sol-superlight-background sol-superstrong-foreground))))))

(use-package affe
  :ensure (:host github :repo "minad/affe" :branch "main")
  :config
  (defun affe-orderless-regexp-compiler (input _type _ignorecase)
    (setq input (cdr (orderless-compile input)))
    (cons input (apply-partially #'orderless--highlight input t)))
  (setq affe-regexp-compiler #'affe-orderless-regexp-compiler))

(provide 'config-completions)
