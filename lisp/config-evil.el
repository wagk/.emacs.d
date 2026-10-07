;; -*- lexical-binding: nil; -*-

(require 'use-package)

;; Referenced inside an evil-mapped lambda; declare for native-compile.
(declare-function evil-window-split  "evil-commands")
(declare-function evil-window-vsplit "evil-commands")

(customize-set-variable 'evil-want-keybinding nil
                        "`evil-collections' wants this to be disabled
                        before even loading evil, see
                        https://github.com/emacs-evil/evil-collection/issues/60")
;; (customize-set-variable 'evil-want-minibuffer t)
(customize-set-variable 'evil-collection-setup-minibuffer t)

;; NOTE: reddit notes that there might still be some history
;; corruption?
(use-package undo-tree
  :ensure (:host github :repo "emacs-straight/undo-tree" :branch "master")
  :demand t
  :blackout t
  ;; Intentionally NOT `:fter evil' even though evil-related forms
  ;; appear below: evil's own :after list contains undo-tree, so the
  ;; reverse dependency would form a mutual `:after' cycle and delay
  ;; both packages indefinitely.  The `:hook' entry below references
  ;; an evil hook by symbol (lazy) and the `setq evil-undo-system'
  ;; form is wrapped in `with-eval-after-load 'evil', so neither
  ;; needs evil to be loaded when undo-tree's :config runs.
  :after (general config-theme)
  :commands (turn-on-undo-tree-mode)
  :custom
  (undo-tree-visualizer-diff t)
  (undo-tree-visualizer-timestamps t)
  ;; (undo-tree-auto-save-history nil) ;; the perf of this seems intensely bad
  (undo-tree-history-directory-alist
   `(("." . ,(expand-file-name (file-name-concat user-emacs-directory "undo-tree")))))
  (undo-tree-enable-undo-in-region t)
  :custom-face
  (undo-tree-visualizer-default-face
   ((default . (:foreground unspecified
                :inherit sol-foreground))))
  (undo-tree-visualizer-active-branch-face
   ((default . (:foreground ,sol-green))))
  (undo-tree-visualizer-current-face
   ((default . (:inherit sol-superlight-background))))
  (undo-tree-visualizer-register-face
   ((default . (:foreground ,sol-yellow))))
  (undo-tree-visualizer-unmodified-face
   ((default . (:foreground ,sol-blue))))
  :hook
  (evil-local-mode-hook . turn-on-undo-tree-mode)
  ;; :general
  ;; (:states 'normal
  ;;  "U"     'undo-tree-visualize) ;; evil-integration sets this to `:ul'
  :config
  (require 'track-changes nil :noerror) ;; if present, load track-changes
  (global-undo-tree-mode)
  (with-eval-after-load 'evil
    (setq evil-undo-system 'undo-tree))
  (with-eval-after-load 'no-littering
    (setq undo-tree-history-directory-alist
     `(("." . ,(file-name-concat no-littering-etc-directory "undo-tree"))))))

;; Needed for g; and g,
(use-package goto-chg
  :ensure (:host github :repo "emacs-evil/goto-chg" :branch "master"))

;;; Evil-mode

(cl-defun --evil-do-in-split (func &optional split-type)
  "Call FUNC after splitting by SPLIT-TYPE.
SPLIT-TYPE must be either `:split' or `:vsplit'"
  (interactive)
  (let ((orig-window-config (current-window-configuration)))
    (pcase split-type
      (:split (evil-window-split))
      (:vsplit (evil-window-vsplit)))
    (condition-case err
        (command-execute func)
      (t (delete-window)
         (set-window-configuration orig-window-config)
         (message "%s" err)))))

(cl-defun --evil-do-in-tab (func)
  "Call FUNC in a new tab."
  (interactive)
  (require 'tab-bar)
  (tab-bar-new-tab)
  (condition-case err
      (command-execute func)
    (t (tab-bar-close-tab)
       (message "%s" err))))

(cl-defun --evil-do-in-frame (func)
  "Call FUNC in a new frame."
  (interactive)
  (make-frame)
  (condition-case err
       (command-execute func)
    (t (delete-frame)
       (message "%s" err))))

(cl-defun --evil-smart-split (func)
  "Call FUNC after splitting along longest axis."
  (interactive)
  (let ((style (if (< (window-pixel-height)
                      (window-pixel-width))
                   :vsplit :split)))
    (--evil-do-in-split func style)))

(use-package evil
  :demand t
  :after (general config-theme undo-tree goto-chg queue)
  :ensure (:host github :repo "emacs-evil/evil")
  :commands (evil-set-initial-state
             evil-insert-state
             evil-ex-define-cmd)
  :general
  (:states '(normal visual)
    :prefix my-default-evil-leader-key
    "<SPC>" 'execute-extended-command)
  (:keymaps 'visual
    "J" 'evil-join)
  (:keymaps 'insert
    "C-l" 'evil-complete-next-line
    "C-u" 'evil-delete-whole-line)
  (:keymaps 'normal
    "g C-u" 'universal-argument
    "g r" #'(lambda () (interactive) (revert-buffer t t))
    "g a" 'describe-char
    "g o" 'ff-find-other-file
    "g O" 'ff-find-other-file-other-window)
  (evil-window-map
   "]"   '--evil-window-tag
   "C-]" '--evil-window-tag)
  (evil-inner-text-objects-map
   "c" '--evil-inner-comment
   "f" '--evil-inner-defun)
  (evil-outer-text-objects-map
   "c" '--evil-outer-comment
   "f" '--evil-outer-defun)
  :custom
  ;; (evil-complete-next-func
  ;;  #'(lambda (_arg) (completion-at-point))
  ;;    "Note that this means the variable `evil-complete-all-buffers'
  ;;    will be ignored when `C-n' is pressed, since this was where the
  ;;    logic was originally defined.")
  ;; (evil-complete-previous-func
  ;;  #'evil-complete-next-func
  ;;    "Refer to `evil-complete-next-func' for warnings on how this
  ;;    impacts evil configuration variables.")
  (evil-undo-system 'undo-tree)
  (evil-want-Y-yank-to-eol
    t
    "Y has the default behavior of functioning identically to yy.
    Change it to function similarly to dd, and cc instead. Equivalent
    to nnoremap yy y$")
  (evil-regexp-search
    t
    "Use regular expressions while searching instead of plaintext
    matching.")
  (evil-v$-excludes-newline t)
  (evil-want-C-u-scroll
    t
    "In vim, <C-u> maps to half page up. In Emacs, it corresponds to
    the `universal-argument' function that might augment a function
    call. We prefer the scrolling.")
  (evil-want-C-u-delete
    t
    "Apparently C-u deletes back to indentation in insert state.")
  (evil-split-window-below
    t
    "`set splitbelow` in vim")
  (evil-vsplit-window-right
    t
    "`set splitright` in vim")
  (evil-move-beyond-eol
    t
    "As recommended by evil-cleverparens")
  (evil-auto-indent
    t
    "Automatically indent when inserting a newline")
  (evil-want-fine-undo t)
  :custom-face
  (evil-ex-search ((default . (:inherit match))))
  (evil-ex-info ((default . (:foreground ,sol-red))))
  (evil-ex-substitute-replacement ((default . (:foreground ,sol-red))))
  :hook ((evil-normal-state-entry-hook . evil-ex-nohighlight)
         (after-init-hook . --update-evil-shift-width-for-emacs-lisp))
  :init
  (cl-defun update-evil-shift-width ()
    "We do this otherwise packages like parinfer would mess up with
      the indentation, since their default is 4 but lisp-mode defaults
      are generally 2."
    (require 'evil)
    (customize-set-variable 'evil-shift-width lisp-body-indent))
  (cl-defun --update-evil-shift-width-for-emacs-lisp ()
    (add-hook 'emacs-lisp-mode-hook #'update-evil-shift-width))
  :config
  (cl-defun --evil-window-tag ()
    ":h window-tag"
    (interactive)
    (--evil-do-in-split #'evil-jump-to-tag :vsplit))
  (with-eval-after-load 'xref
    (cl-defun --evil-window-xref-references ()
      (interactive)
      (--evil-do-in-split #'xref-find-references :vsplit))
    (general-define-key
     :keymaps 'evil-window-map
     "M-?" #'--evil-window-xref-references))
  ;; Back to our regularly scheduled programming
  (evil-select-search-module 'evil-search-module 'evil-search)

  (define-advice evil-ex-completed-binding (:filter-args (args) --complete-without-bang)
    "Complete without the `!' so `completion-ignore-case' also covers bang commands."
    (let ((command (car args)))
      (if (evil--ex-bang-p command)
          (cons (substring command 0 -1) (cdr args))
        args)))

  (evil-ex-define-cmd "bc[lose]" #'(lambda () (interactive)
                                     (kill-buffer (current-buffer))))
  (evil-define-command my-evil-vsplit-buffer (&optional buffer)
    "Strictly speaking this isn't implemented in vim, which is why
    we're adding a custom function for it here."
    :repeat nil
    (interactive "<b>")
    (evil-window-vsplit)
    (evil-buffer buffer))

  (evil-ex-define-cmd "E" "edit")

  (evil-ex-define-cmd "vb[uffer]" 'my-evil-vsplit-buffer)

  (evil-define-command --rename-file (&optional new-name)
    (interactive "<a>")
    (let ((old-name (buffer-file-name)))
      (unless old-name
        (user-error "Buffer %s is not visiting a file" (buffer-name)))
      ;; Expand NEW-NAME relative to the old file's directory, if it is not absolute
      (setq new-name (expand-file-name new-name (file-name-directory old-name)))
      (when (file-exists-p new-name)
        (user-error "File %s already exists" new-name))
      ;; Do the rename on disk
      (rename-file old-name new-name)
      ;; Tell Emacs that this buffer is now visiting the new file
      (set-visited-file-name new-name nil t)
      ;; Rename the buffer to match the new file name
      (rename-buffer (file-name-nondirectory new-name) t)
      (message "Renamed %s →  %s" old-name new-name)))

  (evil-ex-define-cmd "rename" #'--rename-file)

  ;; (defcustom --evil-write-typo-filenames '("'" "[" "]" "\"")
  ;;   "Filenames that commonly get created when I mash `:w'.")

  (define-advice evil-fill (:after (&rest args) --move-cursor-to-end-column)
    (evil-scroll-end-column))

  ;; (define-advice evil-shell-command (:around (orig-fn &rest args) --async-shell-commandify)
  ;;   (cl-letf ((symbol-function 'shell-command) (symbol-function 'async-shell-command))
  ;;     (apply orig-fn args)))

  (evil-ex-define-cmd "ow" "w") ;; ease up on typos
  (define-advice evil-write (:before-while (&rest args) --reject-typo-filenames)
    "When calling :w I want to reject weird typo filenames"
    (let ((save-name (nth 3 args)))
      (if (and save-name (<= 1 (length save-name) 2))
          (y-or-n-p
           (format "Did you intend to save a file named %s ?" save-name))
        t)))

  (defun --evil-comment-line-p ()
    "Return non-nil if the current line contains only a comment (plus whitespace).
Handles both line comments (`;;', `//', `#') and continuation lines
inside block comments (`/* ... */')."
    (save-excursion
      (let ((eol (line-end-position)))
        (beginning-of-line)
        (skip-chars-forward " \t" eol)
        (cond
         ((eolp) nil)
         ((nth 4 (syntax-ppss)) t)
         (t (and (forward-comment 1) (>= (point) eol)))))))

  (defun --evil-comment-bounds (outer)
    "Return (BEG . END) of the contiguous comment block at or after point.
Only full comment-only lines are included; blank lines never count as
part of the block.  When OUTER is non-nil, extend END through any
trailing blank lines so that `dac' removes the comment plus its
visual padding."
    (save-excursion
      (let* ((ppss (syntax-ppss))
             (start (cond
                     ((nth 4 ppss) (nth 8 ppss))
                     (t (comment-search-forward (point-max) t)))))
        (when start
          (goto-char start)
          (while (save-excursion
                   (and (zerop (forward-line -1))
                        (--evil-comment-line-p)))
            (forward-line -1))
          (let ((beg (line-beginning-position)))
            (goto-char start)
            (while (save-excursion
                     (and (zerop (forward-line 1))
                          (--evil-comment-line-p)))
              (forward-line 1))
            (let ((end (line-end-position)))
              (when outer
                (save-excursion
                  (forward-line 1)
                  (while (and (not (eobp))
                              (looking-at-p "[ \t]*$"))
                    (setq end (line-end-position))
                    (forward-line 1))))
              (cons beg end)))))))

  (evil-define-text-object --evil-inner-comment (count &optional _beg _end _type)
    "Select inside a contiguous comment block."
    (let ((b (--evil-comment-bounds nil)))
      (when b (evil-range (car b) (cdr b) 'line))))

  (evil-define-text-object --evil-outer-comment (count &optional _beg _end _type)
    "Select a contiguous comment block including trailing whitespace."
    (let ((b (--evil-comment-bounds t)))
      (when b (evil-range (car b) (cdr b) 'line))))

  (defun --evil-jump-comment (count)
    "Jump COUNT contiguous comment blocks forward (negative = backward)."
    (let* ((dir (if (>= count 0) 1 -1))
           (n (abs count))
           (origin (point)))
      (catch 'fail
        (dotimes (_ n)
          (let ((b (--evil-comment-bounds nil)))
            (when (and b (<= (car b) (point) (cdr b)))
              (goto-char (if (> dir 0) (cdr b) (car b)))))
          (let (found)
            (while (and (not found)
                        (zerop (forward-line dir)))
              (when (--evil-comment-line-p)
                (setq found t)))
            (unless found
              (goto-char origin)
              (throw 'fail (user-error "No more comments")))
            (let ((b2 (--evil-comment-bounds nil)))
              (when b2 (goto-char (car b2)))))))))

  (evil-define-motion --evil-next-comment (count)
    "Jump to the start of the next contiguous comment block."
    :type exclusive
    :jump t
    (--evil-jump-comment (or count 1)))

  (evil-define-motion --evil-prev-comment (count)
    "Jump to the start of the previous contiguous comment block."
    :type exclusive
    :jump t
    (--evil-jump-comment (- (or count 1))))

  (evil-define-motion --evil-next-defun (count)
    "Jump to the start of the next defun.
Dispatches via `beginning-of-defun-function', so treesit-aware modes
get treesit semantics automatically."
    :type exclusive
    :jump t
    (beginning-of-defun (- (or count 1))))

  (evil-define-motion --evil-prev-defun (count)
    "Jump to the start of the previous defun."
    :type exclusive
    :jump t
    (beginning-of-defun (or count 1)))

  (defun --evil-defun-bounds (inner)
    "Return (BEG . END) of the defun at point.
When INNER is non-nil, return the body region with its surrounding
delimiters stripped (treesit field `body' when available; otherwise a
best-effort line-based body of the defun).  Returns nil if no defun
is found."
    (let ((node (and (treesit-parser-list)
                     (treesit-defun-at-point))))
      (cond
       ((and node inner)
        (let* ((body (or (treesit-node-child-by-field-name node "body") node))
               (start (treesit-node-start body))
               (end (treesit-node-end body)))
          (if (and (> end start)
                   (memq (char-after start) '(?{ ?\( ?\[))
                   (memq (char-before end) '(?} ?\) ?\])))
              (cons (1+ start) (1- end))
            (cons start end))))
       (node
        (cons (treesit-node-start node) (treesit-node-end node)))
       (t
        (save-excursion
          (let* ((end (progn (end-of-defun) (point)))
                 (beg (progn (beginning-of-defun) (point))))
            (when (and beg end (< beg end))
              (when inner
                (goto-char beg) (forward-line 1) (setq beg (point))
                (goto-char end) (forward-line -1) (end-of-line)
                (setq end (point)))
              (cons beg end))))))))

  (evil-define-text-object --evil-outer-defun (count &optional _beg _end _type)
    "Select around the enclosing defun (signature plus body)."
    (let ((b (--evil-defun-bounds nil)))
      (when b (evil-range (car b) (cdr b) 'inclusive))))

  (evil-define-text-object --evil-inner-defun (count &optional _beg _end _type)
    "Select inside the enclosing defun's body, stripping any delimiters."
    (let ((b (--evil-defun-bounds t)))
      (when b (evil-range (car b) (cdr b) 'inclusive))))

  (evil-mode))

;;; evil-collection

(use-package evil-collection
  ;; `:demand t' is required: `:general' here targets
  ;; `evil-collection-unimpaired-mode-map' (a keymap owned by this
  ;; package), which makes use-package wrap `:config' in a nested
  ;; `eval-after-load 'evil-collection'.  Without `:demand t' nothing
  ;; ever triggers the load, so `evil-collection-init' never runs.
  :demand t
  :after evil
  :blackout (evil-collection-unimpaired-mode)
  :custom
  ;; the following causes a crash because:
  ;; Lisp error: (void-variable org-agenda-diary-file)
  ;; (evil-collection-calendar-want-org-bindings t)
  (evil-collection-unimpaired-want-repeat-mode-integration t)
  :general
  (:keymaps 'evil-collection-unimpaired-mode-map
   :states '(normal visual)
   "] c" '--evil-next-comment
   "[ c" '--evil-prev-comment
   "] f" '--evil-next-defun
   "[ f" '--evil-prev-defun)
  :config
  (evil-collection-init))

;; `evil-maybe-remove-spaces' is a global defvar.  When a stale flag from one
;; buffer fires during insert-state exit in an `eat' buffer (where all text
;; carries `read-only' properties), `delete-region' signals and aborts the
;; transition midway — leaving `evil-state' nil with no evil keymap active.
;; Skip the deletion whenever the current line is actually read-only.
(defun --evil-region-read-only-p (beg end)
  "Whether text between BEG and END cannot be modified."
  (or buffer-read-only
      (and (not inhibit-read-only)
           (text-property-not-all beg end 'read-only nil)
           t)))

(with-eval-after-load 'evil
  (define-advice evil-maybe-remove-spaces
      (:around (orig &optional do-remove) --skip-read-only)
    (if (and do-remove
             evil-maybe-remove-spaces
             (--evil-region-read-only-p (line-beginning-position)
                                        (line-end-position)))
        (progn
          (setq evil-maybe-remove-spaces nil)
          (remove-hook 'post-command-hook #'evil-maybe-remove-spaces))
      (funcall orig do-remove))))

(use-package evil-lion
  :ensure (:host github :repo "edkolev/evil-lion")
  :after (evil)
  :config
  (evil-lion-mode))

;; :reverse           reverse visually selected lines
;; :remove            remove current file and its buffer
;; :rename NEW-PATH   rename or move current file and its buffer
;; :colorscheme THEME change emacs color theme
;; :diff-orig         get a diff of unsaved changes, like vim's common :DiffOrig
;; :gdiff             BRANCH git-diff current file, requires magit and vdiff-magit
;; :gblame            git-blame current file, requires magit
;; :gremove           git remove current file, requires magit
;; :tyank             copy range into tmux paste buffer, requires running under tmux
;; :tput              paste from tmux paste nuffer, requires running under tmux
(use-package evil-expat
  :disabled t
  :ensure (:host github :repo "edkolev/evil-expat"))

(use-package evil-matchit
  :ensure (:host github :repo "redguardtoo/evil-matchit")
  :after evil
  :config
  (global-evil-matchit-mode))

(use-package evil-visualstar
  :ensure (:host github :repo "bling/evil-visualstar")
  :after (evil general)
  :general
  (:keymaps 'visual
   "*" 'evil-visualstar/begin-search-forward
   "#" 'evil-visualstar/begin-search-backward))

;; (with-eval-after-load 'general
;;   (general-define-key
;;    :keymaps 'global
;;    "C-\\" 'toggle-input-method))

(use-package evil-surround
  :demand t
  :ensure (:host github :repo "emacs-evil/evil-surround")
  :after (evil)
  :config
  (global-evil-surround-mode))

(use-package evil-embrace
  :disabled t
  :after (embrace evil evil-surround)
  :custom
  (evil-embrace-show-help-p
   nil
   "Otherwise it shows a which-key like interface (that I'm not so hot on)")
  :config
  (evil-embrace-enable-evil-surround-integration))

(use-package evil-args
  :ensure (:host github :repo "wcsmith/evil-args")
  :after (evil)
  :general
  (evil-inner-text-objects-map
   "a" 'evil-inner-arg)
  (evil-outer-text-objects-map
   "a" 'evil-outer-arg)
  :config
  ;; these variables don't exist until evil-arg loads
  (push "<" evil-args-openers)
  (push ">" evil-args-closers))

(use-package evil-commentary
  :ensure (:host github :repo "linktohack/evil-commentary")
  :blackout t
  :general
  (evil-commentary-mode-map
   "s-/" nil)
  :after (evil)
  :config
  (evil-commentary-mode))

(use-package evil-indent-plus
  :after evil
  :ensure (:host github :repo "TheBB/evil-indent-plus")
  :general
  (evil-inner-text-objects-map
   "i" 'evil-indent-plus-i-indent
   "I" 'evil-indent-plus-a-indent)
  (evil-outer-text-objects-map
   "i" 'evil-indent-plus-i-indent-up
   "I" 'evil-indent-plus-a-indent-up))

;; (use-package evil-numbers
;;   :after evil
;;   :ensure t
;;   :general
;;   ;; the g * binds match vim's behavior, which is unfortunate
;;   (:states 'normal
;;    "g C-a" #'evil-numbers/inc-at-pt-incremental
;;    "g +"   #'evil-numbers/inc-at-pt
;;    "g C-x" #'evil-numbers/dec-at-pt-incremental
;;    "g -"   #'evil-numbers/dec-at-pt))

;; (with-eval-after-load 'evil-integration
;;   (with-eval-after-load 'general
;;     (general-define-key
;;      :states 'normal
;;       "g /" #'evil-avy-goto-char-timer)))
;;   ;; (evil-ex-define-cmd "jc" #'evil-avy-goto-char-2)
;;   ;; (evil-ex-define-cmd "fj" #'evil-avy-goto-char-timer)
;;   ;; (evil-ex-define-cmd "fs" #'evil-avy-goto-char-timer)
;;   ;; (evil-ex-define-cmd "f" #'evil-avy-goto-char-timer))
;;   ;; (evil-ex-define-cmd "f" #'evil-avy-goto-char))
;;   ;; (evil-ex-define-cmd "js" #'evil-avy-goto-symbol-1))

(with-eval-after-load 'evil
  (require 'config-evil-helpers))

(provide 'config-evil)
