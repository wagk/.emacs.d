;; -*- lexical-binding: nil; -*-

(require 'use-package)
(require 'config-evil) ;; evil-org
(eval-when-compile (when (locate-library "evil")
                     (let ((after-load-alist nil)
                           (after-load-functions nil))
                       (require 'evil)))) ;; evil-define-{command,operator}

(declare-function my-org-evil-fill "config-org")

;; Provided by third-party packages, loaded on demand inside
;; `with-eval-after-load' blocks below.
(declare-function sp-local-pair "smartparens")
(declare-function evil-org-agenda-set-keys "evil-org-agenda")
;; FIXME: `--org-roam-dailies-today' is referenced but not defined anywhere
;; in this configuration. Likely meant `org-roam-dailies-capture-today' or
;; was removed. Declared here to silence the byte-compiler.
(declare-function --org-roam-dailies-today "config-org")
;; Defined later in this file inside a `use-package' :config block.
(declare-function --org-sql-send-src-block nil)
;; From sql.el, loaded on demand via `with-eval-after-load'.
(defvar sql-buffer)
(defvar sql-database)
(declare-function sql-buffer-live-p "sql")
(declare-function sql-redirect "sql")
;; From org-agenda, loaded on demand.
(declare-function org-agenda-clock-in "org-agenda")

;;; org-mode

(use-package org
  ;; :ensure (:host github :repo "emacs-straight/org-mode" :branch "main")
  :ensure nil ;; use bundled org
  :after config-theme
  :commands (orgtbl-mode
             org-babel-load-file)
  :general
  (:states  '(normal motion)
   :keymaps 'org-mode-map
   "TAB"    'org-cycle
   "<tab>"  'org-cycle
   "g x"    'org-open-at-point
   "C-c C-w" 'org-refile)
  (:states 'normal
   :prefix my-default-evil-leader-key
   "o t" 'org-time-stamp
   "o T" #'(lambda () (interactive)
             (org-time-stamp '(16))))
  (org-mode-map
   "C-c C-'" 'org-edit-special
   "<C-M-return>" 'org-insert-subheading
   "<C-M-S-return>" 'org-insert-todo-subheading)
  (org-mode-map
   "q" nil)
  (org-src-mode-map
   "C-c C-'" 'org-src-edit-exit)
  :custom
  (org-confirm-babel-evaluate nil)
  (org-tags-column -120)
  (org-imenu-depth 4)
  (org-edit-src-content-indentation 0 "Don't indent code blocks")
  (org-list-description-max-indent
   5 "Ideally we should familiarize ourselves with adding a newline
   after each list description entry, like so:
   - Description ::
         Text describing description
   Currently it's:
   - Description :: Text describing description
   And this style breaks once indentation moves past this custom
   variable")
  (org-support-shift-select
   t "Let me use J in org-mode please.")
  ;; (org-startup-indented t)
  (org-startup-indented nil "Should get used to as little syntax sugar as possible")
  (org-startup-folded 'content)
  (org-footnote-auto-label 'confirm)
  (org-footnote-section nil)
  (org-indent-mode-turns-on-hiding-stars t)
  (org-src-tab-acts-natively t)
  (org-src-window-setup
   ;; 'current-window
   'split-window-below
   "I tend to have documentation/other things on adjacent windows")
  (org-src-fontify-natively t)
  (org-default-notes-file "~/.TODO")
  (org-M-RET-may-split-line nil)
  (org-return-follows-link t)
  (org-todo-keywords '((sequence "TODO(t)" "OPEN(o)" "WAIT(w@)" "|" "DONE(d!/@)" "DROP(x@)")))
  (org-enforce-todo-checkbox-dependencies
   nil "Sometimes we are able to skip dependencies as things happen")
  (org-enforce-todo-dependencies
   nil "Same reason as `org-enforce-todo-checkbox-dependencies'")
  (org-pretty-entities
   ;; nil "It gets a bit annoying when you autocomplete braces")
   t "Try org-appear")
  (org-hide-emphasis-markers t "Try org-appear")
  (org-tags-sort-function 'string-collate-lessp)
  (org-log-done 'time)
  (org-log-into-drawer t)
  (org-log-note-clock-out
   ;; t
   nil "I don't think I clock out at good times usually")
  (org-log-redeadline 'time)
  (org-log-reschedule 'time)
  (org-blank-before-new-entry '((heading . t)
                                (plain-list-item . nil)))
  (org-refile-targets '((nil . (:maxlevel . 9))))
  (org-refile-use-outline-path t)
  (org-outline-path-complete-in-steps nil)
  (org-refile-allow-creating-parent-nodes 'confirm)
  (org-highlight-latex-and-related '(latex))
  (org-insert-heading-respect-content nil)
  (org-catch-invisible-edits 'smart)
  (org-cycle-separator-lines 0)
  ;; (org-link-descriptive nil "reduce syntax sugar")
  (org-link-descriptive t
                        "Open file links in current window instead of other window")
  (org-adapt-indentation nil "Maintaining indentation for org-files
   looks annoying when editing it as a plain text file")
  ;; (org-list-indent-offset 1)
  (org-extend-today-until
   5 "I think 5 am is a safe bet for the end of the day")
  (org-note-done 'note)
  :custom-face
  (org-meta-line
   ((default . (:extend t
                :italic t
                :inherit (sol-light-foreground
                          sol-superlight-background)))))
  (org-date-selected
   ((default . (:foreground ,sol-red))))
  (org-headline-done
   ((default . (:strike-through t))))
  (org-checkbox
   ((default . (:bold t))))
  (org-block
   ((default . (:inherit sol-superlight-background
                :italic t
                :extend t))))
  (org-block-begin-line
   ((default . (:inherit org-meta-line))))
  (org-block-end-line
   ((default . (:inherit org-meta-line))))
  (org-column
   ((default . (:background unspecified
                :inherit sol-superlight-background))))
  (org-column-title
   ((default . (:background unspecified
                :bold t
                :inherit org-column))))
  (org-drawer
   ((default . (:foreground unspecified
                :italic t
                :inherit (sol-light-foreground)))))
  (org-special-keyword
   ((default . (:foreground unspecified
                :italic t
                :inherit sol-foreground))))
  (org-verbatim
   ((default . (:underline nil
                :inherit (sol-foreground sol-superlight-background)))))
  (org-date
   ((default . (:inherit sol-strong-foreground))))
  (org-code
   ((default . (:underline unspecified
                :extend unspecified
                :inherit (sol-foreground sol-superlight-background)))))
  (org-todo
   ((t . (:inherit (sol-superlight-background sol-superstrong-foreground)))))
  (org-done
   ((t . (:inherit (sol-superlight-background sol-light-foreground)
          :strikethrough t))))
  (org-scheduled
   ((t . (:inherit sol-foreground))))
  (org-scheduled-today
   ((t . (:inherit (sol-strong-foreground org-scheduled)))))
  (org-scheduled-previously
   ((t . (:inherit sol-foreground))))
  (org-imminent-deadline
   ((t . (:inherit (org-upcoming-deadline sol-superlight-background)))))
  (org-upcoming-deadline
   ((t . (:inherit (sol-foreground)))))
  (org-time-grid
   ((t . (:inherit sol-foreground))))
  (org-table
   ((default . (:foreground unspecified
                :inherit (sol-foreground sol-superlight-background)))))
  ;; (org-table-header
  ;;  ((default . (:foreground unspecified
  ;;               :background unspecified
  ;;               :inherit (org-table sol-superlight-background)))))
  (org-table-row
   ((default . (:foreground unspecified
                :background unspecified
                :inherit (sol-light-foreground org-table)))))
  :hook ((org-insert-heading-hook . evil-insert-state)
         (org-log-buffer-setup-hook . evil-insert-state))
  :init
  (with-eval-after-load 'ol
    (setf (cdr (assoc 'file org-link-frame-setup)) 'find-file))
  (unless (display-graphic-p)
    (general-define-key
     :keymaps 'org-mode-map
     :states '(normal insert motion)
     ;; "C-^" 'org-insert-heading-after-current
     "C-^" 'org-meta-return
     "\236" 'org-insert-todo-heading-respect-content))
  :config
  (defun my-org-convert-list-to-checkbox ()
    (when (and (org-at-item-p)
               (not (org-at-item-checkbox-p)))
      (org-toggle-checkbox '(4)))
    ;; NOTE: for some reason, this hook is not being run
    (add-hook 'org-ctrl-c-ctrl-c-final-hook
              'my-org-convert-list-to-checkbox)
    ;; NOTE: this is a hack, because I've learnt that this hook is not
    ;; consistently being called.
    (advice-add 'org-ctrl-c-ctrl-c :after
                #'(lambda (&rest _)
                    (run-hook-with-args-until-success 'org-ctrl-c-ctrl-c-final-hook))))
  (with-eval-after-load 'smartparens
    (defun my-dont-close-in-latex-fragment (_open action _context)
      (when (eq action 'insert)
        (org-inside-LaTeX-fragment-p)))
    (sp-local-pair 'org-mode "=" "="
                   :unless '(:add my-dont-close-in-latex-fragment))
    (sp-local-pair 'org-mode "_" "_"
                   :unless '(:add my-dont-close-in-latex-fragment))
    (sp-local-pair 'org-mode "*" "*"
                   :unless '(:add my-dont-close-in-latex-fragment)))
  (customize-set-value 'org-format-latex-options
                       (plist-put org-format-latex-options :scale 1.5))
  (with-eval-after-load 'elec-pair
    (add-hook 'org-mode-hook
              #'(lambda ()
                  (let ((org-pairs '((?= . ?=) ;; verbatim
                                     (?* . ?*) ;; bold
                                     (?+ . ?+) ;; strikethrough
                                     ;; (?/ . ?/) ;; italics (but maybe not the best idea)
                                     (?~ . ?~) ;; code
                                     (?$ . ?$)))) ;; what is this
                    (setq-local electric-pair-pairs
                                (append electric-pair-pairs org-pairs))
                    (setq-local electric-pair-text-pairs
                                electric-pair-pairs)
                    ;; Default skip checks buffer-wide balance, so any
                    ;; unmatched ( in prose makes ) insert instead of skip.
                    (setq-local electric-pair-skip-self t)))))
  (defun my-org-reformat-buffer ()
    (interactive)
    (when (y-or-n-p "Really format current buffer? ")
      (let ((document (org-element-interpret-data (org-element-parse-buffer))))
        (erase-buffer)
        (insert document)
        (goto-char (point-min)))))

  (defun my-org-paste-clipboard-screenshot (&optional dir)
    "Take a screenshot into a time stamped unique-named file in the
     same directory as the org-buffer and insert a link to this file.

Taken from `http://www.sastibe.de/2018/11/take-screenshots-straight-into-org-files-in-emacs-on-win10/`"
    (interactive (list (read-directory-name "" "" "images")))
    (require 'org)
    (unless (equal system-type 'windows-nt)
      (user-error "Implementation currently only works on windows, this is %s"
                  system-type))
    (let ((filename (concat
                     (make-temp-name
                      (concat (file-name-as-directory dir)
                              (-> (buffer-file-name)
                                  file-name-nondirectory
                                  file-name-sans-extension)
                              "_"
                              (format-time-string "%Y-%m-%dT%H%M%S")))
                     ".png")))
      (unless (file-directory-p dir)
        (make-directory dir))
      (shell-command (concat "powershell -command \"Add-Type -AssemblyName System.Windows.Forms;if ($([System.Windows.Forms.Clipboard]::ContainsImage())) {$image = [System.Windows.Forms.Clipboard]::GetImage();[System.Drawing.Bitmap]$image.Save('"
                             filename
                             "',[System.Drawing.Imaging.ImageFormat]::Png); Write-Output 'clipboard content saved as file'} else {Write-Output 'clipboard does not contain image data'}\""))
      (insert (concat "[[file:" (file-relative-name filename) "]]"))
      (message "Image saved as %s" filename)
      (org-link-preview-region)
      filename))

  (with-eval-after-load 'general
    (general-define-key
     :keymaps 'org-mode-map
     :states '(normal)
     :prefix my-default-evil-leader-key
     "o p" 'my-org-paste-clipboard-screenshot))

  (defun --org-select-todo-state (&optional current)
    (let* ((states (--> org-todo-keywords-1
                        (copy-sequence it)
                        (delete-dups it)
                        ;; should be an illegal todo state, so this
                        ;; should work as a placeholder
                        (push "<EMPTY STATE>" it)))
           (keyword (if (length= states 1)
                        (car states)
                      (completing-read "State: " states nil :require-match))))
      (unless (string= "<EMPTY STATE>" keyword)
        keyword)))
  ;; Single choke point for both `org-todo' and agenda `t'.
  (advice-add 'org-fast-todo-selection :override #'--org-select-todo-state)

  (defun --org-tempel-heading (fn &rest args)
    "Apply FN to ARGS with `auto' blank lines before headings.
For the tempel heading templates: the global `(heading . t)' made
them always insert a blank line. M-RET keeps the global `t'.
Returns nil so tempel inserts nothing extra."
    (let ((org-blank-before-new-entry
           (cons '(heading . auto) org-blank-before-new-entry)))
      (apply fn args)
      nil))

  (defun --org-insert-subheading (arg)
    "`org-insert-subheading' minus its `forward-char' at bol.
That nudge makes tempel's `sh' add a heading after the current line
instead of turning the line into one, as `sht' does."
    (org-insert-heading arg)
    (cond
     ((org-at-heading-p) (org-do-demote))
     ((org-at-item-p) (org-indent-item))))

  (defun --org-insert-todo-subheading (arg &optional force-heading)
    "`org-insert-todo-subheading' that also takes FORCE-HEADING.
`org-insert-todo-heading' reads ARG (4) as \"force first state\", so
end-of-subtree insertion has to go through FORCE-HEADING instead."
    (org-insert-todo-heading arg force-heading)
    (cond
     ((org-at-heading-p) (org-do-demote))
     ((org-at-item-p) (org-indent-item)))))


(use-package org-contrib
  :after org
  :ensure (:host github :repo "emacsmirror/org-contrib"))

;; org-link pretty much
(use-package ol
  :ensure nil
  :after (org evil)
  :init
  (evil-ex-define-cmd "oy" #'org-store-link)
  (evil-ex-define-cmd "ny" #'org-store-link))

(use-package org-persist
  :ensure nil
  :after org
  :config
  (with-eval-after-load 'no-littering
    (customize-set-value 'org-persist-directory
                         (expand-file-name "org-persist/" no-littering-var-directory))))

(use-package org-id
  :ensure nil
  :after org
  :defer t
  :custom
  (org-id-ts-format "%s")
  (org-id-method 'ts))

(use-package evil-org
  :ensure (:host github :repo "Somelauw/evil-org-mode")
  :after org
  :hook (org-mode-hook . evil-org-mode)
  :blackout t
  :preface
  (fset 'evil-redirect-digit-argument 'ignore)
  :custom
  (evil-org-retain-visual-state-on-shift
   t "Let us chain < and > calls")
  (evil-org-use-additional-insert
   t "Add things like M-j to insert")
  (evil-org-special-o/O
   '(table-row) "Do not let o/O affect list items, throws me off")
  (org-special-ctrl-a/e
   t "Pretend leading stars on headlines don't exist when using A/I")
  :general
  (evil-org-mode-map
   :states 'normal
   "g f" 'evil-org-open-links)
  :config
  (when (boundp 'evil-digit-bound-motions)
    (add-to-list 'evil-digit-bound-motions 'evil-org-beginning-of-line))
  (evil-define-key 'motion 'evil-org-mode
    (kbd "0") 'evil-org-beginning-of-line)
  (evil-org-set-key-theme '(textobjects
                            ;; insert ;; replaces c-t and c-d
                            navigation
                            additional
                            shift
                            return
                            operators
                            ;; todo
                            ;; heading
                            calendar)))

(use-package org-web-tools
  :commands
  (org-web-tools-insert-link-for-url
   org-web-tools-insert-web-page-as-entry
   org-web-tools-read-url-as-org
   org-web-tools-convert-links-to-page-entries
   org-web-tools-archive-attach
   org-web-tools-archive-view))

(declare-function org-agenda-quit "org-agenda")
(declare-function --consult-org-agenda-capture nil)

(use-package org-agenda
  :ensure nil
  :after (org config-theme)
  :commands (org-todo-list
             org-tags-view
             org-agenda-list
             org-agenda-file-to-front
             org-agenda)
  :general
  (:keymaps 'org-agenda-keymap
   :states '(normal motion)
   "c"   #'org-agenda-capture
   "s"   #'org-agenda-schedule
   "S"   #'org-save-all-org-buffers
   "g f" #'org-agenda-follow-mode
   "g r" #'org-agenda-redo
   "g t" nil
   "g T" nil
   "g l" #'org-agenda-log-mode
   "g x" #'org-open-at-point-global
   "g <TAB>" #'(lambda () (interactive) (org-agenda-clock-goto) (org-agenda-goto))
   "g <SPC>" #'(lambda () (interactive) (org-agenda-clock-goto) (org-agenda-show))
   "g <RET>" #'(lambda () (interactive) (org-agenda-clock-goto) (org-agenda-switch-to))
   ;; Seems to be an unhandled case by evil-org
   "RET" 'org-agenda-switch-to
   [remap evil-write] 'org-save-all-org-buffers
   [remap evil-save-modified-and-close] #'(lambda ()
                                            (interactive)
                                            (org-save-all-org-buffers)
                                            (org-agenda-quit)))
  :init
  ;; [SLOP] Author: Claude. evil-collection binds normal-state "f", "d" and
  ;; "D" when org-agenda loads, after `:general' above; its setup hook runs
  ;; later.
  (defun --org-agenda-evil-override-keys (&optional mode &rest _)
    (when (memq mode '(nil org-agenda))
      (general-def :keymaps 'org-agenda-keymap :states '(normal motion)
        "d" #'org-agenda-deadline
        "D" #'org-agenda-kill
        "f" #'org-agenda-filter))) ;; "F" is already bound.
  (add-hook 'evil-collection-setup-hook #'--org-agenda-evil-override-keys)
  ;; The hook has already fired if org-agenda loaded before this form.
  (when (featurep 'org-agenda)
    (--org-agenda-evil-override-keys))
  :custom
  (org-agenda-custom-commands '(("A" "TODOs and Agenda items"
                                 ((agenda "")
                                  (alltodo "")))))
  ;; (org-agenda-start-with-log-mode nil "Use `g l' instead")
  (org-agenda-start-with-log-mode t)
  (org-agenda-log-mode-items '(closed clock state))
  (org-agenda-start-day "+0d")
  ;; [SLOP] Author: Claude. Otherwise a `week' span snaps to Monday and
  ;; ignores `org-agenda-start-day'.
  (org-agenda-start-on-weekday nil)
  (org-agenda-span 'week)
  (org-agenda-window-setup 'current-window)
  (org-agenda-skip-unavailable-files t)
  (org-agenda-time-leading-zero t)
  (org-agenda-prefix-format '((agenda . " %i %-12:c%?-12t% s")
                              (todo   . " %i %-12:c")
                              (tags   . " %i %-12:c")
                              (search . " %i %-12:c")))
  ;; (org-agenda-prefix-format '((agenda . " %i %-12:c%?-12t% s%(--org-agenda-breadcrumbs-sans-datetree)")
  ;;                             (todo   . " %i %-12:c%(--org-agenda-breadcrumbs-sans-datetree)")
  ;;                             (tags   . " %i %-12:c%l")
  ;;                             (search . " %i %-12:c")))
  ;; (org-agenda-prefix-format '((agenda . " %i %-12:c%?-12t%s %?b")
  ;;                             (todo . " %i %-12:c%?-12b")
  ;;                             (tags . " %i %-12:c")
  ;;                             (search . " %i %-12:c")))
  (org-agenda-breadcrumbs-separator "/")
  :custom-face
  (org-agenda-structure
   ((default . (:foreground unspecified
                :inherit sol-foreground))))

  (org-agenda-done ((t (:strike-through t :inherit sol-light-foreground))))
  (org-agenda-date-today ((t (:extend t :inherit (sol-superlight-background sol-superstrong-foreground)))))
  (org-agenda-date-weekend ((default . (:inherit sol-light-foreground))))
  :hook
  (org-agenda-after-show-hook . org-narrow-to-subtree)
  :init
  (with-eval-after-load 'config-evil-helpers
    (--evil-define-splits "agenda" #'(lambda () (interactive (org-agenda nil "A"))))
    (--evil-define-splits "nn" #'(lambda () (interactive (org-agenda nil "A"))))
    (--evil-define-splits "ni" #'org-clock-goto)
    (--evil-define-splits "to" #'org-tags-view)
    (--evil-define-splits "nt" #'org-tags-view))

  (cl-defun --run-with-local-idle-timer (secs repeat function &rest args)
    "Like `run-with-idle-timer', but always runs in the `current-buffer'.
   Cancels itself, if this buffer was killed.
   Stolen from https://emacs.stackexchange.com/a/13275"
    (let* (;; Chicken and egg problem.
           (fns (make-symbol "local-idle-timer"))
           (timer (apply 'run-with-idle-timer secs repeat fns args))
           (fn `(lambda (&rest args)
                  (if (not (buffer-live-p ,(current-buffer)))
                      (cancel-timer ,timer)
                    (with-current-buffer ,(current-buffer)
                      (apply (function ,function) args))))))
      (fset fns fn)
      fn))

  ;; Matches the headings `org-datetree-find-create-entry' generates.
  (defconst --org-datetree-heading-rx
    (rx bos (= 4 digit)
        (? "-" (= 2 digit) (? "-" (= 2 digit)) " " (+ alpha))
        eos))

  (defvar --org-agenda-breadcrumb-max-width 20
    "Each breadcrumb longer than this gets truncated with an ellipsis.")

  (defun --org-agenda-breadcrumbs-sans-datetree ()
    "Like %b in `org-agenda-prefix-format', minus datetree ancestors."
    ;; %(...) ignores the `?' and separator modifiers, so append our own.
    (if-let* (((derived-mode-p 'org-mode))
              (truncate-string-ellipsis "...")
              (path (mapcar (lambda (h)
                              (truncate-string-to-width
                               h --org-agenda-breadcrumb-max-width nil nil t))
                            (cl-remove-if (lambda (h) (string-match-p --org-datetree-heading-rx h))
                                          (org-get-outline-path)))))
        (concat (org-format-outline-path path most-positive-fixnum nil
                                         org-agenda-breadcrumbs-separator)
                org-agenda-breadcrumbs-separator)
      ""))
  :config
  (with-eval-after-load 'evil-org-agenda
    (evil-org-agenda-set-keys))
  (with-eval-after-load 'tab-bar
    (general-define-key
     :keymaps 'org-agenda-mode-map
     :states '(motion)
     "g t" 'tab-bar-switch-to-next-tab
     "g T" 'tab-bar-switch-to-prev-tab))

  (defun --consult-org-agenda-capture ()
    "Overrides `org-agenda-add' with a more consult-like interface"
    (interactive)
    (call-interactively '--org-capture-completing-read))
  (advice-add 'org-agenda-capture :override #'--consult-org-agenda-capture)

  ;; override `org-agenda-diary-entry' to use `org-roam'
  (general-define-key
   :keymaps 'org-agenda-mode-map
   :states '(motion)
   "i" #'(lambda () (interactive)
           (require 'org-roam)
           (--org-roam-dailies-today))))

(with-eval-after-load 'org-agenda
  (add-to-list 'org-agenda-files "~/TODO.org"))

(with-eval-after-load 'config-evil-helpers
  (defun --open-todo ()
    (interactive)
    (require 'org-datetree)
    (find-file "~/TODO.org")
    (org-datetree-find-date-create
     (calendar-current-date)
     (widen)))
  (--evil-define-splits "day" #'--open-todo)
  (--evil-define-splits "nf" #'--open-todo)

  (with-eval-after-load 'consult
    (defun --find-in-todo ()
      (interactive)
      (find-file "~/TODO.org")
      (consult-line))
    (--evil-define-splits "fn" #'--find-in-todo)))

;; https://github.com/alphapapa/org-super-agenda
(use-package org-super-agenda
  :after org-agenda
  :commands org-super-agenda-mode
  :hook (org-agenda-mode-hook . org-super-agenda-mode)
  :general
  (org-super-agenda-mode-map
   "g t" nil
   "g T" nil)
  :custom
  (org-super-agenda-groups
   '((:auto-todo t :order 50)))
  ;; '((:name "Blockers"
  ;;    :todo "WAIT")
  ;;   (:name "To Do"
  ;;    :todo "TODO")))
  ;; (:name "Personal Work"
  ;;  :tag "personal"
  ;;  :and (:not (:habit t)))
  ;; (:name "Habits"
  ;;  :habit t)))
  ;; (:name "Unscheduled Work"
  ;;  :not (:scheduled t))))
  :custom-face
  (org-super-agenda-header
   ((default . (:foreground unspecified
                :inherit sol-foreground))))
  :config
  ;; don't let org-super-agenda override evil bindings
  ;; https://github.com/codygman/doom-emacs-literate-config/commit/bcd6ee115db58d12a05ff4aa9ba60f96d87b81ba
  (setq org-super-agenda-header-map (make-sparse-keymap)))

(use-package org-src
  :after org
  :ensure nil
  :init
  (defun my-evil-org-src-save-exit ()
    (interactive)
    (org-edit-src-save)
    (org-edit-src-exit))
  :general
  (org-src-mode-map
   [remap evil-write] 'org-edit-src-save
   ;; doesn't seem to be working, the saving part at least
   [remap evil-save-and-close] #'my-evil-org-src-save-exit
   ;; doesn't seem to be working, the saving part at least
   [remap evil-save-modified-and-close] #'my-evil-org-src-save-exit
   [remap evil-quit] 'org-edit-src-abort))

(use-package org-habit
  :ensure nil
  :after org
  :custom
  ;; default 40 overwrites agenda headlines
  (org-habit-graph-column 80)
  (org-habit-show-habits-only-for-today t)
  :custom-face
  ;; Neutral intensity ramp from the palette; future days one step lighter.
  ;; `sol-foreground-i' keeps graph glyphs legible on inverted backgrounds.
  (org-habit-clear-face
   ((default . (:inherit (sol-light-foreground sol-superlight-background)))))
  (org-habit-clear-future-face
   ((default . (:inherit (sol-light-foreground sol-superlight-background)))))
  (org-habit-ready-face
   ((default . (:underline t
                :inherit (sol-strong-foreground sol-superlight-background)))))
  (org-habit-ready-future-face
   ((default . (:inherit sol-superlight-background))))
  (org-habit-alert-face
   ((default . (:inherit (sol-strong-foreground sol-superlight-background)))))
  (org-habit-alert-future-face
   ((default . (:inherit (sol-strong-foreground sol-superlight-background)))))
  (org-habit-overdue-face
   ((default . (:inherit (sol-strong-foreground sol-superlight-background)))))
  (org-habit-overdue-future-face
   ((default . (:inherit (sol-strong-foreground sol-superlight-background))))))

(use-package ob-core
  :ensure nil
  :after org
  :custom
  (org-babel-hash-show-time t)
  :hook
  (org-babel-after-execute-hook . --ob-stamp-result)
  :init
  (defun --ob-stamp-result ()
    (require 'ob-core)
    (let ((info (org-babel-get-src-block-info 'no-eval)))
      (when (and info (not (equal "no" (cdr (assq :stamp (nth 2 info))))))
        (when-let* ((res (org-babel-where-is-src-block-result)))
          (save-excursion
            (goto-char res)
            (forward-line)
            (insert (format-time-string "#+attr_timestamp: %F %T %Z\n"))))))))

(use-package ob-async
  :after org
  :config
  ;; Hand sql blocks a tag equal to their #+RESULTS placeholder, so
  ;; `--org-sql-cancel' can find the backend from the buffer alone.
  (defun --ob-async-tag-sql (f orig-fun &optional arg info params)
    (if (not (equal "sql" (car (or info (org-babel-get-src-block-info 'no-eval)))))
        (funcall f orig-fun arg info params)
      (let ((tag (ob-async--generate-uuid)))
        (cl-letf (((symbol-function 'ob-async--generate-uuid) (lambda () tag)))
          (funcall f orig-fun arg info (cons (cons :ob-async-tag tag) params))))))
  (advice-add 'ob-async-org-babel-execute-src-block :around #'--ob-async-tag-sql)
  ;; Runs in the child, whose error buffer nobody sees: make a failed
  ;; sql block's stderr its result. Quoted so it survives print/read.
  (add-hook 'ob-async-pre-execute-src-block-hook
            '(lambda ()
               (defvar --ob-async-error nil)
               (advice-add 'org-babel-eval-error-notify :override
                           (lambda (code stderr)
                             ;; exit 0 with stderr is just psql NOTICEs
                             (unless (eql code 0)
                               (setq --ob-async-error
                                     (format "exit %s\n%s" code stderr)))))
               (advice-add 'org-babel-execute:sql :around
                           (lambda (f body params)
                             (let* ((tag (cdr (assq :ob-async-tag params)))
                                    (result
                                     (funcall
                                      f
                                      (if (and tag (member (cdr (assq :engine params))
                                                           '("postgresql" "postgres")))
                                          ;; QUIET hides the SET tag from the output
                                          (format "\\set QUIET on\nset application_name = '%s';\n%s"
                                                  tag body)
                                        body)
                                      params)))
                               (or --ob-async-error result)))))))

(use-package ob-sql
  :ensure nil
  :after org
  :config
  (org-babel-do-load-languages
   'org-babel-load-languages
   (add-to-list 'org-babel-load-languages '(sql . t)))

  ;; Killing the ob-async child leaves the query running server-side,
  ;; so cancel it through a second connection instead.
  (defun --org-sql-cancel ()
    "Cancel the running async postgresql query of the src block at point."
    (interactive)
    (let* ((info (org-babel-get-src-block-info))
           (params (nth 2 info))
           (dir (cdr (assq :dir params)))
           (default-directory (if dir
                                  (file-name-as-directory (expand-file-name dir))
                                default-directory))
           (tag (save-excursion
                  (goto-char (or (org-babel-where-is-src-block-result nil info)
                                 (user-error "No query running for this block")))
                  (forward-line)
                  (org-babel-read-result))))
      (unless (and (stringp tag) (string-match-p "\\`[0-9a-f]\\{32\\}\\'" tag))
        (user-error "No query running for this block"))
      (message "Cancelled: %S"
               (org-babel-execute:sql
                (format "select pid, pg_cancel_backend(pid) from pg_stat_activity where application_name = '%s'"
                        tag)
                params)))))

(use-package ob-http
  :after org
  :config
  (org-babel-do-load-languages
   'org-babel-load-languages
   (add-to-list 'org-babel-load-languages '(http . t))))

(use-package org-fragtog
  :after org
  :ensure (:host github :repo "io12/org-fragtog")
  :hook (org-mode-hook . org-fragtog-mode))

(use-package org-clock
  :ensure nil
  :after (org evil)
  :functions
  (my-org-clocking
   org-clocking-p
   org-clock-out
   org-clock-in
   org-clock-mark-default-task
   org-clock-load
   org-clock-persistence-insinuate)
  :custom
  (org-clock-clocked-in-display 'both)
  ;; (org-clock-persist 'history)
  (org-clock-persist nil)
  (org-clock-mode-line-total 'current)
  (org-clock-out-remove-zero-time-clocks t)
  (org-clock-history-length 35)
  :general
  (:states '(normal)
   :prefix my-default-evil-leader-key
   "c c" 'my-org-clocking
   "c f" 'my-org-goto-clock)
  :init
  (defun my-org-goto-clock ()
    (interactive)
    (require 'org-clock)
    (org-clock-goto (not (org-clocking-p))))
  ;; expanded `(interactive "<!>")'; :ex-bang attached via with-eval-after-load.
  (defun my-org-clocking (&optional bang)
    "Note that adding a ! means you mark the current task as the
  default."
    (interactive (list evil-ex-bang))
    (require 'org-clock)
    (cond
     ((org-clocking-p) (org-clock-out))
     ((and (eq major-mode 'org-mode) (org-at-heading-p))
      (org-clock-in))
     ((string-equal (buffer-name) "*Org Agenda*")
      (org-agenda-clock-in))
     (t (org-clock-in '(4))))
    (when (or bang (not (marker-position org-clock-default-task)))
      (org-clock-mark-default-task)))
  (with-eval-after-load 'evil
    (evil-set-command-properties #'my-org-clocking :ex-bang t))
  (evil-ex-define-cmd "clock" #'my-org-clocking)
  (evil-ex-define-cmd "clocking" #'my-org-goto-clock)
  :config
  (org-clock-persistence-insinuate)
  (org-clock-load))

(use-package org-appear
  :after org
  :ensure (:host github :repo "awth13/org-appear")
  :commands (org-appear-mode)
  :hook (org-mode-hook . org-appear-mode))

(use-package valign
  :ensure (:host github :repo "emacs-straight/valign" :branch "master")
  :if (display-graphic-p)
  :after org
  :hook (org-mode-hook . valign-mode))

;; https://github.com/alphapapa/org-ql
(use-package org-ql
  :after org-super-agenda
  :commands
  (org-ql-search
    org-ql-view
    org-ql-view-sidebar
    org-ql-view-recent-items
    org-ql-sparse-tree))

(use-package verb
  :ensure (:host github :repo "federicotdn/verb")
  :after (org)
  :custom
  (verb-auto-kill-response-buffers t)
  :general
  (org-mode-map
   :states 'normal
   "C-c C-r" verb-command-map)
  :commands (verb-mode))

;; TODO (pangt): make this a transient and disable by default
(use-package literate-calc-mode
  :ensure (:host github :repo "sulami/literate-calc-mode.el" :branch "master")
  :hook
  (org-mode-hook . literate-calc-minor-mode)
  (markdown-mode-hook . literate-calc-minor-mode))

(provide 'config-org)
