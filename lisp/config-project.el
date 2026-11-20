;; -*- lexical-binding: nil; -*-

;; dash is required at compile time so its threading/anaphoric macros
;; (`->>', `-keep', `-->' etc.) expand properly. Without this, the
;; byte-compiler emits them as plain function calls and flags wrong
;; arity for inner calls like `(mapcar FN)' inside `(->> ... mapcar)'.
(eval-when-compile
  (require 'dash    nil t)
  (require 'general nil t)) ;; `general-define-key' is a macro

;; `compile-history' is declared in compile.el, loaded at runtime when
;; the user invokes a compile command.
(defvar compile-history)
;; Bound dynamically by `evil-ex-call-command' while an ex command runs.
(defvar evil-ex-bang)

;; All declared functions are referenced inside `with-eval-after-load'
;; blocks for their respective packages or inside personal helpers loaded
;; on demand, so they're guaranteed to exist at call time.
(declare-function flycheck-list-errors "flycheck")
(declare-function multi-term "multi-term")
(declare-function evil-ex-define-cmd "evil-ex")
(declare-function evil-set-command-property "evil-common")
(declare-function f-touch "f")
(declare-function f-exists-p "f")
(declare-function f-join "f")
(declare-function f-relative "f")
(declare-function refine "refine")
(declare-function consult-goto-line "consult")
(declare-function consult-project-buffer "consult")
(declare-function consult-ripgrep "consult")
(declare-function compilation-buffer-p "compile")
(declare-function kill-compilation "compile")
(declare-function --evil-do-in-split "config-evil-helpers")
(declare-function --evil-define-splits "config-evil-helpers")
(declare-function --multi-vterm-project "config-qol")
(declare-function evil-insert-state "evil-states")
(declare-function --completing-read "config-completions")
(declare-function --consult-todo "config-completions")

;; ;; unload local copy of `project'
;; ;; lisp stolen from https://github.com/progfolio/elpaca/issues/216
;; (cl-defun --elpaca-unload-project (e)
;;   (and (featurep 'project) (unload-feature 'project t))
;;   (elpaca--continue-build e))
;; 
;; (cl-defun --elpaca-build-project ()
;;   (append (butlast (if (file-exists-p (expand-file-name "project" elpaca-builds-directory))
;;                        elpaca--pre-built-steps
;;                      elpaca-default-build-steps))
;;           (list #'--elpaca-unload-project #'elpaca--activate-package)))

(use-package project
  :ensure nil
  ;; :ensure `(project
  ;;           ;; :build ,(--elpaca-build-project)
  ;;           :host github
  ;;           :repo "emacs-straight/project"
  ;;           :branch "master")
  :functions
  (--project-buffer-name-function
   --project-dired-in-vsplit
   --project-dired-in-split
   --project-find-dir-in-vsplit
   --project-find-dir-in-split
   --project-any-command-in-vsplit
   --project-any-command-in-split
   --compile-command-completing-read
   --compile-command-delete
   --project-find-readme)
  :init
  (cl-defun --is-project-p () (project-current))
  (advice-add 'evil-make :before
              #'(lambda (&rest _) (require 'project)))
  :config
  ;; NOTE: no idea why this here is necessary; it gets overwritten otherwise
  (general-define-key
   :keymaps 'project-prefix-map
   "d" 'project-find-dir
   "D" 'project-dired
   "t" '(lambda ()
          (interactive)
          (let ((default-directory (project-root (project-current t))))
            (call-interactively 'gdb))))

  (with-eval-after-load 'compile
    (cl-defun --project-buffer-name-function (mode-name)
      (require 'project)
      (concat "*" (downcase mode-name)
              (if-let* ((project (project-current nil)))
                  (concat "<" (project-name project) ">"))
              "*"))
    (customize-set-variable 'compilation-buffer-name-function
                            #'--project-buffer-name-function))

  (with-eval-after-load 'consult
    (general-define-key
     :keymaps 'project-prefix-map
     "b" 'consult-project-buffer
     "C-c" 'consult-compile-error))

  (with-eval-after-load 'evil
    (cl-defun --project-find-dir-in-split ()
      (interactive)
      (--evil-do-in-split #'project-find-dir :split))
    (cl-defun --project-find-dir-in-vsplit ()
      (interactive)
      (--evil-do-in-split #'project-find-dir :vsplit))

    (cl-defun --project-find-file-in-split ()
      (interactive)
      (--evil-do-in-split #'project-find-file :split))
    (cl-defun --project-find-file-in-vsplit ()
      (interactive)
      (--evil-do-in-split #'project-find-file :vsplit))

    (cl-defun --project-dired-in-split ()
      (interactive)
      (--evil-do-in-split #'project-dired :split))
    (cl-defun --project-dired-in-vsplit ()
      (interactive)
      (--evil-do-in-split #'project-dired :vsplit))

    (general-define-key
     :keymaps 'evil-window-map
     "D v"     #'--project-dired-in-vsplit
     "C-D C-v" #'--project-dired-in-vsplit
     "D s"     #'--project-dired-in-split
     "C-D C-s" #'--project-dired-in-split
     "d v"     #'--project-find-dir-in-vsplit
     "C-d C-v" #'--project-find-dir-in-vsplit
     "d s"     #'--project-find-dir-in-split
     "C-d C-s" #'--project-find-dir-in-split))

  (with-eval-after-load 'evil
    (cl-defun --project-any-command-in-split ()
      (interactive)
      (--evil-do-in-split #'project-any-command :split))
    (cl-defun --project-any-command-in-vsplit ()
      (interactive)
      (--evil-do-in-split #'project-any-command :vsplit))
    (general-define-key
     :keymaps 'evil-window-map
     "V"   #'--project-any-command-in-vsplit
     "C-V" #'--project-any-command-in-vsplit
     "S"   #'--project-any-command-in-split
     "C-S" #'--project-any-command-in-split))

  (with-eval-after-load 'multi-term
    (general-define-key
     :keymaps 'project-prefix-map
     "s" #'(lambda ()
             (interactive)
             (if (file-remote-p (buffer-file-name))
                 (project-shell)
               (multi-term)))))

  ;; (cl-defun --compile-command-completing-read ()
  ;;   (interactive)
  ;;   (require 'dash)
  ;;   (require 'project)
  ;;   (require 'savehist)
  ;;   (let* ((name (project-name (project-current)))
  ;;          (history-name (intern (concat "compile-history-" name))))
  ;;     ;; If variable doesn't exist yet, create it and mark it for persistence.
  ;;     (unless (boundp history-name)
  ;;       (set history-name (list)))
  ;;     (add-to-list 'savehist-additional-variables history-name)
  ;;     (let ((command (--completing-read "Compile command: "
  ;;                                       (eval history-name)))
  ;;           (default-directory (or (project-root (project-current))
  ;;                                  default-directory)))
  ;;       (add-to-history history-name command)
  ;;       (compile command))))

  (cl-defun --compile-command-completing-read ()
    (interactive)
    (require 'project)
    (let ((command (--completing-read
                    "Compile command: "
                    (completion-table-with-metadata
                     compile-history
                     '((category . compile-history)))))
          (default-directory (or (project-root (project-current))
                                 default-directory)))
      (add-to-history 'compile-history command)
      (compile command)))

  (defun --compile-command-delete ()
    (interactive)
    (require 'refine)
    (refine 'compile-history))
  ;; "Finds a compile command and removes it from `compile-history'"
  ;; (interactive)
  ;; (require 'dash)
  ;; (require 'project)
  ;; (let ((command (--completing-read "Delete compile command: "
  ;;                                   compile-history
  ;;                                   :require-match t
  ;;                                   :default-value compile-command)))
  ;;   (when (y-or-n-p (format "Delete command \"%s\"?" command))
  ;;     (setq compile-history (remove command compile-history)))))

  (defun --compile-command-remove (command)
    "Remove COMMAND from `compile-history'."
    (interactive (list (completing-read "Remove compile command: "
                                        compile-history nil t)))
    (setq compile-history (delete command compile-history)))

  (general-define-key
   :keymaps 'project-prefix-map
   "c" #'--compile-command-completing-read)

  (defun --project-find-readme ()
    "Finds and lists all the README (eventually documentation) files "
    (interactive)
    (require 'dash)
    (let* ((case-fold-search t) ; ignore cases
           ;; same reasoning as `--compile-command-completing-read'
           (project-dir (project-root (project-current)))
           (readme-list (->> (project-files (project-current))
                             (-keep (lambda (elem)
                                      (when (string-match-p "readme" elem nil)
                                        elem)))
                             (mapcar #'(lambda (file)
                                         (f-relative file
                                                     project-dir)))))
           (readme (if (eq 1 (length readme-list))
                       (car readme-list)
                     (--completing-read "README: " readme-list
                                        :require-match t
                                        :default-value "README.md")))
           (readme-path (f-join project-dir readme)))
      (unless (f-exists-p readme-path)
        (f-touch readme-path))
      (find-file readme-path)))

  (defun --project-eat ()
    "Open the project's eat terminal, sending it the ex argument if any.
With `!', start a fresh session."
    (interactive)
    (let ((buf (if (project-current)
                   (eat-project evil-ex-bang)
                 (eat nil evil-ex-bang))))
      ;; `eat' restores the caller's buffer before returning.
      (with-current-buffer buf
        (evil-insert-state)
        ;; Eat only drags point along with output when it sits on
        ;; the cursor.
        (goto-char (eat-term-display-cursor eat-terminal))
        (when (length> evil-ex-argument 0)
          (eat-term-send-string eat-terminal
                                (concat evil-ex-argument "\r"))))
      (evil-insert-state)
      (goto-char (point-max))))

  (defun --find-file-at-point-or-project ()
    "Like `find-file-at-point', but prompt via `project-find-file'
(or `find-file' outside a project) when ffap guesses nothing.
`project-find-file' offers the name at point as its default (M-n),
so bare names in project subdirectories stay one key away."
    (interactive)
    (require 'ffap)
    ;; Otherwise a missing "foo.el:10" gets a "/" prepended and reads as
    ;; remote host "foo.el", so the fallback never runs.  Explicit TRAMP
    ;; names ("/ssh:host:path") still match `ffap-ftp-regexp'.
    (let ((ffap-ftp-sans-slash-regexp nil))
      (if (ffap-guesser) (find-file-at-point)
        (--find-file-maybe-in-project))))

  (defun --find-file-at-point-with-line-or-project ()
    "Like `evil-find-file-at-point-with-line', but fall back like
`--find-file-at-point-or-project', then go to the line at point."
    (interactive)
    (require 'ffap)
    ;; See `--find-file-at-point-or-project'.
    (let ((ffap-ftp-sans-slash-regexp nil))
      (if (ffap-file-at-point) (evil-find-file-at-point-with-line)
        (let ((pos (--ffap-line-at-point)))
          (--find-file-maybe-in-project)
          (when pos
            (goto-char (point-min))
            (forward-line (1- (car pos)))
            (when (cdr pos)
              (move-to-column (1- (cdr pos)))))))))

  (defun --ffap-line-at-point ()
    "Return (LINE . COLUMN) from \"path:L[:C]\" or \"path(L[,C])\" at
point, as `evil-find-file-at-point-with-line' parses it.  COLUMN may
be nil."
    (let ((s (ffap-string-at-point))
          (num (lambda (n str) (and (match-beginning n)
                                    (string-to-number (match-string n str))))))
      (cond ((string-match ":\\([0-9]+\\)\\(?::\\([0-9]+\\)\\)?\\'" s)
             (cons (funcall num 1 s) (funcall num 2 s)))
            ((save-excursion
               (goto-char (cadr ffap-string-at-point-region))
               (looking-at "(\\([0-9]+\\)\\(?:,\\([0-9]+\\)\\)?)"))
             (cons (funcall num 1 nil) (funcall num 2 nil))))))

  (defun --find-file-maybe-in-project ()
    (if (project-current) (project-find-file)
      (command-execute #'find-file)))

  (with-eval-after-load 'evil
    (evil-set-command-property #'--find-file-at-point-or-project :jump t)
    (evil-set-command-property #'--find-file-at-point-with-line-or-project :jump t)
    (evil-global-set-key 'normal (kbd "g f") #'--find-file-at-point-or-project)
    (evil-global-set-key 'normal (kbd "g F") #'--find-file-at-point-with-line-or-project)
    (evil-set-command-property #'project-find-file :jump t)
    (evil-set-command-property #'project-dired :jump t)
    (evil-set-command-property #'project-find-dir :jump t)
    ;; (evil-ex-define-cmd "pss" #'project-async-shell-command))
    (evil-ex-define-cmd "pss" #'(lambda () (interactive)
                                  (if (project-current)
                                      (command-execute #'project-async-shell-command)
                                    (command-execute #'async-shell-command))))
    (evil-ex-define-cmd "psh" "pss"))

  (with-eval-after-load 'config-evil-helpers
    (--evil-define-splits "fd" #'(lambda () (interactive)
                                   (if (project-current) (project-find-file)
                                     (command-execute #'find-file))))
    (--evil-define-splits "fdn" #'(lambda () (interactive)
                                    (if (project-current) (project-find-file)
                                      (command-execute #'find-file))
                                    (consult-goto-line)))
    (--evil-define-splits "fdd" #'(lambda () (interactive)
                                    (if (project-current) (project-find-dir)
                                      (command-execute #'dired))))
    (--evil-define-splits "readme" #'--project-find-readme)
    (--evil-define-splits "pff" #'project-find-file)
    (--evil-define-splits "pd" #'project-dired)
    (--evil-define-splits "pdd" #'project-find-dir)
    (--evil-define-splits "pp" #'(lambda () (interactive)
                                   (dired
                                    (if (bound-and-true-p project-prompter)
                                        (funcall project-prompter)
                                      (project-prompt-project-dir)))))
    (when (eq system-type 'windows-nt)
      (evil-ex-define-cmd "ps" #'project-shell))
    ;;   (--evil-define-splits "ps" #'--multi-vterm-project)
    ;;   (--evil-define-splits "ss" "ps"))
    (evil-ex-define-cmd "pc" #'--compile-command-completing-read)
    (evil-ex-define-cmd "pcd" #'--compile-command-delete)
    (with-eval-after-load 'refine
      (evil-ex-define-cmd "pcd" #'(lambda ()
                                    (interactive)
                                    (refine 'compile-history))))
    (evil-ex-define-cmd "pck" #'kill-compilation)
    (--evil-define-splits "pcb"
                          #'(lambda () (interactive)
                              (let ((buf (cl-find-if
                                          #'compilation-buffer-p
                                          (project-buffers (project-current)))))
                                (if buf
                                    (project-switch-to-buffer buf)
                                  (message "No project compilation buffer detected.")))))
    (evil-ex-define-cmd "pcc" #'(lambda ()
                                  (interactive)
                                  (let* ((dir (project-root (project-current)))
                                         (default-directory dir)
                                         (compilation-directory dir))
                                    (recompile))))

    (with-eval-after-load 'consult
      (evil-set-command-property #'consult-project-buffer :jump t)
      (--evil-define-splits "pb" #'consult-project-buffer)
      (evil-ex-define-cmd "pr" #'consult-ripgrep))
    (evil-ex-define-cmd "pbc" #'project-kill-buffers)

    (with-eval-after-load 'consult-todo
      (--evil-define-splits "pt" #'--consult-todo))

    (with-eval-after-load 'flycheck
      (evil-ex-define-cmd "pe" #'flycheck-list-errors))

    ;; Lifted out of the (now-disabled) projectile `use-package' body.
    ;; `fb' switches buffers within the current project; `ps' opens (or
    ;; surfaces) a project-scoped terminal, mirroring the previous
    ;; `projectile-run-vterm' behavior via `multi-vterm-project'.
    (--evil-define-splits "fb" #'project-switch-to-buffer)
    ;; (--evil-define-splits "ps"
    ;;                       #'(lambda () (interactive)
    ;;                           (cond
    ;;                            ((derived-mode-p 'eat-mode)
    ;;                             (delete-window))
    ;;                            (t
    ;;                             (if (project-current)
    ;;                                 (--multi-vterm-project)
    ;;                               (vterm))
    ;;                             (evil-insert-state)
    ;;                             (goto-char (point-max))))))
    (--evil-define-splits "ps" #'--project-eat :bang t)

    (with-eval-after-load 'ghostel
      (defun --maybe-ghostel-project ()
        (interactive)
        (if (project-current)
            (ghostel-project evil-ex-bang)
          (ghostel evil-ex-bang)))
      (--evil-define-splits "ps" #'--maybe-ghostel-project :bang t))

    (--evil-define-splits "ss" "ps")
    (--evil-define-splits "sh" "ps"))

  (with-eval-after-load 'rg
    (with-eval-after-load 'evil
      (evil-ex-define-cmd "rp" 'rg-project))

    (general-define-key
     :keymaps 'project-prefix-map
     "g" 'rg-project
     "G" 'rg-project)))

;; (with-eval-after-load 'transient
;;   (transient-define-prefix --my-project-hotkeys ()
;;     "Project related convenience bindings."
;;     [:description (lambda ()
;;                     (format "Project: %s\n"
;;                             (project-name (project-current))))
;;      ["Find"
;;       ("f f" "Find file" project-find-file)
;;       ("f d" "Directory" project-find-dir)]])
;;   (with-eval-after-load 'evil
;;     (evil-ex-define-cmd "pp" #'--my-project-hotkeys)))

(defconst --jira-regex (rx (one-or-more upper) "-" (one-or-more digit)))

(cl-defun --find-jira-ticket-in-line ()
  "Find all JIRA IDs in the line."
  (require 'thingatpt)
  (let ((jira-regex --jira-regex)
        (matches '()))
    (save-excursion
      (beginning-of-line)
      (while (re-search-forward jira-regex (line-end-position) t)
        (add-to-list 'matches (substring-no-properties (match-string 0))
                     :append)))
    (cond
     ((length= matches 0) nil)
     ((length= matches 1) (car matches))
     (t (let ((orderless-matching-styles '(orderless-literal)))
          (--completing-read "Jira ID: " matches
                             :require-match t))))))

(use-package projectile
  :disabled t ;; superseded by `project.el' + `vc-jj' for jj-workspace awareness.
  ;; Flip `:disabled' back off and re-enable the lifted bindings below to
  ;; restore projectile.
  :ensure (:host github :repo "bbatsov/projectile" :branch "master")
  :after (config-evil-helpers)
  :custom
  (projectile-ignored-project-function #'file-remote-p)
  :config
  (define-advice projectile-project-root
      (:before-while (&optional dir) --ignore-remotes)
    "Skip caring about remote projects as projectile functions super
slowly over TRAMP."
    (not (file-remote-p (or dir default-directory))))

  ;; makes things veeeeeeeeeeery slow
  (remove-hook 'dired-before-readin-hook
               #'projectile-track-known-projects-find-file-hook)

  (projectile-mode)

  (evil-set-command-property #'projectile-find-file :jump t)
  (evil-set-command-property #'projectile-dired :jump t)
  (evil-set-command-property #'projectile-find-dir :jump t)
  (evil-set-command-property #'projectile-switch-to-buffer :jump t)

  (--evil-define-splits "fd"  #'projectile-find-file)
  ;; (with-eval-after-load 'consult-omni
  ;;   (--evil-define-splits "fd"  #'--consult-omni-project-find)
  (--evil-define-splits "fdd" #'projectile-find-dir)
  (--evil-define-splits "fb"  #'projectile-switch-to-buffer)
  (--evil-define-splits "pd"  #'projectile-dired)

  (--evil-define-splits "pp" #'projectile-switch-project)
  ;; (--evil-define-splits "ps" #'(lambda () (interactive)
  ;;                                 (cond
  ;;                                  ((derived-mode-p '(vterm-mode eat-mode))
  ;;                                   (delete-window))
  ;;                                  ((featurep 'vterm)
  ;;                                   (if (projectile-project-root)
  ;;                                       (projectile-run-vterm)
  ;;                                     (if (featurep 'multi-vterm)
  ;;                                         (multi-vterm)
  ;;                                       (vterm))))
  ;;                                  ((featurep 'eat)
  ;;                                   (if (projectile-project-root)
  ;;                                       (projectile-run-eat)
  ;;                                     (eat))))))
  (--evil-define-splits "ps" #'(lambda () (interactive)
                                 (require 'vterm)
                                 (cond
                                  ((derived-mode-p 'eat-mode)
                                   (delete-window))
                                  (t
                                   (if (projectile-project-root)
                                       ;; (projectile-run-eat)
                                       (projectile-run-vterm)
                                     ;; (eat)
                                     (vterm))
                                   (evil-insert-state)
                                   (goto-char (point-max))))))
  (--evil-define-splits "ss" "ps")

  (with-eval-after-load 'compile
    (cl-defun --projectile-buffer-name-function (mode-name)
      (concat "*" (downcase mode-name)
              (if-let* ((name (projectile-project-name)))
                  (concat "<" name ">"))
              "*"))
    (customize-set-variable 'compilation-buffer-name-function
                            #'--projectile-buffer-name-function))

  (cl-defun --projectile-compile-command-completing-read ()
    (interactive)
    (let ((command (--completing-read "Compile command: "
                                      compile-history))
          (default-directory (or (projectile-project-root)
                                 default-directory)))
      (add-to-history 'compile-history command)
      (compile command)))
  (evil-ex-define-cmd "pc" #'--projectile-compile-command-completing-read))


(provide 'config-project)
