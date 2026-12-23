;; -*- lexical-binding: nil; -*-

;; jj (Jujutsu) integration: vc-jj and its local patches, consult-jj
;; transients, `:jj' ex command, `.jjdescription' editing, snapshot on
;; save.  Split out of config-git.el.

(require 'use-package)
(eval-when-compile (when (locate-library "transient")
                     (let ((after-load-alist nil)
                           (after-load-functions nil))
                       (require 'transient))))
(eval-when-compile (when (locate-library "evil")
                     (let ((after-load-alist nil)
                           (after-load-functions nil))
                       (require 'evil)))) ;; evil-define-command, etc.

(declare-function --evil-async-jj-command "config-jj")
(declare-function --evil-jj "config-jj")
(declare-function vc-jj-root "vc-jj")
(declare-function vc-jj-working-revision "vc-jj")
(declare-function vc-jj--process-lines "vc-jj")

(eval-when-compile (require 'general nil t)) ;; `general-define-key' macro

(declare-function markdown-mode "markdown-mode")

(use-package vc-jj
  :ensure (:host github :repo "emacs-straight/vc-jj" :branch "master"))

(defvar --vc-jj--recovering nil
  "Dynamic guard preventing recursive auto-recovery in the stale-workspace
advice on `vc-jj--call'.")

(define-advice vc-jj--call
    (:around (orig-fn infile buffer &rest args) auto-update-stale)
  "Recover from a stale jj workspace.
When ORIG-FN exits non-zero and stderr contains the \"working copy is
stale\" marker, run `jj workspace update-stale' once in
`default-directory' and retry.  Other failures pass through."
  (if (or --vc-jj--recovering
          (not (equal buffer '(t nil)))
          (and (member "workspace" args) (member "update-stale" args)))
      (apply orig-fn infile buffer args)
    (let* ((stderr-file (make-temp-file "vc-jj-stderr-"))
           (status (apply orig-fn infile (list t stderr-file) args)))
      (unwind-protect
          (if (or (zerop status)
                  (not (with-temp-buffer
                         (insert-file-contents stderr-file)
                         (re-search-forward "working copy is stale" nil t))))
              status
            (let ((--vc-jj--recovering t))
              (message "stale workspace at %s; running `jj workspace update-stale'"
                       default-directory)
              (call-process vc-jj-program nil nil nil
                            "workspace" "update-stale")
              (apply orig-fn infile buffer args)))
        (ignore-errors (delete-file stderr-file))))))

(use-package majutsu
  :disabled t
  ;; majutsu is pretty much a ripoff of magit, so much so that it
  ;; currently still uses magit faces
  :after (magit config-evil-helpers)
  :ensure (:host github :repo "0WD0/majutsu" :branch "main")
  :commands (majutsu majutsu-annotate-addition)
  :general
  (majutsu-annotate-read-only-mode-map
   :states 'normal
   "RET" #'majutsu-annotate-show-commit
   "q"   #'majutsu-annotate-quit
   "b"   #'majutsu-annotate-addition)
  :custom-face
  (majutsu-annotate-highlight
   ((default . (:foreground unspecified
                :background unspecified
                :inherit sol-superlight-background)))))

;; (evil-ex-define-cmd "bl[ame]" #'(lambda ()
;;                                   (interactive)
;;                                   (require 'magit)
;;                                   (majutsu-annotate-addition))))

;; (use-package jj-mode
;;   :after evil
;;   :ensure (:host github :repo "bolivier/jj-mode.el" :branch "main")
;;   :commands jj-log
;;   :init
;;   ;; this parsing fucks up sometimes. I don't know where the json
;;   ;; parsing breaks
;;   (evil-ex-define-cmd "jj" #'jj-log)
;;   :general
;;   (jj-mode-map
;;    :states 'normal
;;     "."   #'jj-goto-current
;;     "gr"  #'jj-log-refresh
;;     "c"   #'jj-commit
;;     "e"   #'jj-edit-changeset
;;     "u"   #'jj-undo
;;     "s"   #'jj-squash-transient
;;     "c"   #'jj-commit
;;     "d"   #'jj-describe
;;     "a"   #'jj-abandon
;;     "RET" #'jj-enter-dwim
;;     "r"   #'jj-rebase-transient
;;     "G"   #'jj-git-transient
;;     "D"   #'jj-diff
;;     "E"   #'jj-diffedit-emacs
;;     "M"   #'jj-diffedit-smerge
;;     "?"   #'jj-mode-transient))

(with-eval-after-load 'with-editor
  (add-to-list 'with-editor-server-window-alist
               '("\\.jjdescription\\'" . switch-to-buffer)))

(defface --jj-comment-line
  `((default . (:slant unspecified
                :extend t
                :inherit font-lock-comment-face)))
  ""
  :group 'personal)

(cl-defun --maybe-rebind-with-editor-keys-if-jjdescription ()
  "When editing `.jjdescription' files, do the following:"
  (when (string-equal (file-name-extension (buffer-file-name))
                      "jjdescription")
    (general-define-key
     :keymaps 'local
     :states 'normal
     [remap evil-save-and-close]          #'with-editor-finish
     [remap evil-save-modified-and-close] #'with-editor-finish
     [remap evil-quit]                    #'with-editor-cancel
     "C-c C-c"                            #'with-editor-finish
     "C-c C-k"                            #'with-editor-cancel)

    (with-eval-after-load 'display-fill-column-indicator
      (display-fill-column-indicator-mode))

    ;; (require 'git-commit nil t)
    ;; (with-eval-after-load 'git-commit
    ;;   (git-commit-setup-font-lock))

    (markdown-mode)

    ;; since this is a JJ buffer we can do some font-locking
    (font-lock-add-keywords
     nil
     `((,(rx line-start "JJ:" (0+ not-newline)) . '--jj-comment-line)
       (,(rx buffer-start (not (any "JJ: ")) (0+ not-newline)) . 'sol-strong-foreground)))

    ;; strip leading JJ: comment line so it doesn't interfere with
    ;; aggressive-fill-paragraph-mode
    (save-excursion
      (goto-char (point-min))
      (when (looking-at (rx "JJ:" (0+ not-newline) "\n"))
        (replace-match "")))

    ;; bit of a hack, but turn on aggressive fill paragraph here,
    ;; since we're going to be typing a commit message
    (when (fboundp 'aggressive-fill-paragraph-mode)
      (aggressive-fill-paragraph-mode))))

(add-hook 'find-file-hook #'--maybe-rebind-with-editor-keys-if-jjdescription)

(with-eval-after-load 'evil
  (defvar --jj-command-history nil)

  ;; From ex, ARGS is the ex argument; from `config-jj-transient' (or M-x),
  ;; prompt for it.
  (defun --evil-async-jj-command (&optional args)
    (interactive (list (if evil-called-from-ex-p
                           evil-ex-argument
                         (read-string "jj " nil '--jj-command-history))))
    (let* ((args (or args ""))
           (command (string-trim (concat "jj " args)))
           (buffer-name (if-let* ((project (project-current nil)))
                            (format "*%s <%s>*" command (project-root project))
                          (format "*%s*" command)))
           ;; `compile' so `g' reruns.  --no-pager rather than PAGER=cat:
           ;; ghostel-compile forces PAGER= and ui.pager falls back to less
           ;; on empty, and a recompile would drop a let-bound environment.
           ;; Editors are `false' so interactive subcommands fail instead
           ;; of hanging in the non-interactive compile buffer.
           (run (string-trim
                 (concat "jj --no-pager"
                         " --config 'ui.editor=\"false\"'"
                         " --config 'ui.diff-editor=\"false\"'"
                         " --config 'ui.merge-editor=\"false\"' "
                         args))))
      (add-to-history 'compile-history run)
      (compilation-start run nil (lambda (_) buffer-name))))
  (evil-set-command-property #'--evil-async-jj-command :ex-arg t)

  ;; `:jj ARGS' runs ARGS directly; bare `:jj' opens the menu of the jj
  ;; subcommands (autoloaded below).
  ;; Expanded `(interactive "<a>")'; :ex-arg attached below.
  (defun --evil-jj (&optional args)
    (interactive (list (when evil-called-from-ex-p evil-ex-argument)))
    (if (string-empty-p (string-trim (or args "")))
        (call-interactively #'config-jj-transient)
      (--evil-async-jj-command args)))
  (evil-set-command-property #'--evil-jj :ex-arg t)
  (evil-ex-define-cmd "jj" #'--evil-jj)
  (evil-ex-define-cmd "j" "jj"))

;; stolen from https://github.com/tim-janik/jj-fzf/blob/trunk/contrib/jj-undirty.el
;; == jj-undirty ==
;; Update JJ repo after saving a buffer

(defun jj-undirty()
  "Execute `jj status' to snapshot the current repository.
This function checks if the current buffer resides in a JJ repository,
and if so executes `jj status' while logging the command output to
the `*jj-undirty*' buffer.
This function is most useful as hook, to frequently snapshot the
workgin copy and update the JJ op log after files have been modified:
  (add-hook \\='after-save-hook \\='jj-undirty)"
  (interactive)
  (when (locate-dominating-file "." ".jj")          ; detect JJ repo
    (progn
      (let ((process-connection-type nil))          ; use a pipe instead of a pty
        ;; (message "jj-undirty: after-save-hook: %s" (buffer-file-name))
        (start-process "jj status" nil         ; asynchronous snapshotting
                       "jj" "--no-pager" "status" "--color=never")))))

(when (executable-find "jj")
  ;; Detect JJ repo and snapshot on every save
  (add-hook 'after-save-hook 'jj-undirty)
  (require 'config-jj-blame-mode)
  (require 'config-jj-todo)
  (require 'config-jj-git-link)
  ;; [SLOP] Autoloaded: elpaca has not activated transient yet at this point.
  (autoload 'config-jj-transient "config-jj-transient" nil t)
  (autoload 'config-jj-transient-file-dispatch "config-jj-transient" nil t)
  (with-eval-after-load 'evil
    (evil-ex-define-cmd "jf" #'config-jj-transient-file-dispatch))
  (with-eval-after-load 'ol
    (require 'config-jj-org-link)))

(with-eval-after-load 'project
  ;; Detect `.jj' roots as projects regardless of whether a VC backend
  ;; for jj is available — without a backend `project-files' falls back
  ;; to a directory walk, which is still better than no project at all.
  (add-to-list 'project-vc-extra-root-markers ".jj"))

;; Only advertise `JJ' to `project-try-vc--search' when `vc-jj' is
;; actually loaded; the alist would otherwise claim a backend that
;; does not exist in `vc-handled-backends'.
(with-eval-after-load 'vc-jj
  (with-eval-after-load 'project
    (add-to-list 'project-vc-backend-markers-alist '(JJ . ".jj"))))

;;; vc-jj local patches
;;
;; `conflicted-files' and `mark-resolved' are missing from vc-jj upstream
;; (stubs exist but bodies are empty); `vc-jj--deduce-state-from-diff-types'
;; is present but signals on resolved conflicts.  These definitions win only
;; until the next elpaca update pulls a version that fixes them upstream — at
;; that point, compare and drop whichever is no longer needed.

(with-eval-after-load 'vc-jj

  ;; Upstream's `cond' only accepts ?C in the *after* position, so the three
  ;; codes for a RESOLVED conflict — "CF", "CL", "CG" (conflict before, plain
  ;; file/symlink/submodule after) — fall through to its error branch and
  ;; signal "vc-jj: Unexpected diff types string: CF".  That breaks
  ;; `vc-jj-state' and hence the mode line for any file whose conflict the
  ;; user just fixed.  A was-conflict-now-isn't file is simply `edited'.
  (defun vc-jj--deduce-state-from-diff-types (diff-types)
    "Return the file state deduced from DIFF-TYPES.
DIFF-TYPES is nil or a two-character string from \"jj diff --types\",
where each character is one of `-FLCG' (absent, file, symlink, conflict,
git submodule)."
    (when diff-types
      (let ((before (aref diff-types 0))
            (after (aref diff-types 1)))
        (cond ((eq ?C after) 'conflict)
              ((eq ?- before) 'added)
              ((eq ?- after) 'removed)
              ;; ?C included in the before-set: a resolved conflict.
              ((and (memq before '(?F ?L ?G ?C))
                    (memq after  '(?F ?L ?G)))
               'edited)
              (t (error "vc-jj: Unexpected diff types string: %s" diff-types))))))

  ;; Upstream passes nil as the file argument to `vc-jj--process-lines', which
  ;; then resolves the repo root from the *caller's* `default-directory' rather
  ;; than from FILE.  Mode-line redisplay routinely happens while
  ;; `default-directory' points elsewhere (another project's buffer, a dired
  ;; buffer, M-x from $HOME), so jj either runs in the wrong repo and exits 1
  ;; — "Vc-jj: 'jj' exited with status 1" — or, outside any repo, `vc-jj-root'
  ;; returns nil and the let-binding signals (wrong-type-argument stringp nil).
  ;; Binding `default-directory' to the file's own root fixes both.
  (defun vc-jj-mode-line-string (file)
    "Return a mode line string and tooltip for FILE."
    (let ((default-directory (or (vc-jj-root file) default-directory)))
      (pcase-let* ((long-rev (vc-jj-working-revision file))
                   (`(,short-rev ,description)
                    (vc-jj--process-lines
                     nil "log" "--no-graph" "-r" long-rev
                     "-T" "self.change_id().shortest() ++ '\n' ++ description.first_line() ++ '\n'"))
                   (def-ml (vc-default-mode-line-string 'JJ file))
                   (help-echo (get-text-property 0 'help-echo def-ml))
                   (face (get-text-property 0 'face def-ml)))
        (propertize (concat (substring def-ml 0 3) short-rev)
                    'face face
                    'help-echo (concat help-echo
                                       "\nCurrent change: " long-rev
                                       " (" description ")")))))

  ;; `vc-find-conflicted-file' (M-x vc-find-conflicted-file) calls this method.
  ;; `jj resolve --list' exits non-zero with "No conflicts found" when clean, so
  ;; we must catch that error.  Paths are separated from the conflict description
  ;; by two or more spaces — handle paths with internal spaces correctly.
  (defun vc-jj-conflicted-files (dir)
    "Return the list of files with unresolved conflicts under DIR."
    (let ((default-directory (vc-jj-root dir)))
      (mapcar
       (lambda (line)
         (expand-file-name (car (split-string line "  +" t))))
       (ignore-errors
         (vc-jj--process-lines nil "resolve" "--list")))))

  ;; `vc-next-action' / `vc-mark-resolved' calls this after the user has
  ;; edited a conflicted file.  jj resolves conflicts implicitly on snapshot;
  ;; running any jj command (here `jj status') forces a snapshot so that the
  ;; resolved state is visible to subsequent `vc-jj-state' calls.
  (defun vc-jj-mark-resolved (files)
    "Snapshot the working copy so resolved conflicts in FILES are recorded."
    (let ((default-directory (vc-jj-root
                              (or (car-safe files) default-directory))))
      (vc-jj--process-lines nil "status")))

  ;; `vc-call-backend' memoises per-method dispatch in (get 'JJ 'vc-functions).
  ;; If vc-jj loaded before these defuns existed, the cache holds a stale nil
  ;; entry.  Evict both so the next call picks up the real implementations.
  (dolist (--m (list 'conflicted-files 'mark-resolved 'mode-line-string))
    (put 'JJ 'vc-functions
         (delq (assoc --m (get 'JJ 'vc-functions))
               (get 'JJ 'vc-functions)))))

;; (use-package consult-jj
;;   :ensure (:host github :repo "lanceberge/consult-jj")
;;   :if (executable-find "jj")
;;   :after (evil)
;;   :init
;;   (evil-ex-define-cmd "fjj" #'consult-jj-revision)
;;   :config
;;   (require 'transient)
;;   (require 'ansi-color)

;;   (defun --jj-log-string ()
;;     "Return colourised `jj log' output for the transient header."
;;     (with-temp-buffer
;;       (process-file "jj" nil t nil "log" "--limit" "15" "--reversed"
;;                     "--color=always" "--no-pager")
;;       ;; `face', not `font-lock-face': the menu buffer has no font-lock.
;;       (let ((ansi-color-apply-face-function
;;              (lambda (beg end face)
;;                (when face (put-text-property beg end 'face face)))))
;;         (ansi-color-apply-on-region (point-min) (point-max)))
;;       (string-trim-right (buffer-string))))

;;   ;; Sub-panels for consult-jj command families.  Placement variants
;;   ;; (`consult-jj-new-after', `-rebase-onto', `-commit-duplicate-before',
;;   ;; ...) are omitted: the base commands already prompt for placement.
;;   ;; Target-only actions (`consult-jj-split', `consult-jj-squash',
;;   ;; `consult-jj-diff-show', ...) need a candidate set, so they belong to
;;   ;; embark rather than here.
;;   (transient-define-prefix --jj-bookmark ()
;;     ["jj bookmarks"
;;      ("b" "Browse" consult-jj-bookmark)
;;      ("s" "Set" consult-jj-bookmark-set)
;;      ("m" "Move" consult-jj-bookmark-move)
;;      ("a" "Advance" consult-jj-bookmark-advance)
;;      ("p" "Push" consult-jj-bookmark-push)
;;      ("d" "Delete" consult-jj-bookmark-delete)])

;;   (transient-define-prefix --jj-git ()
;;     ["jj git"
;;      ["Sync"
;;       ("f" "Fetch" consult-jj-git-fetch)
;;       ("p" "Push" consult-jj-git-push)]
;;      ["Remotes"
;;       ("r" "Browse" consult-jj-git-remote)
;;       ("a" "Add" consult-jj-git-remote-add)
;;       ("R" "Rename" consult-jj-git-remote-rename)
;;       ("u" "Set URL" consult-jj-git-remote-set-url)
;;       ("y" "Copy URL" consult-jj-git-remote-copy-url)
;;       ("o" "Open" consult-jj-git-remote-open)
;;       ("k" "Remove" consult-jj-git-remote-remove)]
;;      ["Repository"
;;       ("i" "Init" consult-jj-git-init)
;;       ("c" "Clone" consult-jj-git-clone)]])

;;   (transient-define-prefix --jj-workspace ()
;;     ["jj workspaces"
;;      ("w" "Select" consult-jj-workspace-select)
;;      ("l" "List" consult-jj-workspace-list)
;;      ("a" "Add" consult-jj-workspace-add)
;;      ("f" "Forget" consult-jj-workspace-forget)
;;      ("u" "Update stale" consult-jj-workspace-update-stale)])

;;   (transient-define-prefix --jj-operation ()
;;     ["jj operations"
;;      ("l" "Log" consult-jj-op-log)
;;      ("s" "Show" consult-jj-op-show)
;;      ("d" "Diff" consult-jj-op-diff)
;;      ("e" "Ediff" consult-jj-op-ediff)
;;      ("v" "Revert" consult-jj-op-revert)
;;      ("r" "Restore" consult-jj-op-restore)])

;;   (transient-define-prefix --jj ()
;;     ;; Separate group: multi-line text inside a column breaks the layout.
;;     [(:info (lambda () (transient-scope)) :format "%d")]
;;     [["Change"
;;       ("n" "New" consult-jj-new)
;;       ("N" "New on @" consult-jj-new-dwim)
;;       ("e" "Edit" consult-jj-edit)
;;       ("d" "Describe" consult-jj-commit-describe)
;;       ("s" "Squash" consult-jj-commit-squash)
;;       ("R" "Rebase" consult-jj-rebase)
;;       ("m" "Merge" consult-jj-merge)
;;       ("y" "Duplicate" consult-jj-commit-duplicate)
;;       ("V" "Revert" consult-jj-commit-revert)
;;       ("a" "Abandon" consult-jj-commit-abandon)]
;;      ["Browse"
;;       ("r" "Revision" consult-jj-revision)
;;       ("l" "Log" consult-jj-log)
;;       ("L" "Revset" consult-jj-revset)
;;       ("v" "Evolog" consult-jj-evolog)
;;       ("t" "File history" consult-jj-timemachine)
;;       ("T" "Tags" consult-jj-tag)
;;       ("c" "Conflicted commits" consult-jj-conflicted-commits)]
;;      ["Files"
;;       ("f" "Modified files" consult-jj-modified-files)
;;       ("F" "Files in commit" consult-jj-modified-files-in-commit)
;;       ("h" "Modified hunks" consult-jj-modified-hunks)
;;       ("H" "Hunks in commit" consult-jj-modified-hunks-in-commit)
;;       ("x" "Conflicted files" consult-jj-conflicted-files)
;;       ("X" "Conflicted hunks" consult-jj-conflicted-hunks)
;;       ("o" "File at revision" consult-jj-view-file-in-revision)
;;       ("O" "Restore file" consult-jj-restore-file-from-revision)]
;;      ["Diff"
;;       ("= =" "Diff" consult-jj-diff)
;;       ("= f" "Diff file" consult-jj-diff-file)
;;       ("= r" "File diff at revision" consult-jj-view-diff-in-revision)
;;       ("= e" "Ediff" consult-jj-ediff)
;;       ("= E" "Ediff file" consult-jj-ediff-file)]
;;      ["More"
;;       ("u" "Undo" consult-jj-undo)
;;       ("U" "Redo" consult-jj-redo)
;;       ("b" "Bookmarks…" --jj-bookmark)
;;       ("g" "Git…" --jj-git)
;;       ("w" "Workspaces…" --jj-workspace)
;;       ("p" "Operations…" --jj-operation)
;;       ("!" "Run jj command" --evil-async-jj-command)]]
;;     (interactive)
;;     ;; Scope caches the log; :info is otherwise re-run on every redisplay.
;;     (transient-setup '--jj nil nil :scope (--jj-log-string))))

(provide 'config-jj)
