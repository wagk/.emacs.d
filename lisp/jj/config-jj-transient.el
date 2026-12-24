;; -*- lexical-binding: t; -*-

;; [SLOP] Written by Claude.
;;
;; Magit-style transient menus over the jj command line.  Every menu is
;; one jj subcommand (or family), its infixes are that subcommand's own
;; flags, and its actions run `jj' with exactly those flags.  Unlike the
;; `--jj' menu in config-jj.el, nothing here depends on consult-jj:
;; prompts are completed by jj itself, through the same dynamic
;; completion its shell integration uses.
;;
;; An action is the single command `config-jj-transient-do' plus slots:
;;
;;   :words    argv prefix, e.g. ("git" "push" "--all")
;;   :accepts  t to pass every infix of the menu (the default), or a list
;;             of the ones this subcommand understands
;;   :read     values to prompt for, or to take from the current buffer;
;;             see `config-jj-transient--read'
;;   :how      `run' (asynchronous, result echoed), `view' (output in a
;;             buffer, in `diff-mode' where it parses as a diff) or `term'
;;             (for jj's own terminal interfaces)
;;   :confirm  question to ask first, for what `jj undo' cannot undo

(require 'cl-lib)
(require 'crm)
(require 'ansi-color)
(require 'grep)
(require 'transient)
(require 'with-editor)
(require 'config-jj-show-mode)

(eval-when-compile (require 'general nil t)) ;; `general-define-key' macro

(declare-function config-jj-blame-mode "config-jj-blame-mode")
(declare-function config-jj-org-link--fileset "config-jj-org-link")
(declare-function config-jj-org-link--show-snapshot "config-jj-org-link")
(declare-function dired-get-marked-files "dired")
(declare-function evil-normalize-keymaps "evil-core")
(declare-function ghostel-exec "ghostel")
(defvar config-jj-blame-mode)
(defvar config-jj-blame-source)
(defvar ghostel-kill-buffer-on-exit)
(defvar ghostel-exit-functions)

;;; Asking jj for candidates ──────────────────────────────────────────────────

(defvar config-jj-transient--history nil)

(defconst config-jj-transient--revset-flags
  '("-r" "-b" "-s" "--onto" "--insert-after" "--insert-before" "--from"
    "--into" "--to" "--changes-in" "--change")
  "Flags taking a revset, for which jj's candidates omit the symbols.")

(cl-defun config-jj-transient--root ()
  "Return the jj root of `default-directory', or that directory itself."
  (or (locate-dominating-file default-directory ".jj") default-directory))

(cl-defun config-jj-transient--lines (env &rest args)
  "Return the stdout lines of jj run with ARGS and extra environment ENV.
Return nil if jj fails, so that prompts degrade to free text."
  (let ((process-environment (append env process-environment)))
    (with-temp-buffer
      (when (eq 0 (apply #'process-file "jj" nil '(t nil) nil args))
        (split-string (buffer-string) "\n" t)))))

(defvar-local config-jj-transient--snapshot nil
  "The (COMMIT . FILE) the current buffer shows, if it is a snapshot.
FILE is relative to the root; COMMIT, unlike a change id, always names
exactly the content shown.")

(defvar-local config-jj-transient--view nil
  "The (DIRECTORY . ARGV) whose output the current buffer shows, if any.")
(put 'config-jj-transient--view 'permanent-local t)

(rx-define config-jj-transient-change-id ()
  ;; The number tells the versions of a hidden or divergent change apart.
  (seq bow (>= 8 (any "k-z")) (? "/" (+ digit)) eow))

(cl-defun config-jj-transient--log-entry-revision ()
  "Return the change id of the log entry that point is in, or nil.
Its first line has the id, after any graph, and later a commit id."
  (save-excursion
    (forward-line 0)
    (unless (looking-at-p (rx (* nonl) "(elided revisions)" eol))
      (end-of-line)
      (when (re-search-backward
             (rx bol (* (not (any alnum "\n")))
                 (group (config-jj-transient-change-id))
                 (* nonl) bow (>= 8 hex) eow)
             nil t)
        (match-string-no-properties 1)))))

(cl-defun config-jj-transient--revision-at-point ()
  "Return the revision of a snapshot, or at point in a jj view, or nil.
Change ids are spelled with the letters k to z only."
  (let ((case-fold-search nil))
    (cond
     (config-jj-transient--snapshot (car config-jj-transient--snapshot))
     ((null config-jj-transient--view) nil)
     ((and (member (cadr config-jj-transient--view) '("log" "evolog" "status"))
           (config-jj-transient--log-entry-revision)))
     ((and (derived-mode-p 'diff-mode)
           ;; Code and file names, not jj's own words.
           (save-excursion
             (forward-line 0)
             (looking-at-p (rx (or (any "-+ @") "diff ")))))
      nil)
     ((save-excursion
        (forward-line 0)
        ;; Alone, a word of a file name can look like an id.
        (when (re-search-forward
               (rx (or (seq bol "Change ID: "
                            (group-n 1 (config-jj-transient-change-id)))
                       (seq (group-n 1 (config-jj-transient-change-id))
                            " " (>= 8 hex) eow)))
               (line-end-position) t)
          (match-string-no-properties 1)))))))

(rx-define config-jj-transient-symbol ()
  ;; jj quotes the names that a revset could not contain as they are.
  (or (seq "\"" (* (or (not (any "\"\\\n")) (seq "\\" nonl))) "\"")
      (+ (not (any " :@\"\n")))))

(cl-defun config-jj-transient--item-at-point ()
  "Return the name or id of what a jj view lists at point, or signal.
This relies on jj's default templates."
  (let* ((case-fold-search nil)
         (item
          (save-excursion
            (forward-line 0)
            (unless (looking-at-p (rx (or "Error" "Warning" "Hint") ": "))
              (pcase major-mode
                ('config-jj-transient-workspace-mode
                 (and (looking-at (rx (group (config-jj-transient-symbol))
                                      (? " (current)") ": "))
                      (match-string-no-properties 1)))
                ((or 'config-jj-transient-bookmark-mode
                     'config-jj-transient-tag-mode)
                 ;; Below a name, its remotes and conflicts are indented.
                 (end-of-line)
                 (and (re-search-backward (rx bol (not (any " \n"))) nil t)
                      (not (looking-at-p (rx (or "Error" "Warning" "Hint") ": ")))
                      ;; NAME@REMOTE is not the local NAME.
                      (looking-at (rx (group (config-jj-transient-symbol))
                                      (or ":" " (")))
                      (match-string-no-properties 1)))
                ('config-jj-transient-operation-mode
                 (end-of-line)
                 (and (re-search-backward
                       (rx bol (* (not (any alnum "\n")))
                           (group (= 12 hex)) (or " " eol))
                       nil t)
                      (match-string-no-properties 1)))
                ('config-jj-transient-remote-mode
                 (and (looking-at (rx (group (+ (not (any " \n")))) " "))
                      (match-string-no-properties 1))))))))
    (cond ((null item) (user-error "Nothing to act on here"))
          ((string-prefix-p "\"" item) (read item))
          (t item))))

(cl-defun config-jj-transient--listed-file ()
  "Return the file that a jj view lists at point, or nil.
Like jj prints it, it is relative to `default-directory'."
  (let ((case-fold-search nil)
        (argv (cdr config-jj-transient--view)))
    (save-excursion
      (forward-line 0)
      (when (and (not (looking-at-p (rx (or "Error" "Warning" "Hint") ": ")))
                 (looking-at
                  (cond ((equal "resolve" (car argv))
                         (rx (group (+? nonl)) (+ " ") (+ digit) "-sided conflict"))
                        ((member "--summary" argv) (rx nonl " " (group (+ nonl))))
                        ((member "--types" argv) (rx nonl nonl " " (group (+ nonl))))
                        (t (rx (group (+ nonl)))))))
        (let ((file (match-string-no-properties 1)))
          (if (seq-intersection argv '("--summary" "--types"))
              ;; A rename is DIRECTORY/{OLD => NEW}/FILE, any part being empty.
              (string-remove-prefix
               "/" (replace-regexp-in-string
                    (rx "{" (* (not (any "{}"))) " => "
                        (group (* (not (any "{}")))) "}")
                    "\\1" file))
            file))))))

(cl-defun config-jj-transient--listed-revset
    (&optional (argv (cdr config-jj-transient--view)))
  "Return the revset whose files jj ARGV lists, or nil if it is `@'.
ARGV defaults to that of the current view."
  (let ((revset (or (transient-arg-value "-r=" argv)
                    (transient-arg-value "--to=" argv))))
    (unless (equal "@" revset) revset)))

(cl-defun config-jj-transient--candidates (argv)
  "Return an alist of (VALUE . DESCRIPTION) completing the last of ARGV.
The last element is the word being completed, normally empty."
  (append
   (when (and (member (car (last argv 2)) config-jj-transient--revset-flags)
              ;; There, `--from' takes an operation.
              (not (equal (car argv) "operation")))
     `(,@(when-let* ((rev (config-jj-transient--revision-at-point)))
           (list (cons rev "at point")))
       ("@" . "working copy")
       ("@-" . "parent of the working copy")
       ("trunk()" . "head of the trunk")))
   (cl-loop for line in (apply #'config-jj-transient--lines
                               '("COMPLETE=fish") "--" "jj" argv)
            for (value description) = (split-string line "\t")
            ;; Positional arguments are completed together with flags.
            unless (string-prefix-p "-" value)
            collect (cons value (string-trim (or description ""))))))

(cl-defun config-jj-transient--complete (argv prompt &optional initial)
  "Read the last word of ARGV with PROMPT, completed by jj.
Any text is accepted: revsets and patterns are not enumerable."
  (let* ((candidates (config-jj-transient--candidates argv))
         (annotate (lambda (value)
                     (concat (propertize " " 'display '(space :align-to 30))
                             (cdr (assoc value candidates)))))
         (table (lambda (string predicate action)
                  (if (eq action 'metadata)
                      ;; Keep jj's order: most recent first.
                      `(metadata (display-sort-function . identity)
                                 (cycle-sort-function . identity)
                                 (annotation-function . ,annotate))
                    (complete-with-action action candidates string predicate)))))
    (completing-read prompt table nil nil initial
                     'config-jj-transient--history)))

(cl-defun config-jj-transient--files ()
  "Return the tracked files, relative to `default-directory'."
  (config-jj-transient--lines nil "--no-pager" "--color=never" "file" "list"))

(cl-defun config-jj-transient--fileset (name files)
  "Return NAME as a fileset, quoting it if it is one of FILES.
jj parses paths as expressions, so \"a (1).txt\" is a syntax error."
  (if (and (member name files)
           (not (string-match-p (rx bos (+ (any alnum "-_./")) eos) name)))
      ;; Not `file:', which would not match a directory marked in Dired.
      (format "cwd:%S" name)
    name))

(cl-defun config-jj-transient--visited-file ()
  "Return the absolute name of the file being visited, or nil."
  (buffer-file-name (buffer-base-buffer)))

(cl-defun config-jj-transient--current-files ()
  "Return the files the buffer is about, relative to `default-directory'.
That is the visited file, the file of a snapshot, those marked in Dired,
or the one at point in a listing of the working copy."
  (cond
   (config-jj-transient--snapshot
    (list (file-relative-name
           (expand-file-name (cdr config-jj-transient--snapshot)
                             (config-jj-transient--root)))))
   ((derived-mode-p 'dired-mode)
    ;; Signals if there is no file on this line.
    (ignore-errors (dired-get-marked-files t)))
   ((derived-mode-p 'config-jj-transient-file-mode)
    (unless (config-jj-transient--listed-revset)
      (ensure-list (config-jj-transient--listed-file))))
   ((config-jj-transient--visited-file)
    (list (file-relative-name (config-jj-transient--visited-file))))))

(cl-defun config-jj-transient--current-file ()
  "Return the first of `config-jj-transient--current-files', or nil."
  (car (config-jj-transient--current-files)))

(cl-defun config-jj-transient--current-filesets ()
  "Return `config-jj-transient--current-files' as (\"--\" FILESET...)."
  (let ((files (or (config-jj-transient--current-files)
                   (user-error "This buffer is not about a file"))))
    (cons "--" (mapcar (lambda (file) (config-jj-transient--fileset file files))
                       files))))

(cl-defun config-jj-transient--current-revision ()
  "Return the revision of the current buffer's content."
  (or (car config-jj-transient--snapshot) "@"))

(cl-defun config-jj-transient--line-revision ()
  "Return the commit that introduced the current line, or nil."
  (nth (1- (line-number-at-pos nil t))
       (config-jj-transient--lines
        nil "--no-pager" "--color=never" "file" "annotate"
        (concat "-r=" (config-jj-transient--current-revision))
        "--template=commit.commit_id() ++ \"\\n\""
        "--" (config-jj-transient--current-file))))

(cl-defun config-jj-transient--read-filesets (prompt &optional initial _history)
  "Read comma-separated filesets with PROMPT, starting from INITIAL.
INITIAL defaults to the visited file."
  (let ((files (config-jj-transient--files)))
    (mapcar (lambda (name) (config-jj-transient--fileset name files))
            (completing-read-multiple
             prompt files nil nil
             (or initial (config-jj-transient--current-file))
             'config-jj-transient--history))))

(cl-defun config-jj-transient--read (item argv)
  "Prompt for ITEM of an action's :read slot; return a list of arguments.
ARGV is the command so far, which jj uses to narrow the candidates.
ITEM is a flag whose value to read, the prompt for a positional
argument, or one of the symbols `filesets', `path' and `directory'.

These ask nothing: `this-files' are the files of the buffer, `this-line'
is the revision that introduced the current line,
(this-revision FORMAT) is the buffer's revision, and
(this-item FORMAT) is the scope of a menu about the item at point."
  (cl-flet ((required (value)
                      (if (member value '(nil ""))
                          (user-error "jj %s: aborted, nothing entered"
                                      (string-join argv " "))
                        value)))
    (pcase item
      ('filesets
       (required (config-jj-transient--read-filesets "Filesets: ")))
      ('path
       (list (required (completing-read
                        "File: " (config-jj-transient--files) nil nil
                        (config-jj-transient--current-file)
                        'config-jj-transient--history))))
      ('this-files (config-jj-transient--current-filesets))
      ('this-line
       (list (concat "-r=" (or (config-jj-transient--line-revision)
                               (user-error "jj knows no change for this line")))))
      (`(this-revision ,format)
       (list (format format (config-jj-transient--current-revision))))
      (`(this-item ,format) (list (format format (transient-scope))))
      ('directory
       (list (file-local-name
              (expand-file-name
               (required (read-directory-name "Directory: "))))))
      ((pred (string-prefix-p "-"))
       (list (concat item "="
                     (required (config-jj-transient--complete
                                (append argv (list item ""))
                                (format "jj %s %s=" (car argv) item))))))
      (_ (list (required (config-jj-transient--complete
                          (append argv '("")) item)))))))

;;; Assembling the command ────────────────────────────────────────────────────

(defconst config-jj-transient--diff-formats
  '("--git" "--color-words" "--stat" "--summary" "--types" "--name-only")
  "Flags choosing the format of a diff.")

(defconst config-jj-transient--diff-flags
  `(,@config-jj-transient--diff-formats
    "--context=" "--ignore-all-space" "--ignore-space-change")
  "Flags offered by `config-jj-transient--diff-arguments'.")

(cl-defun config-jj-transient--accepts-p (accepts flag)
  "Return non-nil if ACCEPTS, an action's :accepts slot, covers FLAG.
In a list, `diff' stands for `config-jj-transient--diff-flags'."
  (or (eq accepts t)
      (cl-loop for item in accepts
               thereis (cond ((eq item 'diff)
                              (config-jj-transient--accepts-p
                               config-jj-transient--diff-flags flag))
                             ((string-suffix-p "=" item)
                              (string-prefix-p item flag))
                             (t (equal item flag))))))

(cl-defun config-jj-transient--prefer-git (argv)
  "Return ARGV with `--git' added if it prints a diff in no given format.
Commands that only do so given `--patch' are left alone without it, as
`--git' would imply it."
  (if (and (or (member "--patch" argv)
               (and (member (car argv) '("diff" "interdiff" "show"))
                    (not (member "--no-patch" argv))))
           (not (seq-intersection argv config-jj-transient--diff-formats)))
      (append argv '("--git"))
    argv))

(cl-defun config-jj-transient--argv (words args accepts read)
  "Return the jj argument list for an action.
WORDS, ACCEPTS and READ are its slots, ARGS the value of the menu.
Filesets come last, as everything after \"--\" is positional."
  (let* ((filesets (seq-find #'consp args))
         (argv (config-jj-transient--prefer-git
                (append words
                        (seq-filter
                         (lambda (arg)
                           (and (stringp arg)
                                (config-jj-transient--accepts-p accepts arg)))
                         args)))))
    (dolist (item read)
      (setq argv (append argv (config-jj-transient--read item argv))))
    (append argv
            (when (config-jj-transient--accepts-p accepts "--") filesets))))

;;; Running jj ────────────────────────────────────────────────────────────────

(defconst config-jj-transient--log-buffer "*jj-process*")

(define-derived-mode config-jj-transient-view-mode special-mode "jj"
  "Major mode for the output of a jj command; reverting reruns it."
  (setq truncate-lines t))

(define-derived-mode config-jj-transient-change-mode
  config-jj-transient-view-mode "jj-change"
  "Major mode for the output of a jj command that is about changes.")

(define-derived-mode config-jj-transient-workspace-mode
  config-jj-transient-view-mode "jj-workspace"
  "Major mode for a list of jj workspaces.")

(define-derived-mode config-jj-transient-bookmark-mode
  config-jj-transient-view-mode "jj-bookmark"
  "Major mode for a list of jj bookmarks.")

(define-derived-mode config-jj-transient-tag-mode
  config-jj-transient-view-mode "jj-tag"
  "Major mode for a list of jj tags.")

(define-derived-mode config-jj-transient-operation-mode
  config-jj-transient-view-mode "jj-operation"
  "Major mode for the jj operation log.")

(define-derived-mode config-jj-transient-remote-mode
  config-jj-transient-view-mode "jj-remote"
  "Major mode for a list of Git remotes.")

(define-derived-mode config-jj-transient-file-mode
  config-jj-transient-view-mode "jj-file"
  "Major mode for jj output with a file on each line.")

(define-derived-mode config-jj-transient-grep-mode grep-mode "jj-grep"
  "Major mode for lines of the working copy found by jj.")

(defconst config-jj-transient--view-modes
  '((("log")                 . config-jj-transient-change-mode)
    (("evolog")              . config-jj-transient-change-mode)
    (("status")              . config-jj-transient-change-mode)
    (("show")                . config-jj-transient-change-mode)
    (("operation" "show")    . config-jj-transient-change-mode)
    (("operation" "diff")    . config-jj-transient-change-mode)
    (("operation" "log")     . config-jj-transient-operation-mode)
    (("workspace" "list")    . config-jj-transient-workspace-mode)
    (("bookmark" "list")     . config-jj-transient-bookmark-mode)
    (("tag" "list")          . config-jj-transient-tag-mode)
    (("git" "remote" "list") . config-jj-transient-remote-mode)
    (("file" "list")         . config-jj-transient-file-mode)
    (("resolve" "--list")    . config-jj-transient-file-mode)
    (("file" "search")       . config-jj-transient-grep-mode))
  "Alist from subcommand words to the mode for what their output lists.")

(cl-defun config-jj-transient--view-mode (argv)
  "Return the major mode for the output of jj ARGV, unless it is a Git diff.
Output not known to list anything gets no keys that act on a line."
  (let ((mode (cl-loop for (words . mode) in config-jj-transient--view-modes
                       when (equal words (seq-take argv (length words)))
                       return mode)))
    (cond
     ;; Not `--stat', which abbreviates long names.
     ((and (member (car argv) '("diff" "interdiff"))
           (seq-intersection argv '("--summary" "--types" "--name-only")))
      'config-jj-transient-file-mode)
     ;; Visiting a match shows the working copy.
     ((and (eq mode 'config-jj-transient-grep-mode)
           (config-jj-transient--listed-revset argv))
      'config-jj-transient-view-mode)
     (t (or mode 'config-jj-transient-view-mode)))))

(define-derived-mode config-jj-transient-diff-mode config-jj-show-mode "jj-diff"
  "Major mode for the output of a jj command that `diff-mode' can parse.")

(cl-defun config-jj-transient--diff-view-p (argv)
  "Return non-nil if `diff-mode' can parse the output of jj ARGV.
Within a graph, diffs are indented."
  (and (member "--git" argv)
       (or (member (car argv) '("diff" "interdiff" "show"))
           (member "--no-graph" argv))))

(cl-defun config-jj-transient--buffer-name (argv)
  "Return a buffer name for ARGV: its subcommand words and the repository."
  (format "*jj %s <%s>*"
          (string-join (seq-take-while
                        ;; Up to the flags, or the id of an operation.
                        (lambda (word)
                          (not (string-match-p (rx bos (or "-" (= 12 hex))) word)))
                        argv)
                       " ")
          (abbreviate-file-name (config-jj-transient--root))))

(defvar-local config-jj-transient--async nil
  "Whether the command of this view runs in the background.")
(put 'config-jj-transient--async 'permanent-local t)

(defvar-local config-jj-transient--process nil
  "The background jj about to fill this view, if any.")
(put 'config-jj-transient--process 'permanent-local t)

(cl-defun config-jj-transient--cancel ()
  "Stop the background jj of the current view."
  (when-let* ((process config-jj-transient--process))
    (setq config-jj-transient--process nil)
    (delete-process process)))

(defcustom config-jj-transient-recent-limit 10
  "Number of recent changes listed below the status, like magit does."
  :type 'natnum
  :group 'personal)

(cl-defun config-jj-transient--output (argv)
  "Return the output of running jj with ARGV.
A successful status is followed by the latest ancestors of `@'."
  (let ((directory default-directory)
        ;; Not just any argument: files and bookmarks can have that name.
        (status (equal "status" (seq-find (lambda (arg)
                                            (not (string-prefix-p "-" arg)))
                                          argv))))
    (with-temp-buffer
      (setq default-directory directory)
      (when (and (eq 0 (apply #'process-file "jj" nil t nil argv)) status)
        ;; Bold, by the means the output itself uses.
        (insert "\n\e[1mRecent changes\e[0m\n")
        (process-file "jj" nil t nil
                      "--no-pager" "--color=always" "log" "--no-graph"
                      (format "--limit=%d" config-jj-transient-recent-limit)
                      "-r=::@" "--template=builtin_log_oneline"))
      (buffer-string))))

(cl-defun config-jj-transient--render (&rest _)
  "Fill the current view buffer by running its jj command."
  (pcase-let*
      ((`(,directory . ,argv) config-jj-transient--view)
       ;; Editing another change can remove it.  Filesets are relative to it.
       (directory (cond ((file-directory-p directory) directory)
                        ((member "--" argv)
                         (user-error "%s is gone" directory))
                        (t (let ((default-directory directory))
                             (config-jj-transient--root)))))
       (view (current-buffer))
       (window (get-buffer-window nil t))
       (argv `("--no-pager"
               ,(if (config-jj-transient--diff-view-p argv)
                    "--color=never" "--color=always")
               ,@argv))
       (process-environment
        (cons (format "COLUMNS=%d"
                      (if window (window-max-chars-per-line window) 80))
              process-environment)))
    (config-jj-transient--cancel)
    (setq default-directory directory)
    (if (not config-jj-transient--async)
        (config-jj-transient--fill (config-jj-transient--output argv))
      (let* ((process-connection-type nil)
             (output (generate-new-buffer " *jj*"))
             (process (apply #'start-file-process "jj" output "jj" argv)))
        (setq config-jj-transient--process process)
        (set-process-query-on-exit-flag process nil)
        (add-hook 'kill-buffer-hook #'config-jj-transient--cancel nil t)
        (set-process-sentinel
         process
         (lambda (process event)
           (unless (process-live-p process)
             (let ((text (with-current-buffer output (buffer-string))))
               (kill-buffer output)
               (when (and (buffer-live-p view)
                          ;; Not if superseded or cancelled.
                          (eq process (buffer-local-value
                                       'config-jj-transient--process view)))
                 (with-current-buffer view
                   (setq config-jj-transient--process nil)
                   (config-jj-transient--fill
                    (cond ((not (string-empty-p text)) text)
                          ((eq 0 (process-exit-status process)) "No matches\n")
                          (t (concat "jj: " event))))))))))))))

(cl-defun config-jj-transient--default-revset ()
  "Return the revset jj logs by default, spelled out if it is an alias."
  (cl-flet ((config (name)
                    (when-let* ((lines (config-jj-transient--lines
                                        nil "config" "get" name)))
                      (mapconcat #'string-trim lines " "))))
    (let* ((revset (config "revsets.log"))
           (definition (config (format "revset-aliases.%S" revset))))
      (if definition (format "%s = %s" revset definition) revset))))

(cl-defun config-jj-transient--log-header (argv)
  "Describe the changes listed by jj ARGV, a log, like `magit-log-mode' does."
  (let* ((flags (seq-take-while (lambda (arg) (not (equal arg "--"))) argv))
         (files (cdr (member "--" argv)))
         (limit (transient-arg-value "--limit=" flags)))
    (concat (if limit (format "At most %s changes in " limit) "Changes in ")
            (cond ((transient-arg-value "-r=" flags))
                  ;; Given files, jj ignores its default.
                  (files "all()")
                  (t (config-jj-transient--default-revset)))
            (when files (concat ", touching " (string-join files " ")))
            (when (member "--reversed" flags) ", oldest first"))))

(cl-defun config-jj-transient--fill (text)
  "Show TEXT, the output of its jj command, in the current view buffer."
  (let* ((inhibit-read-only t)
         (windows (get-buffer-window-list nil nil t))
         (lines (mapcar (lambda (window)
                          (line-number-at-pos (window-point window)))
                        windows)))
    (erase-buffer)
    (insert text)
    ;; Only now: `diff-mode' looks at the text to tell what kind it is.
    (if (config-jj-transient--diff-view-p (cdr config-jj-transient--view))
        (progn
          (config-jj-transient-diff-mode)
          ;; The paths in the diff are relative to the root.
          (setq default-directory (expand-file-name (config-jj-transient--root))))
      (funcall (config-jj-transient--view-mode (cdr config-jj-transient--view)))
      (let ((ansi-color-apply-face-function
             #'ansi-color-apply-text-property-face))
        (ansi-color-apply-on-region (point-min) (point-max)))
      (when (derived-mode-p 'grep-mode)
        ;; `next-error' skips a match on the first line.
        (goto-char (point-min))
        (insert "\n")))
    ;; After the mode, which resets it.
    (when (equal "log" (cadr config-jj-transient--view))
      (setq header-line-format
            (concat " " (string-replace
                         "%" "%%" (config-jj-transient--log-header
                                   (cdr config-jj-transient--view))))))
    (setq-local revert-buffer-function #'config-jj-transient--render)
    (set-buffer-modified-p nil)
    (goto-char (point-min))
    (cl-loop for window in windows
             for line in lines
             do (set-window-point window (save-excursion
                                           (forward-line (1- line))
                                           (point))))))

(cl-defun config-jj-transient--view (argv &optional async)
  "Show the output of jj ARGV in a buffer, and return that buffer.
If ASYNC, for what may take long, the output only appears later."
  (let ((view (cons default-directory argv))
        (buffer (get-buffer-create (config-jj-transient--buffer-name argv))))
    ;; Display first: the output is formatted to the width of the window.
    (pop-to-buffer buffer)
    ;; Rendering keeps the line, which means nothing in other output.
    (unless (equal config-jj-transient--view view)
      (goto-char (point-min))
      (setq config-jj-transient--view view)
      (when async
        (config-jj-transient--fill "Searching…\n")))
    (setq config-jj-transient--async async)
    (config-jj-transient--render)
    buffer))

(cl-defun config-jj-transient-show-at-point ()
  "Show the description and diff of the change at point in a jj view."
  (interactive)
  (config-jj-transient--view
   (list "show" "--git"
         (concat "-r=" (or (config-jj-transient--revision-at-point)
                           (user-error "No change here"))))))

(cl-defun config-jj-transient--refresh-views (root)
  "Rerun the visible jj views belonging to the repository at ROOT."
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (and config-jj-transient--view
                 (get-buffer-window buffer t)
                 (equal root (config-jj-transient--root)))
        (with-demoted-errors "jj: %S"
          (config-jj-transient--render))))))

(cl-defun config-jj-transient--log (directory argv status output)
  "Append a finished command to the process log."
  (with-current-buffer (get-buffer-create config-jj-transient--log-buffer)
    (unless (derived-mode-p 'special-mode) (special-mode))
    (let ((inhibit-read-only t))
      (save-excursion
        (goto-char (point-max))
        (insert (format "%s %s$ jj %s\n%s\n"
                        (if (eq status 0) " " status)
                        (abbreviate-file-name directory)
                        (mapconcat #'shell-quote-argument argv " ")
                        output))))))

(cl-defun config-jj-transient--run (argv)
  "Run jj ARGV asynchronously and echo its output; return the process.
Descriptions are edited in this Emacs, through `with-editor'."
  (let ((directory default-directory)
        (root (config-jj-transient--root))
        (buffer (generate-new-buffer " *jj*"))
        ;; Without a pty, jj and ssh fail rather than prompt unseen.
        (process-connection-type nil))
    (with-editor "JJ_EDITOR"
      (let ((process (apply #'start-file-process "jj" buffer
                            "jj" "--no-pager" "--color=never" argv)))
        (set-process-sentinel
         process
         (lambda (process _event)
           (unless (process-live-p process)
             (let ((status (process-exit-status process))
                   ;; The first line is emacsclient's, not jj's.
                   (output (string-remove-prefix
                            "Waiting for Emacs...\n"
                            (with-current-buffer buffer
                              (string-trim-right (buffer-string))))))
               (kill-buffer buffer)
               (config-jj-transient--log directory argv status output)
               (message "%s" (if (string-empty-p output)
                                 (format "jj %s: exit %s" (car argv) status)
                               output))
               (when (eq status 0)
                 (config-jj-transient--refresh-views root))))))
        process))))

(cl-defun config-jj-transient--term-exited (buffer event)
  "Close the terminal BUFFER if EVENT says jj succeeded, else keep it."
  (if (not (string-prefix-p "finished" event))
      (with-current-buffer buffer
        (setq-local ghostel-kill-buffer-on-exit nil))
    (let ((root (with-current-buffer buffer (config-jj-transient--root))))
      (dolist (window (get-buffer-window-list buffer nil t))
        (quit-restore-window window 'bury))
      (config-jj-transient--refresh-views root))))

(cl-defun config-jj-transient--term (argv)
  "Run jj ARGV in a terminal, for its interactive interfaces."
  (unless (require 'ghostel nil t)
    (user-error "jj %s needs a terminal, but ghostel is not installed"
                (car argv)))
  (let ((directory default-directory)
        ;; Not the name of a view: `resolve' has both.
        (buffer (get-buffer-create
                 (concat (config-jj-transient--buffer-name argv) " (terminal)"))))
    ;; Display first: `ghostel-exec' sizes the terminal to the window.
    (pop-to-buffer buffer)
    (setq default-directory directory)
    (with-editor "JJ_EDITOR"
      (ghostel-exec buffer "jj" argv))
    (with-current-buffer buffer
      (add-hook 'ghostel-exit-functions #'config-jj-transient--term-exited
                nil t))))

(cl-defun config-jj-transient-process-log ()
  "Show the log of the commands run from the jj menus."
  (interactive)
  (pop-to-buffer (get-buffer-create config-jj-transient--log-buffer))
  (unless (derived-mode-p 'special-mode) (special-mode)))

;;; Transient classes ─────────────────────────────────────────────────────────

(defclass config-jj-transient-action (transient-suffix)
  ((words   :initarg :words   :initform nil)
   (accepts :initarg :accepts :initform t)
   (read    :initarg :read    :initform nil)
   (how     :initarg :how     :initform 'run)
   (confirm :initarg :confirm :initform nil))
  "A jj invocation; the slots are described at the top of this file.")

(transient-define-suffix config-jj-transient-do ()
  "Run the jj command described by the current suffix."
  :class 'config-jj-transient-action
  (interactive)
  (let ((action (transient-suffix-object)))
    ;; Transient tells suffixes sharing a command apart by key and falls
    ;; back to the first one, which would run the wrong jj command.
    (unless (and transient-current-command
                 (equal (key-description (this-command-keys))
                        (key-description (kbd (oref action key)))))
      (user-error "Select jj actions by key, from their menu"))
    (when-let* ((question (oref action confirm)))
      (unless (yes-or-no-p question) (user-error "Aborted")))
    ;; jj only sees what is on disk.
    (when (and (seq-intersection (oref action read)
                                 '(this-files this-line))
               (config-jj-transient--visited-file)
               (buffer-modified-p))
      (cond ((y-or-n-p (format "Save %s first? " (buffer-name)))
             (save-buffer))
            ;; Unsaved lines would shift it onto another change.
            ((memq 'this-line (oref action read))
             (user-error "Save first: jj cannot place an unsaved line"))))
    (let ((argv (config-jj-transient--argv
                 (oref action words)
                 (transient-args transient-current-command)
                 (oref action accepts)
                 (oref action read))))
      (pcase-exhaustive (oref action how)
        ('run  (config-jj-transient--run argv))
        ('view (config-jj-transient--view argv))
        ('term (config-jj-transient--term argv))))))

(defclass config-jj-transient-option (transient-option)
  ((reader :initform #'config-jj-transient--read-option))
  "An option completed by jj.
The menu's scope must be the subcommand words the option belongs to.")

(defvar config-jj-transient--flag nil
  "The flag being read; transient does not pass it to readers.")

(cl-defmethod transient-infix-read ((obj config-jj-transient-option))
  "Let the reader of OBJ know which flag it is reading."
  (let ((config-jj-transient--flag
         (string-remove-suffix "=" (oref obj argument))))
    (cl-call-next-method)))

(cl-defun config-jj-transient--read-option (prompt initial _history)
  "Read the value of `config-jj-transient--flag' with PROMPT and INITIAL."
  (config-jj-transient--complete
   (append (transient-scope) (list config-jj-transient--flag ""))
   prompt initial))

;;; Shared arguments ──────────────────────────────────────────────────────────

;; `-r' rather than `--revision': only the short form is accepted by every
;; subcommand, including those whose revisions are positional.
(transient-define-argument config-jj-transient:-r ()
  :class 'config-jj-transient-option
  :description "Revisions" :key "-r" :argument "-r=")

(transient-define-argument config-jj-transient:--from ()
  :class 'config-jj-transient-option
  :description "From" :key "-f" :argument "--from=")

(transient-define-argument config-jj-transient:--into ()
  :class 'config-jj-transient-option
  :description "Into" :key "-t" :argument "--into=")

(transient-define-argument config-jj-transient:--to ()
  :class 'config-jj-transient-option
  :description "To" :key "-t" :argument "--to=")

(transient-define-argument config-jj-transient:--message ()
  :class 'transient-option
  :description "Message" :key "-m" :argument "--message=")

(transient-define-argument config-jj-transient:--ignore-immutable ()
  :class 'transient-switch
  :description "Allow rewriting immutable commits"
  :key "-I" :argument "--ignore-immutable")

(transient-define-argument config-jj-transient:--restore-descendants ()
  :class 'transient-switch
  :description "Keep the content of descendants"
  :key "-D" :argument "--restore-descendants")

(transient-define-argument config-jj-transient:-- ()
  :class 'transient-files
  :description "Limit to filesets" :key "--" :argument "--"
  :multi-value 'rest
  :prompt "Filesets: "
  :reader #'config-jj-transient--read-filesets)

(transient-define-group config-jj-transient--diff-arguments
  ["Diff format (default: git)"
   ("-F" "Format" "--"
    :class transient-switches
    :argument-format "--%s"
    :argument-regexp "\\(--\\(git\\|color-words\\|stat\\|summary\\|types\\|name-only\\)\\)"
    :choices ("git" "color-words" "stat" "summary" "types" "name-only"))
   ("-U" "Context lines" "--context=" :reader transient-read-number-N0)
   ("-w" "Ignore whitespace" "--ignore-"
    :class transient-switches
    :argument-format "--ignore-%s"
    :argument-regexp "\\(--ignore-\\(all-space\\|space-change\\)\\)"
    :choices ("all-space" "space-change"))])

(transient-define-group config-jj-transient--log-arguments
  ["Arguments"
   (config-jj-transient:-r)
   ("-n" "Limit" "--limit=" :reader transient-read-number-N+)
   ("-R" "Oldest first" "--reversed")
   ("-G" "No graph" "--no-graph")
   ("-p" "Patch" "--patch")])

;;; Creating and describing changes ───────────────────────────────────────────

(transient-define-prefix config-jj-transient-new ()
  "jj new: create a change."
  :scope '("new")
  ["Arguments"
   ("-r" "Parents (not after, before)" config-jj-transient:-r)
   (config-jj-transient:--message)
   ("-e" "Do not edit the new change" "--no-edit")
   (config-jj-transient:--ignore-immutable)]
  ["jj new"
   ("n" "New" config-jj-transient-do :words ("new"))
   ("a" "After" config-jj-transient-do
    :words ("new") :accepts ("--message=" "--no-edit" "--ignore-immutable")
    :read ("--insert-after"))
   ("b" "Before" config-jj-transient-do
    :words ("new") :accepts ("--message=" "--no-edit" "--ignore-immutable")
    :read ("--insert-before"))])

(transient-define-prefix config-jj-transient-commit ()
  "jj commit: describe the working copy and start a new change."
  ["Arguments"
   (config-jj-transient:--message)
   (config-jj-transient:--)]
  ["jj commit"
   ("c" "Commit" config-jj-transient-do :words ("commit"))
   ("i" "Interactively" config-jj-transient-do
    :words ("commit" "--interactive") :how term)])

(transient-define-prefix config-jj-transient-describe ()
  "jj describe: edit descriptions."
  :scope '("describe")
  ["Arguments"
   (config-jj-transient:-r)
   (config-jj-transient:--message)
   (config-jj-transient:--ignore-immutable)]
  ["jj describe"
   ("d" "Describe" config-jj-transient-do :words ("describe"))])

(transient-define-prefix config-jj-transient-metaedit ()
  "jj metaedit: edit metadata other than the content."
  :scope '("metaedit")
  ["Arguments"
   (config-jj-transient:-r)
   (config-jj-transient:--message)
   ("-a" "Author" "--author=")
   ("-A" "Reset author to me" "--update-author")
   ("-d" "Author date" "--author-timestamp=")
   ("-T" "Reset author date to now" "--update-author-timestamp")
   ("-c" "New change id" "--update-change-id")
   (config-jj-transient:--ignore-immutable)]
  ["jj metaedit"
   ("M" "Edit metadata" config-jj-transient-do :words ("metaedit"))])

(transient-define-prefix config-jj-transient-duplicate ()
  "jj duplicate: copy changes."
  :scope '("duplicate")
  ["Arguments"
   (config-jj-transient:-r)
   (config-jj-transient:--ignore-immutable)]
  ["jj duplicate"
   ("y" "In place" config-jj-transient-do :words ("duplicate"))
   ("o" "Onto" config-jj-transient-do :words ("duplicate") :read ("--onto"))
   ("a" "After" config-jj-transient-do
    :words ("duplicate") :read ("--insert-after"))
   ("b" "Before" config-jj-transient-do
    :words ("duplicate") :read ("--insert-before"))])

(transient-define-prefix config-jj-transient-revert ()
  "jj revert: apply the reverse of changes."
  :scope '("revert")
  :value '("-r=@")
  ["Arguments"
   (config-jj-transient:-r)
   (config-jj-transient:--ignore-immutable)]
  ["jj revert"
   ("o" "Onto" config-jj-transient-do :words ("revert") :read ("--onto"))
   ("a" "After" config-jj-transient-do
    :words ("revert") :read ("--insert-after"))
   ("b" "Before" config-jj-transient-do
    :words ("revert") :read ("--insert-before"))])

(transient-define-prefix config-jj-transient-abandon ()
  "jj abandon: drop changes."
  :scope '("abandon")
  ["Arguments"
   (config-jj-transient:-r)
   ("-b" "Keep bookmarks" "--retain-bookmarks")
   (config-jj-transient:--restore-descendants)
   (config-jj-transient:--ignore-immutable)]
  ["jj abandon"
   ("a" "Abandon" config-jj-transient-do :words ("abandon"))])

(transient-define-prefix config-jj-transient-move ()
  "jj next and jj prev: move the working copy."
  ["Arguments"
   ("-e" "Edit the target itself" "--edit")
   ("-c" "Stop at conflicts" "--conflict")]
  ;; At a fork jj asks which way to go, which `run' turns into an error;
  ;; a terminal popping up at every step would be worse.
  ["Move to"
   ("n" "Next" config-jj-transient-do :words ("next"))
   ("p" "Previous" config-jj-transient-do :words ("prev"))])

;;; Rewriting changes ─────────────────────────────────────────────────────────

(transient-define-prefix config-jj-transient-squash ()
  "jj squash: move changes into another revision."
  :scope '("squash")
  :incompatible '(("-r=" "--from=") ("-r=" "--into=")
                  ("--message=" "--use-destination-message"))
  ["Arguments"
   ("-r" "Revision, into its parent" config-jj-transient:-r)
   (config-jj-transient:--from)
   (config-jj-transient:--into)
   (config-jj-transient:--message)
   ("-u" "Use destination message" "--use-destination-message")
   ("-k" "Keep emptied sources" "--keep-emptied")
   (config-jj-transient:--ignore-immutable)
   (config-jj-transient:--)]
  ["jj squash"
   ("s" "Squash" config-jj-transient-do :words ("squash"))
   ("i" "Interactively" config-jj-transient-do
    :words ("squash" "--interactive") :how term)])

(transient-define-prefix config-jj-transient-split ()
  "jj split: split a revision in two."
  :scope '("split")
  :incompatible '(("--parallel" "--onto=") ("--parallel" "--insert-after=")
                  ("--parallel" "--insert-before=")
                  ("--onto=" "--insert-after=") ("--onto=" "--insert-before="))
  ["Arguments"
   (config-jj-transient:-r)
   (config-jj-transient:--message)
   ("-p" "Parallel instead of stacked" "--parallel")
   ("-o" "Selected changes onto" "--onto=" :class config-jj-transient-option)
   ("-A" "Selected changes after" "--insert-after="
    :class config-jj-transient-option)
   ("-B" "Selected changes before" "--insert-before="
    :class config-jj-transient-option)
   (config-jj-transient:--ignore-immutable)]
  ["jj split"
   ("S" "Interactively" config-jj-transient-do :words ("split") :how term)
   ("f" "By filesets" config-jj-transient-do
    :words ("split") :read (filesets))])

(transient-define-prefix config-jj-transient-absorb ()
  "jj absorb: distribute changes over the stack below."
  :scope '("absorb")
  ["Arguments"
   (config-jj-transient:--from)
   (config-jj-transient:--into)
   (config-jj-transient:--ignore-immutable)
   (config-jj-transient:--)]
  ["jj absorb"
   ("A" "Absorb" config-jj-transient-do :words ("absorb"))
   ("i" "Interactively" config-jj-transient-do
    :words ("absorb" "--interactive") :how term)])

(transient-define-prefix config-jj-transient-rebase ()
  "jj rebase: move revisions to different parents."
  :scope '("rebase")
  :incompatible '(("-b=" "-s=" "-r="))
  ["What (default: the branch of @)"
   ("-b" "Branch" "-b=" :class config-jj-transient-option)
   ("-s" "Revision and descendants" "-s=" :class config-jj-transient-option)
   ("-r" "Revisions only" config-jj-transient:-r)]
  ["Arguments"
   ("-e" "Skip emptied" "--skip-emptied")
   ("-d" "Keep divergent" "--keep-divergent")
   ("-p" "Simplify parents" "--simplify-parents")
   (config-jj-transient:--ignore-immutable)]
  ["jj rebase"
   ("o" "Onto" config-jj-transient-do :words ("rebase") :read ("--onto"))
   ("t" "Onto trunk()" config-jj-transient-do
    :words ("rebase" "--onto=trunk()"))
   ("a" "After" config-jj-transient-do
    :words ("rebase") :read ("--insert-after"))
   ("b" "Before" config-jj-transient-do
    :words ("rebase") :read ("--insert-before"))])

(transient-define-prefix config-jj-transient-parents ()
  "jj parallelize and jj simplify-parents."
  :scope '("simplify-parents")
  ["Arguments"
   (config-jj-transient:-r)
   ("-s" "Revision and descendants (simplify only)" "-s="
    :class config-jj-transient-option)
   (config-jj-transient:--ignore-immutable)]
  ["Parents"
   ("p" "Parallelize" config-jj-transient-do
    :words ("parallelize") :accepts ("-r=" "--ignore-immutable"))
   ("s" "Simplify" config-jj-transient-do :words ("simplify-parents"))])

(transient-define-prefix config-jj-transient-restore ()
  "jj restore: restore paths from another revision."
  :scope '("restore")
  :incompatible '(("--changes-in=" "--from=") ("--changes-in=" "--into="))
  ["Arguments"
   (config-jj-transient:--from)
   (config-jj-transient:--into)
   ("-c" "Undo the changes in" "--changes-in="
    :class config-jj-transient-option)
   (config-jj-transient:--restore-descendants)
   (config-jj-transient:--ignore-immutable)
   (config-jj-transient:--)]
  ["jj restore"
   ("r" "Restore" config-jj-transient-do :words ("restore"))
   ("i" "Interactively" config-jj-transient-do
    :words ("restore" "--interactive") :how term)])

(transient-define-prefix config-jj-transient-diffedit ()
  "jj diffedit: touch up a revision in a diff editor."
  :scope '("diffedit")
  :incompatible '(("-r=" "--from=") ("-r=" "--to="))
  ["Arguments"
   (config-jj-transient:-r)
   (config-jj-transient:--from)
   (config-jj-transient:--to)
   ("-T" "Diff editor" "--tool=" :class config-jj-transient-option)
   (config-jj-transient:--restore-descendants)
   (config-jj-transient:--ignore-immutable)
   (config-jj-transient:--)]
  ["jj diffedit"
   ("E" "Edit the diff" config-jj-transient-do
    :words ("diffedit") :how term)])

(transient-define-prefix config-jj-transient-resolve ()
  "jj resolve: resolve conflicts with a merge tool."
  :scope '("resolve")
  ["Arguments"
   (config-jj-transient:-r)
   ("-T" "Merge tool" "--tool=" :class config-jj-transient-option)
   (config-jj-transient:--ignore-immutable)
   (config-jj-transient:--)]
  ["jj resolve"
   ("x" "Resolve" config-jj-transient-do :words ("resolve") :how term)
   ("l" "List conflicts" config-jj-transient-do
    :words ("resolve" "--list") :accepts ("-r=" "--") :how view)])

(transient-define-prefix config-jj-transient-fix ()
  "jj fix: run the configured formatters."
  :scope '("fix")
  ["Arguments"
   ("-s" "Revision and descendants" "-s=" :class config-jj-transient-option)
   ("-a" "All lines" "--all-lines")
   ("-u" "Unchanged files too" "--include-unchanged-files")
   (config-jj-transient:--ignore-immutable)
   (config-jj-transient:--)]
  ["jj fix"
   ("F" "Fix" config-jj-transient-do :words ("fix"))])

;;; Looking at history ────────────────────────────────────────────────────────

(defvar config-jj-transient--search-history nil)

(cl-defun config-jj-transient--search (prompt &rest functions)
  "Show the log of the revisions matching a regexp read with PROMPT.
FUNCTIONS are the revset functions to match it with, any of which will
do.  The arguments of the log menu apply, its revisions defaulting to all."
  (let* ((args (transient-args 'config-jj-transient-log))
         (revisions (or (transient-arg-value "-r=" args) "all()"))
         (files (cdr (seq-find #'consp args)))
         (pattern (read-string prompt nil 'config-jj-transient--search-history)))
    (when (string-empty-p pattern)
      (user-error "Nothing to search for"))
    (config-jj-transient--view
     (config-jj-transient--argv
      (list "log"
            (format "-r=(%s) & (%s)" revisions
                    (mapconcat
                     (lambda (function)
                       ;; Lisp and jj strings share the escapes that matter.
                       (format "%s(regex:%S%s)" function pattern
                               (if (and files (equal function "diff_lines"))
                                   (concat ", " (mapconcat
                                                 (lambda (file) (format "(%s)" file))
                                                 files " | "))
                                 "")))
                     functions " | ")))
      (seq-remove (lambda (arg) (and (stringp arg) (string-prefix-p "-r=" arg)))
                  args)
      t nil)
     ;; Searching every diff takes seconds.
     t)))

(transient-define-suffix config-jj-transient-search-contents ()
  "Show the log of the revisions adding or removing matching lines."
  (interactive)
  (config-jj-transient--search "Changed lines matching: " "diff_lines"))

(transient-define-suffix config-jj-transient-search-descriptions ()
  "Show the log of the revisions with a matching description."
  (interactive)
  (config-jj-transient--search "Descriptions matching: " "description"))

(transient-define-suffix config-jj-transient-search ()
  "Show the log of the revisions matching in changed lines or description."
  (interactive)
  (config-jj-transient--search "Changes matching: " "diff_lines" "description"))

(transient-define-prefix config-jj-transient-log ()
  "jj log: show revision history."
  :scope '("log")
  [config-jj-transient--log-arguments
   config-jj-transient--diff-arguments]
  [(config-jj-transient:--)]
  ["jj log"
   ("l" "Log" config-jj-transient-do :words ("log") :how view)
   ("a" "All revisions" config-jj-transient-do
    :words ("log" "-r=all()")
    :accepts ("--limit=" "--reversed" "--no-graph" "--patch" diff "--")
    :how view)]
  ["Search by regexp (default: all revisions)"
   ("c" "Changed lines" config-jj-transient-search-contents)
   ("d" "Descriptions" config-jj-transient-search-descriptions)
   ("/" "Both" config-jj-transient-search)])

(transient-define-prefix config-jj-transient-evolog ()
  "jj evolog: show how a change evolved."
  :scope '("evolog")
  [config-jj-transient--log-arguments
   config-jj-transient--diff-arguments]
  ["jj evolog"
   ("v" "Evolog" config-jj-transient-do :words ("evolog") :how view)])

(transient-define-prefix config-jj-transient-show ()
  "jj show: show descriptions and diffs."
  :scope '("show")
  [["Arguments"
    (config-jj-transient:-r)
    ("-R" "Oldest first" "--reversed")]
   config-jj-transient--diff-arguments]
  ["jj show"
   ("o" "Show" config-jj-transient-do :words ("show") :how view)
   ("d" "Description only" config-jj-transient-do
    :words ("show" "--no-patch") :accepts ("-r=" "--reversed") :how view)])

(transient-define-prefix config-jj-transient-diff ()
  "jj diff and jj interdiff: compare revisions."
  :scope '("diff")
  :incompatible '(("-r=" "--from=") ("-r=" "--to="))
  [["Arguments"
    (config-jj-transient:-r)
    (config-jj-transient:--from)
    (config-jj-transient:--to)
    (config-jj-transient:--)]
   config-jj-transient--diff-arguments]
  ["Compare"
   ("=" "Contents (diff)" config-jj-transient-do :words ("diff") :how view)
   ("i" "Diffs (interdiff)" config-jj-transient-do
    :words ("interdiff") :accepts ("--from=" "--to=" diff "--") :how view)])

;;; The change at point ───────────────────────────────────────────────────────

(transient-define-suffix config-jj-transient-change-rebase ()
  "Open the rebase menu for the change at point."
  (interactive)
  (transient-setup 'config-jj-transient-rebase nil nil
                   :value (list (concat "-r=" (transient-scope)))))

;; Keys follow the main menu, except for `s', `M' and `r'.
(transient-define-prefix config-jj-transient-change ()
  "Invoke a jj command on the change at point in a jj view."
  [:description (lambda () (format "Change %s" (transient-scope)))
   ["Look"
    ("RET" "Show" config-jj-transient-show-at-point)
    ("s" "Show" config-jj-transient-show-at-point)
    ("=" "Diff to @" config-jj-transient-do
     :words ("diff" "--to=@") :accepts nil
     :read ((this-item "--from=%s")) :how view)
    ("l" "Log up to it" config-jj-transient-do
     :words ("log") :accepts nil :read ((this-item "-r=::%s")) :how view)
    ("v" "Evolog" config-jj-transient-do
     :words ("evolog") :accepts nil :read ((this-item "-r=%s")) :how view)]
   ["Work on"
    ("e" "Edit" config-jj-transient-do
     :words ("edit") :read ((this-item "-r=%s")))
    ("n" "New on it" config-jj-transient-do
     :words ("new") :read ((this-item "-r=%s")))
    ("N" "New after, inserted" config-jj-transient-do
     :words ("new") :read ((this-item "--insert-after=%s")))
    ("B" "New before, inserted" config-jj-transient-do
     :words ("new") :read ((this-item "--insert-before=%s")))
    ("b" "Set bookmark" config-jj-transient-do
     :words ("bookmark" "set") :accepts nil
     :read ((this-item "--to=%s") "Set bookmark: "))]
   ["Change"
    ("d" "Describe" config-jj-transient-do
     :words ("describe") :read ((this-item "-r=%s")))
    ("a" "Abandon" config-jj-transient-do
     :words ("abandon") :read ((this-item "-r=%s")))
    ("y" "Duplicate" config-jj-transient-do
     :words ("duplicate") :read ((this-item "-r=%s")))
    ("V" "Revert onto @" config-jj-transient-do
     :words ("revert" "--onto=@") :read ((this-item "-r=%s")))]
   ["Rewrite"
    ("M" "Squash into parent" config-jj-transient-do
     :words ("squash") :read ((this-item "-r=%s")))
    ("m" "Squash @ into it" config-jj-transient-do
     :words ("squash") :read ((this-item "--into=%s")))
    ("S" "Split" config-jj-transient-do
     :words ("split") :read ((this-item "-r=%s")) :how term)
    ("E" "Diffedit" config-jj-transient-do
     :words ("diffedit") :read ((this-item "-r=%s")) :how term)
    ("r" "Rebase…" config-jj-transient-change-rebase)]]
  ["Arguments"
   (config-jj-transient:--ignore-immutable)]
  (interactive)
  (transient-setup 'config-jj-transient-change nil nil
                   :scope (or (config-jj-transient--revision-at-point)
                              (user-error "No change here"))))

;;; Other items at point ───────────────────────────────────────────────────────

(cl-defun config-jj-transient-open-workspace ()
  "Open the root of the workspace at point."
  (interactive)
  (dired (config-jj-transient--workspace-root)))

(cl-defun config-jj-transient--workspace-root ()
  "Return the root of the workspace at point, or signal if it is gone."
  (let* ((name (config-jj-transient--item-at-point))
         (root (car (config-jj-transient--lines
                     nil "--no-pager" "--color=never"
                     "workspace" "root" (concat "--name=" name)))))
    (unless (and root (file-directory-p root))
      (user-error "jj knows no directory of workspace %s" name))
    (file-name-as-directory root)))

(transient-define-suffix config-jj-transient-update-workspace ()
  "Update the workspace at point if it is stale."
  (interactive)
  ;; jj only updates the workspace it runs in.
  (let ((default-directory (config-jj-transient--workspace-root)))
    (config-jj-transient--run '("workspace" "update-stale"))))

(cl-defun config-jj-transient-show-operation ()
  "Show the operation at point."
  (interactive)
  (config-jj-transient--view
   (list "operation" "show" (config-jj-transient--item-at-point))))

(transient-define-suffix config-jj-transient-push-to-remote ()
  "Open the push menu for the remote at point."
  (interactive)
  (transient-setup 'config-jj-transient-push nil nil
                   :value (list (concat "--remote=" (transient-scope)))))

;; Names are quoted for jj as each subcommand parses them: as a pattern,
;; where a bare name is a glob, as a symbol, or not at all.
(transient-define-prefix config-jj-transient-this-workspace ()
  "Invoke a jj command on the workspace at point."
  [:description (lambda () (format "Workspace %s" (transient-scope)))
   ["Look"
    ("RET" "Open" config-jj-transient-open-workspace)
    ("c" "Its change…" config-jj-transient-change)]
   ["Manage"
    ("u" "Update stale" config-jj-transient-update-workspace)
    ("f" "Forget, keeping its files" config-jj-transient-do
     :words ("workspace" "forget") :read ((this-item "%s")))
    ("k" "Remove, deleting its files" config-jj-transient-do
     :words ("workspace" "remove") :read ((this-item "%s"))
     :confirm "Remove this workspace and delete its files from disk? ")]]
  (interactive)
  (transient-setup 'config-jj-transient-this-workspace nil nil
                   :scope (config-jj-transient--item-at-point)))

(transient-define-prefix config-jj-transient-this-bookmark ()
  "Invoke a jj command on the bookmark at point."
  [:description (lambda () (format "Bookmark %s" (transient-scope)))
   ["Look"
    ("RET" "Show" config-jj-transient-show-at-point)
    ("l" "Log up to it" config-jj-transient-do
     :words ("log") :read ((this-item "-r=::%S")) :how view)
    ("c" "Its change…" config-jj-transient-change)]
   ["Manage"
    ("m" "Move to" config-jj-transient-do
     :words ("bookmark" "move") :read ((this-item "exact:%S") "--to"))
    ("r" "Rename" config-jj-transient-do
     :words ("bookmark" "rename") :read ((this-item "%S") "New name: "))
    ("d" "Delete" config-jj-transient-do
     :words ("bookmark" "delete") :read ((this-item "exact:%S")))
    ("f" "Forget" config-jj-transient-do
     :words ("bookmark" "forget") :read ((this-item "exact:%S")))]]
  (interactive)
  (transient-setup 'config-jj-transient-this-bookmark nil nil
                   :scope (config-jj-transient--item-at-point)))

(transient-define-prefix config-jj-transient-this-tag ()
  "Invoke a jj command on the tag at point."
  [:description (lambda () (format "Tag %s" (transient-scope)))
   ["Look"
    ("RET" "Show" config-jj-transient-show-at-point)
    ("l" "Log up to it" config-jj-transient-do
     :words ("log") :read ((this-item "-r=::%S")) :how view)
    ("c" "Its change…" config-jj-transient-change)]
   ["Manage"
    ("m" "Move to" config-jj-transient-do
     :words ("tag" "set" "--allow-move") :read ("-r" (this-item "%S")))
    ("d" "Delete" config-jj-transient-do
     :words ("tag" "delete") :read ((this-item "exact:%S")))]]
  (interactive)
  (transient-setup 'config-jj-transient-this-tag nil nil
                   :scope (config-jj-transient--item-at-point)))

(transient-define-prefix config-jj-transient-this-operation ()
  "Invoke a jj command on the operation at point."
  [:description (lambda () (format "Operation %s" (transient-scope)))
   ["Look"
    ("RET" "Show" config-jj-transient-show-operation)
    ("d" "Diff since" config-jj-transient-do
     :words ("operation" "diff") :read ((this-item "--from=%s")) :how view)]
   ["Rewind"
    ("r" "Restore" config-jj-transient-do
     :words ("operation" "restore") :read ((this-item "%s")))
    ("v" "Revert" config-jj-transient-do
     :words ("operation" "revert") :read ((this-item "%s")))]]
  (interactive)
  (transient-setup 'config-jj-transient-this-operation nil nil
                   :scope (config-jj-transient--item-at-point)))

(transient-define-prefix config-jj-transient-this-remote ()
  "Invoke a jj command on the Git remote at point."
  [:description (lambda () (format "Remote %s" (transient-scope)))
   ["Sync"
    ("f" "Fetch" config-jj-transient-do
     :words ("git" "fetch") :read ((this-item "--remote=exact:%S")))
    ("p" "Push…" config-jj-transient-push-to-remote)]
   ["Manage"
    ("r" "Rename" config-jj-transient-do
     :words ("git" "remote" "rename") :read ((this-item "%s") "New name: "))
    ("u" "Set URL" config-jj-transient-do
     :words ("git" "remote" "set-url") :read ((this-item "%s") "URL: "))
    ("k" "Remove" config-jj-transient-do
     :words ("git" "remote" "remove") :read ((this-item "%s"))
     :confirm "Remove this remote and forget its bookmarks? ")]]
  (interactive)
  (transient-setup 'config-jj-transient-this-remote nil nil
                   :scope (config-jj-transient--item-at-point)))

;;; Bookmarks, tags and files ─────────────────────────────────────────────────

(transient-define-prefix config-jj-transient-bookmark ()
  "jj bookmark: manage bookmarks."
  :scope '("bookmark" "move")
  ["Arguments"
   ("-t" "Target (create, set, move, advance)" config-jj-transient:--to)
   ("-a" "All remotes (list)" "--all-remotes")
   ("-R" "Remote bookmarks too (forget)" "--include-remotes")]
  [["Move"
    ("s" "Set" config-jj-transient-do
     :words ("bookmark" "set") :accepts ("--to=") :read ("Set bookmark: "))
    ("c" "Create" config-jj-transient-do
     :words ("bookmark" "create") :accepts ("--to=")
     :read ("Create bookmark: "))
    ("m" "Move" config-jj-transient-do
     :words ("bookmark" "move") :accepts ("--to=") :read ("Move bookmark: "))
    ("M" "Move from revision" config-jj-transient-do
     :words ("bookmark" "move") :accepts ("--to=") :read ("--from"))
    ("a" "Advance closest" config-jj-transient-do
     :words ("bookmark" "advance") :accepts ("--to="))]
   ["Manage"
    ("b" "List" config-jj-transient-do
     :words ("bookmark" "list") :accepts ("--all-remotes") :how view)
    ("r" "Rename" config-jj-transient-do
     :words ("bookmark" "rename") :accepts nil
     :read ("Rename bookmark: " "New name: "))
    ("d" "Delete" config-jj-transient-do
     :words ("bookmark" "delete") :accepts nil :read ("Delete bookmark: "))
    ("f" "Forget" config-jj-transient-do
     :words ("bookmark" "forget") :accepts ("--include-remotes")
     :read ("Forget bookmark: "))]
   ["Remote"
    ("t" "Track" config-jj-transient-do
     :words ("bookmark" "track") :accepts nil :read ("Track bookmark: "))
    ("u" "Untrack" config-jj-transient-do
     :words ("bookmark" "untrack") :accepts nil
     :read ("Untrack bookmark: "))]])

(transient-define-prefix config-jj-transient-tag ()
  "jj tag: manage tags."
  :scope '("tag" "set")
  ["Arguments (set)"
   (config-jj-transient:-r)
   ("-m" "Allow moving" "--allow-move")]
  ["jj tag"
   ("t" "List" config-jj-transient-do
    :words ("tag" "list") :accepts nil :how view)
   ("s" "Set" config-jj-transient-do :words ("tag" "set") :read ("Set tag: "))
   ("d" "Delete" config-jj-transient-do
    :words ("tag" "delete") :accepts nil :read ("Delete tag: "))])

(transient-define-prefix config-jj-transient-file ()
  "jj file: operate on files in a revision."
  :scope '("file" "list")
  ["Arguments"
   ("-r" "Revision (not track, untrack)" config-jj-transient:-r)]
  [["Look"
    ("f" "List" config-jj-transient-do :words ("file" "list") :how view)
    ("s" "Show" config-jj-transient-show-file)
    ("a" "Blame" config-jj-transient-blame-file)
    ("/" "Search" config-jj-transient-do
     :words ("file" "search" "--line-number") :read ("--pattern") :how view)]
   ["Change"
    ("t" "Track" config-jj-transient-do
     :words ("file" "track") :accepts nil :read ("Track fileset: "))
    ("u" "Untrack" config-jj-transient-do
     :words ("file" "untrack") :accepts nil :read (filesets))
    ("x" "Set executable" config-jj-transient-do
     :words ("file" "chmod" "x") :read (filesets))
    ("n" "Set not executable" config-jj-transient-do
     :words ("file" "chmod" "n") :read (filesets))
    ("d" "Delete" config-jj-transient-do
     :words ("file" "delete") :read (filesets))]])

;;; The current file ──────────────────────────────────────────────────────────

(cl-defun config-jj-transient--version (revset file)
  "Return (COMMIT LABEL PRESENT) for the first revision in REVSET, or nil.
PRESENT is nil if FILE, relative to the root, does not exist there."
  (when-let*
      ((line (car (config-jj-transient--lines
                   nil "--no-pager" "--color=never"
                   "--config=ui.log-word-wrap=false" "log" "--no-graph"
                   "--limit=1" (concat "-r=" revset)
                   (format "--template=%s"
                           (string-join
                            `("commit_id"
                              ,(format "if(self.files(%S), \"present\")"
                                       (config-jj-org-link--fileset file))
                              "change_id.short(8)"
                              "author.timestamp().local().format(\"%Y-%m-%d\")"
                              "author.name()"
                              "description.first_line()")
                            " ++ \"\\t\" ++ "))))))
    (pcase-let ((`(,commit ,present . ,label) (split-string line "\t")))
      (list commit (string-join label "  ") (not (string-empty-p present))))))

(cl-defun config-jj-transient--adjacent-version (direction commit file)
  "Return the version of FILE next to COMMIT, or nil.
DIRECTION is `previous' or `next'; a nil COMMIT is the working copy.
Only `@-' and its ancestors count, as `@' is the working-copy file, and
revisions deleting FILE are skipped."
  (cl-loop
   for from = commit then (car version)
   for version = (config-jj-transient--version
                  (format (pcase-exhaustive direction
                            ('previous "::%s- & files(%s)")
                            ('next "roots((%1$s:: ~ %1$s) & ::@- & files(%2$s))"))
                          (or from "@") (config-jj-org-link--fileset file))
                  file)
   while version
   when (nth 2 version) return version))

(cl-defun config-jj-transient--replace-snapshot (show)
  "Call SHOW to select another version of the file, keeping the line.
The snapshot being left is killed, so that stepping leaves no trail.
If it was being blamed, so is the one shown instead."
  (let ((old (and config-jj-transient--snapshot (current-buffer)))
        (blame (bound-and-true-p config-jj-blame-mode))
        (line (line-number-at-pos nil t))
        (column (current-column)))
    (funcall show)
    (when (and blame config-jj-transient--snapshot)
      (config-jj-blame-mode))
    (save-restriction
      (widen)
      (goto-char (point-min))
      (forward-line (1- line))
      (move-to-column column))
    (unless (or (null old) (eq old (current-buffer)) (get-buffer-window old t))
      (kill-buffer old))))

(cl-defun config-jj-transient--show-version (version file)
  "Show FILE, relative to the root, as of VERSION in this window."
  (pcase-let ((`(,commit ,label) version)
              (root (expand-file-name (config-jj-transient--root)))
              (display-buffer-overriding-action '(display-buffer-same-window)))
    (config-jj-org-link--show-snapshot root commit file)
    ;; A reused buffer has lost its blame mode, but not the overlays.
    (remove-overlays (point-min) (point-max) 'config-jj-blame t)
    (setq config-jj-transient--snapshot (cons commit file)
          header-line-format (string-replace
                              "%" "%%" (format " %s  %s" file label)))
    (setq-local config-jj-blame-source (cons (expand-file-name file root) commit))
    (config-jj-transient-snapshot-mode)))

(cl-defun config-jj-transient--version-at (revset file)
  "Return the version of FILE at REVSET, or signal if it has none."
  (let ((version (config-jj-transient--version revset file)))
    (unless (nth 2 version)
      (user-error "No %s at %s" file revset))
    version))

(cl-defun config-jj-transient--step-to-version (version file)
  "Show VERSION of FILE instead of the version in this window."
  (config-jj-transient--replace-snapshot
   (lambda () (config-jj-transient--show-version version file))))

(cl-defun config-jj-transient--root-file ()
  "Return the current file relative to the root."
  (require 'config-jj-org-link)
  (or (cdr config-jj-transient--snapshot)
      (file-relative-name (or (config-jj-transient--visited-file)
                              (user-error "This buffer is not about a file"))
                          (config-jj-transient--root))))

(cl-defun config-jj-transient-previous-version ()
  "Show the current file as of the previous change that touched it."
  (interactive)
  (let ((file (config-jj-transient--root-file)))
    (config-jj-transient--step-to-version
     (or (config-jj-transient--adjacent-version
          'previous (car config-jj-transient--snapshot) file)
         (user-error "No earlier version of %s" file))
     file)))

(cl-defun config-jj-transient-next-version ()
  "Show the next version of a snapshot, the last being the file itself."
  (interactive)
  (let ((file (config-jj-transient--root-file)))
    (if-let* ((commit (or (car config-jj-transient--snapshot)
                          (user-error "This is the newest version of %s" file)))
              (version (config-jj-transient--adjacent-version
                        'next commit file)))
        (config-jj-transient--step-to-version version file)
      (config-jj-transient-visit-file))))

(cl-defun config-jj-transient-goto-version (revset)
  "Show the current file as of REVSET."
  (interactive (list (config-jj-transient--complete
                      '("file" "show" "-r" "") "Version at: ")))
  (let ((file (config-jj-transient--root-file)))
    (config-jj-transient--step-to-version
     (config-jj-transient--version-at revset file) file)))

(cl-defun config-jj-transient-visit-file ()
  "Visit the working-copy file of the current snapshot."
  (interactive)
  (let ((path (expand-file-name (config-jj-transient--root-file)
                                (config-jj-transient--root))))
    (unless (file-exists-p path)
      (user-error "%s is not in the working copy" path))
    (config-jj-transient--replace-snapshot (lambda () (find-file path)))))

(cl-defun config-jj-transient--open-file (path revset)
  "Show the file at PATH as of REVSET, or visit it if that is nil."
  (require 'config-jj-org-link)
  (if (null revset)
      (find-file path)
    (let ((file (file-relative-name path (config-jj-transient--root))))
      (config-jj-transient--show-version
       (config-jj-transient--version-at revset file) file))))

(cl-defun config-jj-transient-visit-listed-file ()
  "Visit the file at point in a jj view, as of the revision it lists."
  (interactive)
  (let ((path (expand-file-name (or (config-jj-transient--listed-file)
                                    (user-error "No file here"))))
        (revset (config-jj-transient--listed-revset)))
    (unless (or revset (file-exists-p path))
      (user-error "%s is not in the working copy" path))
    (config-jj-transient--open-file path revset)))

(transient-define-suffix config-jj-transient-show-file (path &optional revset)
  "Show PATH as of REVSET, by default the working copy, as a snapshot."
  (interactive
   (list (car (config-jj-transient--read 'path '("file" "show")))
         (transient-arg-value "-r=" (transient-args 'config-jj-transient-file))))
  (config-jj-transient--open-file path (or revset "@")))

(transient-define-suffix config-jj-transient-blame-file (path &optional revset)
  "Blame PATH, as of REVSET if the menu has a revision."
  (interactive
   (list (car (config-jj-transient--read 'path '("file" "annotate")))
         (transient-arg-value "-r=" (transient-args 'config-jj-transient-file))))
  (require 'config-jj-blame-mode)
  (config-jj-transient--open-file path revset)
  (unless config-jj-blame-mode (config-jj-blame-mode)))

(cl-defun config-jj-transient-quit-snapshot ()
  "Leave the blame of a snapshot, or else the snapshot itself."
  (interactive)
  (if (bound-and-true-p config-jj-blame-mode)
      (config-jj-blame-mode -1)
    (kill-current-buffer)))

(defvar config-jj-transient-snapshot-mode-map (make-sparse-keymap)
  "Keymap active while `config-jj-transient-snapshot-mode' is on.")

(define-minor-mode config-jj-transient-snapshot-mode
  "Minor mode for buffers showing a file as of some revision."
  :lighter " jj-snapshot"
  (when (fboundp 'evil-normalize-keymaps)
    (evil-normalize-keymaps)))

(cl-defun config-jj-transient--snapshot-p ()
  "Return non-nil in a buffer showing a file as of some revision."
  config-jj-transient--snapshot)

(cl-defun config-jj-transient--one-file-p ()
  "Return non-nil if the current buffer shows one file."
  (or config-jj-transient--snapshot (config-jj-transient--visited-file)))

(transient-define-suffix config-jj-transient-file-diff ()
  "Open the diff menu, limited to the current file."
  (interactive)
  (transient-setup 'config-jj-transient-diff nil nil
                   :value (list (concat "-r=" (config-jj-transient--current-revision))
                                (config-jj-transient--current-filesets))))

(transient-define-suffix config-jj-transient-file-log ()
  "Open the log menu, limited to the current file."
  (interactive)
  (transient-setup 'config-jj-transient-log nil nil
                   :value (list (concat "-r=::" (config-jj-transient--current-revision))
                                (config-jj-transient--current-filesets))))

;; Keys follow `magit-file-dispatch', then the main menu.
(transient-define-prefix config-jj-transient-file-dispatch ()
  "Invoke a jj command on the visited, listed or marked files, or snapshot.
Elsewhere, fall back to `config-jj-transient'."
  :refresh-suffixes t
  [["Change"
    :if-not config-jj-transient--snapshot-p
    ("s" "Squash into parent" config-jj-transient-do
     :words ("squash") :read (this-files))
    ("m" "Squash into" config-jj-transient-do
     :words ("squash") :read ("--into" this-files))
    ("A" "Absorb" config-jj-transient-do :words ("absorb") :read (this-files))
    ("S" "Split off" config-jj-transient-do :words ("split") :read (this-files))
    ("c" "Commit" config-jj-transient-do :words ("commit") :read (this-files))
    ("r" "Restore from parent" config-jj-transient-do
     :words ("restore") :read (this-files))
    ("E" "Diffedit" config-jj-transient-do
     :words ("diffedit") :read (this-files) :how term)
    ("x" "Resolve" config-jj-transient-do
     :words ("resolve") :read (this-files) :how term)]
   ["File"
    :if-not config-jj-transient--snapshot-p
    (", c" "Restore from" config-jj-transient-do
     :words ("restore") :read ("--from" this-files))
    (", t" "Track" config-jj-transient-do
     :words ("file" "track") :read (this-files))
    (", x" "Untrack" config-jj-transient-do
     :words ("file" "untrack") :read (this-files))
    ;; jj has no such command: it notices.
    (", r" "Rename" rename-visited-file :if config-jj-transient--one-file-p)
    (", k" "Delete" config-jj-transient-do
     :words ("file" "delete") :read (this-files))]
   ["File"
    :if config-jj-transient--snapshot-p
    (", c" "Restore this version" config-jj-transient-do
     :words ("restore") :read ((this-revision "--from=%s") this-files))]
   ["Inspect"
    ("D" "Diff…" config-jj-transient-file-diff)
    ("d" "Diff" config-jj-transient-do
     :words ("diff") :read ((this-revision "-r=%s") this-files) :how view)
    ("L" "Log…" config-jj-transient-file-log)
    ("l" "Log" config-jj-transient-do
     :words ("log") :read ((this-revision "-r=::%s") this-files) :how view)
    ("g" "Status" config-jj-transient-do :words ("status") :how view)]
   ["Blame"
    :if config-jj-transient--one-file-p
    ("b" "Blame" config-jj-blame-mode)
    ("o" "Show change of line" config-jj-transient-do
     :words ("show") :read (this-line) :how view)
    ("e" "Edit change of line" config-jj-transient-do
     :words ("edit") :read (this-line))]
   ["Navigate"
    :if config-jj-transient--one-file-p
    ("p" "Previous version" config-jj-transient-previous-version :transient t)
    ("n" "Next version" config-jj-transient-next-version :transient t
     :if config-jj-transient--snapshot-p)
    ("v" "Go to version" config-jj-transient-goto-version)
    ("V" "Go to file" config-jj-transient-visit-file
     :if config-jj-transient--snapshot-p)]]
  (interactive)
  (transient-setup (if (and (locate-dominating-file default-directory ".jj")
                            (config-jj-transient--current-files))
                       'config-jj-transient-file-dispatch
                     'config-jj-transient)))

;;; Repository ────────────────────────────────────────────────────────────────

(transient-define-prefix config-jj-transient-fetch ()
  "jj git fetch: fetch from Git remotes."
  :scope '("git" "fetch")
  :incompatible '(("--remote=" "--all-remotes"))
  ["Arguments"
   ("-r" "Remote" "--remote=" :class config-jj-transient-option)
   ("-a" "All remotes" "--all-remotes")
   ("-t" "Tracked only" "--tracked")]
  ["jj git fetch"
   ("f" "Fetch" config-jj-transient-do :words ("git" "fetch"))
   ("b" "Branch" config-jj-transient-do
    :words ("git" "fetch") :accepts ("--remote=" "--all-remotes")
    :read ("--branch"))])

(transient-define-prefix config-jj-transient-push ()
  "jj git push: push to a Git remote."
  :scope '("git" "push")
  ["Arguments"
   ("-n" "Dry run" "--dry-run")
   ("-r" "Remote" "--remote=" :class config-jj-transient-option)
   ("-e" "Allow empty descriptions" "--allow-empty-description")
   ("-p" "Allow private commits" "--allow-private")
   ("-c" "Allow conflicts" "--allow-conflicts")]
  [["Push"
    ("p" "Default bookmarks" config-jj-transient-do :words ("git" "push"))
    ("b" "Bookmark" config-jj-transient-do
     :words ("git" "push") :read ("--bookmark"))
    ("r" "Bookmarks at revisions" config-jj-transient-do
     :words ("git" "push") :read ("-r"))
    ("c" "Change, as a new bookmark" config-jj-transient-do
     :words ("git" "push") :read ("--change"))
    ("N" "NAME=REVISION" config-jj-transient-do
     :words ("git" "push") :read ("--named"))]
   ["Push every"
    ("t" "Tracked bookmark" config-jj-transient-do
     :words ("git" "push" "--tracked"))
    ("d" "Deleted bookmark" config-jj-transient-do
     :words ("git" "push" "--deleted"))
    ("a" "Bookmark" config-jj-transient-do :words ("git" "push" "--all"))]])

(transient-define-prefix config-jj-transient-git ()
  "jj git: synchronize with Git remotes."
  [["Sync"
    ("f" "Fetch…" config-jj-transient-fetch)
    ("p" "Push…" config-jj-transient-push)]
   ["Remotes"
    ("g" "List" config-jj-transient-do
     :words ("git" "remote" "list") :how view)
    ("a" "Add" config-jj-transient-do
     :words ("git" "remote" "add") :read ("Remote name: " "URL: "))
    ("r" "Rename" config-jj-transient-do
     :words ("git" "remote" "rename") :read ("Rename remote: " "New name: "))
    ("u" "Set URL" config-jj-transient-do
     :words ("git" "remote" "set-url") :read ("Remote: " "URL: "))
    ("k" "Remove" config-jj-transient-do
     :words ("git" "remote" "remove") :read ("Remove remote: ")
     :confirm "Remove a remote and forget its bookmarks? ")]])

(transient-define-prefix config-jj-transient-workspace ()
  "jj workspace: manage workspaces."
  :scope '("workspace" "add")
  ["Arguments (add)"
   ("-r" "Parents" config-jj-transient:-r)
   ("-n" "Name" "--name=")
   (config-jj-transient:--message)
   ("-c" "With a Git worktree" "--colocate")]
  ["jj workspace"
   ("w" "List" config-jj-transient-do
    :words ("workspace" "list") :accepts nil :how view)
   ("a" "Add" config-jj-transient-do
    :words ("workspace" "add") :read (directory))
   ("r" "Rename this one" config-jj-transient-do
    :words ("workspace" "rename") :accepts nil :read ("New name: "))
   ("u" "Update stale" config-jj-transient-do
    :words ("workspace" "update-stale") :accepts nil)
   ("f" "Forget, keeping its files" config-jj-transient-do
    :words ("workspace" "forget") :accepts nil :read ("Forget workspace: "))
   ("k" "Remove, deleting its files" config-jj-transient-do
    :words ("workspace" "remove") :accepts nil :read ("Remove workspace: ")
    :confirm "Remove a workspace and delete its files from disk? ")])

(transient-define-prefix config-jj-transient-operation ()
  "jj operation: inspect and rewind the operation log."
  [["Arguments"
    ("-n" "Limit (log)" "--limit=" :reader transient-read-number-N+)
    ("-d" "Show what changed (log)" "--op-diff")
    ("-G" "No graph" "--no-graph")
    ("-p" "Patch" "--patch")]
   config-jj-transient--diff-arguments]
  [["Look"
    ("p" "Log" config-jj-transient-do :words ("operation" "log") :how view)
    ("s" "Show" config-jj-transient-do
     :words ("operation" "show") :accepts ("--no-graph" "--patch" diff)
     :read ("Show operation: ") :how view)
    ("d" "Diff since" config-jj-transient-do
     :words ("operation" "diff") :accepts ("--no-graph" "--patch" diff)
     :read ("--from") :how view)]
   ["Rewind"
    ("r" "Restore" config-jj-transient-do
     :words ("operation" "restore") :accepts nil
     :read ("Restore operation: "))
    ("v" "Revert" config-jj-transient-do
     :words ("operation" "revert") :accepts nil
     :read ("Revert operation: "))]])

;;; Entry point ───────────────────────────────────────────────────────────────

;; Keys follow the `--jj' menu where both have the command.
(transient-define-prefix config-jj-transient ()
  "Dispatch to the jj command line."
  [["Change"
    ("n" "New…" config-jj-transient-new)
    ("c" "Commit…" config-jj-transient-commit)
    ("d" "Describe…" config-jj-transient-describe)
    ("e" "Edit" config-jj-transient-do :words ("edit") :read ("-r"))
    ("a" "Abandon…" config-jj-transient-abandon)
    ("y" "Duplicate…" config-jj-transient-duplicate)
    ("V" "Revert…" config-jj-transient-revert)
    ("M" "Metadata…" config-jj-transient-metaedit)
    ("m" "Next, previous…" config-jj-transient-move)]
   ["Rewrite"
    ("s" "Squash…" config-jj-transient-squash)
    ("S" "Split…" config-jj-transient-split)
    ("A" "Absorb…" config-jj-transient-absorb)
    ("R" "Rebase…" config-jj-transient-rebase)
    ("r" "Restore…" config-jj-transient-restore)
    ("E" "Diffedit…" config-jj-transient-diffedit)
    ("P" "Parents…" config-jj-transient-parents)
    ("@" "Arrange" config-jj-transient-do :words ("arrange") :how term)
    ("F" "Fix…" config-jj-transient-fix)]
   ["Look"
    ("." "Status" config-jj-transient-do :words ("status") :how view)
    ("l" "Log…" config-jj-transient-log)
    ("o" "Show…" config-jj-transient-show)
    ("=" "Diff…" config-jj-transient-diff)
    ("v" "Evolog…" config-jj-transient-evolog)]
   ["Conflicts"
    ("x" "Resolve…" config-jj-transient-resolve)
    ("C" "Converge" config-jj-transient-do :words ("converge") :how term)]
   ["More"
    ("u" "Undo" config-jj-transient-do :words ("undo"))
    ("U" "Redo" config-jj-transient-do :words ("redo"))
    ("b" "Bookmarks…" config-jj-transient-bookmark)
    ("t" "Tags…" config-jj-transient-tag)
    ("f" "Files…" config-jj-transient-file)
    ("g" "Git…" config-jj-transient-git)
    ("w" "Workspaces…" config-jj-transient-workspace)
    ("p" "Operations…" config-jj-transient-operation)
    ("!" "Run jj command" --evil-async-jj-command)
    ("$" "Process log" config-jj-transient-process-log)]])

(with-eval-after-load 'evil
  (general-define-key
   :states 'normal
   :keymaps '(config-jj-transient-view-mode-map
              config-jj-transient-diff-mode-map
              config-jj-transient-grep-mode-map)
   "q"  #'quit-window
   "gr" #'revert-buffer)
  ;; In a diff, RET visits the changed line instead.
  (general-define-key
   :states 'normal
   :keymaps 'config-jj-transient-change-mode-map
   "RET" #'config-jj-transient-change
   "SPC" #'config-jj-transient-change)
  (general-define-key
   :states 'normal
   :keymaps 'config-jj-transient-workspace-mode-map
   "RET" #'config-jj-transient-open-workspace
   "SPC" #'config-jj-transient-this-workspace)
  (general-define-key
   :states 'normal
   :keymaps 'config-jj-transient-bookmark-mode-map
   "RET" #'config-jj-transient-show-at-point
   "SPC" #'config-jj-transient-this-bookmark)
  (general-define-key
   :states 'normal
   :keymaps 'config-jj-transient-tag-mode-map
   "RET" #'config-jj-transient-show-at-point
   "SPC" #'config-jj-transient-this-tag)
  (general-define-key
   :states 'normal
   :keymaps 'config-jj-transient-operation-mode-map
   "RET" #'config-jj-transient-show-operation
   "SPC" #'config-jj-transient-this-operation)
  (general-define-key
   :states 'normal
   :keymaps 'config-jj-transient-remote-mode-map
   "RET" #'config-jj-transient-this-remote
   "SPC" #'config-jj-transient-this-remote)
  (general-define-key
   :states 'normal
   :keymaps 'config-jj-transient-file-mode-map
   "RET" #'config-jj-transient-visit-listed-file
   "SPC" #'config-jj-transient-file-dispatch)
  (general-define-key
   :states 'normal
   :keymaps 'config-jj-transient-grep-mode-map
   "RET" #'compile-goto-error)
  (general-define-key
   :states 'normal
   :keymaps 'config-jj-transient-snapshot-mode-map
   "q"  #'config-jj-transient-quit-snapshot
   "[[" #'config-jj-transient-previous-version
   "]]" #'config-jj-transient-next-version))

(provide 'config-jj-transient)
