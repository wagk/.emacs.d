;;; config-jj-transient-tests.el --- config-jj-transient test cases  -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'ert)
(require 'config-jj-transient)

;; Run these in a throwaway Emacs: they start jj many times, those tagged
;; `:slow' hundreds, and switch windows.  None types through a menu, as
;; that could leave it open: suffixes are looked up by key and called.

(defmacro config-jj-transient-tests--with-repo (&rest body)
  "Run BODY in a throwaway jj repo holding one commit bookmarked `main'."
  (declare (indent 0) (debug t))
  `(let* ((dir (file-name-as-directory (make-temp-file "jj-transient-" t)))
          (default-directory dir))
     (unwind-protect
         (progn
           (config-jj-transient-tests--jj "git" "init" ".")
           (write-region "a\n" nil (expand-file-name "a.txt") nil 'silent)
           (write-region "b\n" nil (expand-file-name "b (1).txt") nil 'silent)
           (config-jj-transient-tests--jj "commit" "--message=first")
           (config-jj-transient-tests--jj "bookmark" "create" "main" "--to=@-")
           ,@body)
       (delete-directory dir t))))

(defun config-jj-transient-tests--jj (&rest args)
  "Run jj with ARGS, returning its output, and signal if it fails."
  (with-temp-buffer
    (unless (eq 0 (apply #'process-file "jj" nil t nil
                         "--no-pager" "--color=never" args))
      (error "jj %S failed: %s" args (buffer-string)))
    (buffer-string)))

(defun config-jj-transient-tests--prefixes ()
  "Return every transient prefix defined by config-jj-transient.
The file menu depends on its buffer, so it has its own tests too."
  (let (acc)
    (mapatoms (lambda (sym)
                (when (and (get sym 'transient--prefix)
                           (string-prefix-p "config-jj-transient"
                                            (symbol-name sym)))
                  (push sym acc))))
    (sort acc #'string<)))

(defun config-jj-transient-tests--actions (prefix)
  "Return the `config-jj-transient-do' suffixes of PREFIX."
  (seq-filter (lambda (obj) (eq (oref obj command) 'config-jj-transient-do))
              (transient-suffixes prefix)))

(defun config-jj-transient-tests--flags (prefix)
  "Return the arguments offered by PREFIX, with switches expanded."
  (cl-loop for obj in (transient-suffixes prefix)
           append (cond ((cl-typep obj 'transient-switches)
                         (mapcar (lambda (choice)
                                   (format (oref obj argument-format) choice))
                                 (oref obj choices)))
                        ((cl-typep obj 'transient-files) nil)
                        ((cl-typep obj 'transient-argument)
                         (list (oref obj argument))))))

(defun config-jj-transient-tests--suffix (prefix key)
  "Return the suffix PREFIX shows on KEY in the current buffer."
  (seq-find (lambda (obj) (and (equal key (oref obj key))
                               (not (oref obj inactive))))
            (transient-suffixes prefix)))

(defun config-jj-transient-tests--press (prefix key &optional args)
  "Call the suffix on KEY of PREFIX, whose value is ARGS.
Return its (HOW . ARGV), or the (PREFIX . VALUE) of the menu it opens.
Every prompt is answered with \"main\"."
  (let* ((suffix (or (config-jj-transient-tests--suffix prefix key)
                     (error "%s has no %s here" prefix key)))
         (transient-current-command prefix)
         result)
    (cl-letf (((symbol-function 'transient-suffix-object)
               (lambda (&rest _) suffix))
              ((symbol-function 'transient-args) (lambda (_) args))
              ((symbol-function 'this-command-keys) (lambda () (kbd key)))
              ((symbol-function 'transient-setup)
               (lambda (name &optional _ _ &rest params)
                 (setq result (cons name (plist-get params :value)))))
              ((symbol-function 'completing-read) (lambda (&rest _) "main"))
              ((symbol-function 'config-jj-transient--run)
               (lambda (argv) (setq result (cons 'run argv))))
              ((symbol-function 'config-jj-transient--view)
               (lambda (argv) (setq result (cons 'view argv))))
              ((symbol-function 'config-jj-transient--term)
               (lambda (argv) (setq result (cons 'term argv)))))
      (call-interactively (oref suffix command)))
    result))

(ert-deftest config-jj-transient-flags-exist ()
  "Every flag an action can send is documented by `jj SUBCOMMAND --help'."
  :tags '(:slow)
  (let ((help (make-hash-table :test #'equal))
        missing)
    (dolist (prefix (config-jj-transient-tests--prefixes))
      (dolist (action (config-jj-transient-tests--actions prefix))
        (let* ((words (oref action words))
               (subcommand (seq-take-while
                            (lambda (w) (not (string-prefix-p "-" w))) words))
               (flags (append
                       (seq-filter (lambda (w) (string-prefix-p "-" w)) words)
                       (cl-loop for r in (oref action read)
                                for flag = (pcase r
                                             (`(,(or 'this-revision 'this-item)
                                                ,format)
                                              format)
                                             ((pred stringp) r))
                                when (and flag (string-prefix-p "-" flag))
                                collect flag)
                       (seq-filter (lambda (f)
                                     (config-jj-transient--accepts-p
                                      (oref action accepts) f))
                                   (config-jj-transient-tests--flags prefix)))))
          (dolist (flag flags)
            (let ((text (with-memoization (gethash subcommand help)
                          (apply #'config-jj-transient-tests--jj
                                 (append subcommand '("--help")))))
                  (name (car (split-string flag "="))))
              (unless (string-match-p
                       (rx (or bol (not (any alnum "-")))
                           (literal name)
                           (or eol (not (any alnum "-"))))
                       text)
                (push (list prefix subcommand flag) missing)))))))
    (should-not missing)))

(defun config-jj-transient-tests--flag-pairs ()
  "Return an argv for every pair of flags a menu lets one set together.
A bogus `--at-operation' stops jj after parsing, so none does anything."
  (let (acc)
    (dolist (prefix (config-jj-transient-tests--prefixes))
      (let ((exclusive
             (append (oref (get prefix 'transient--prefix) incompatible)
                     ;; One infix cycles through its choices.
                     (cl-loop for obj in (transient-suffixes prefix)
                              when (cl-typep obj 'transient-switches)
                              collect (mapcar
                                       (lambda (choice)
                                         (format (oref obj argument-format)
                                                 choice))
                                       (oref obj choices))))))
        (dolist (action (config-jj-transient-tests--actions prefix))
          (let ((flags (seq-filter
                        (lambda (f)
                          (config-jj-transient--accepts-p
                           (oref action accepts) f))
                        (config-jj-transient-tests--flags prefix)))
                (read (cl-loop for item in (oref action read)
                               collect (if (and (stringp item)
                                                (string-prefix-p "-" item))
                                           (concat item "=1=1")
                                         "x")))
                (value (lambda (f) (if (string-suffix-p "=" f) (concat f "1") f))))
            (cl-loop
             for (a . rest) on flags
             do (dolist (b (or rest (list a)))
                  (unless (seq-some (lambda (set)
                                      (and (member a set) (member b set)))
                                    exclusive)
                    (push (append '("--at-operation=ffffffffffff")
                                  (oref action words)
                                  (mapcar value (seq-uniq (list a b)))
                                  read)
                          acc))))))))
    (nreverse acc)))

(ert-deftest config-jj-transient-flags-combine ()
  "jj accepts together whatever flags a menu lets one set together."
  :tags '(:slow)
  (config-jj-transient-tests--with-repo
    (should-not
     (cl-loop for argv in (config-jj-transient-tests--flag-pairs)
              when (with-temp-buffer
                     (setq default-directory dir)
                     (apply #'process-file "jj" nil t nil argv)
                     (string-match-p "cannot be used with" (buffer-string)))
              collect argv))))

(ert-deftest config-jj-transient-option-completion-context ()
  "Reading an option asks jj about that flag of that subcommand."
  (let (asked)
    (cl-letf (((symbol-function 'config-jj-transient--complete)
               (lambda (argv &rest _) (push argv asked) "x")))
      (pcase-dolist (`(,prefix ,key) '((config-jj-transient-rebase "-s")
                                       (config-jj-transient-bookmark "-t")))
        (let* ((transient--prefix (get prefix 'transient--prefix))
               (scope (oref transient--prefix scope)))
          (cl-letf (((symbol-function 'transient-scope) (lambda (&rest _) scope)))
            (transient-infix-read
             (config-jj-transient-tests--suffix prefix key))))))
    (should (equal asked '(("bookmark" "move" "--to" "")
                           ("rebase" "-s" ""))))))

(ert-deftest config-jj-transient-keys-unique ()
  "No prefix binds one key twice, nor a key that is a prefix of another."
  (dolist (prefix (config-jj-transient-tests--prefixes))
    (let ((keys (mapcar (lambda (obj)
                          (listify-key-sequence (kbd (oref obj key))))
                        (transient-suffixes prefix))))
      (should (equal (list prefix (length keys))
                     (list prefix (length (seq-uniq keys)))))
      (dolist (a keys)
        (dolist (b keys)
          (should-not (and (not (equal a b))
                           (equal a (seq-take b (length a))))))))))

(ert-deftest config-jj-transient-actions ()
  "Each key runs the command it advertises, with the flags it accepts."
  (config-jj-transient-tests--with-repo
    (pcase-dolist
        (`(,menu ,key ,args . ,expected)
         '(("" "e" nil run "edit" "-r=main")
           ("" "u" nil run "undo")
           ("" "." nil view "status")
           ("" "@" nil term "arrange")
           ("-new" "n" nil run "new")
           ("-new" "a" ("-r=x" "--no-edit") run "new" "--no-edit" "--insert-after=main")
           ("-squash" "i" nil term "squash" "--interactive")
           ("-rebase" "t" ("-r=main") run "rebase" "--onto=trunk()" "-r=main")
           ("-rebase" "o" nil run "rebase" "--onto=main")
           ("-log" "l" ("--git" "--no-graph") view "log" "--git" "--no-graph")
           ("-diff" "i" ("-r=x" "--from=main") view "interdiff" "--from=main" "--git")
           ("-bookmark" "d" ("--to=main") run "bookmark" "delete" "main")
           ("-bookmark" "s" ("--to=main") run "bookmark" "set" "--to=main" "main")
           ("-push" "b" ("--dry-run") run "git" "push" "--dry-run" "--bookmark=main")
           ("-operation" "d" nil view "operation" "diff" "--from=main")))
      (let ((prefix (intern (concat "config-jj-transient" menu))))
        (should (equal (list prefix key expected)
                       (list prefix key (config-jj-transient-tests--press
                                         prefix key args))))))))

(ert-deftest config-jj-transient-suffixes-are-commands ()
  "Every suffix resolves to a command, given the rest of config-jj."
  (dolist (prefix (config-jj-transient-tests--prefixes))
    (dolist (obj (transient-suffixes prefix))
      (should (commandp (oref obj command))))))

(ert-deftest config-jj-transient-argv-order ()
  "Words, then flags, then prompted values, then filesets."
  (cl-letf (((symbol-function 'config-jj-transient--complete)
             (lambda (argv _prompt &optional _initial)
               (should (equal "" (car (last argv))))
               "main")))
    (should (equal (config-jj-transient--argv
                    '("rebase") '("-r=@" ("--" "a" "b")) t '("--onto"))
                   '("rebase" "-r=@" "--onto=main" "--" "a" "b")))
    (should (equal (config-jj-transient--argv
                    '("bookmark" "delete") '("--to=@") nil '("Delete: "))
                   '("bookmark" "delete" "main")))
    (should (equal (config-jj-transient--argv
                    '("diff") '("-r=@" "--from=x" ("--" "a")) '("--from=") nil)
                   '("diff" "--from=x" "--git")))))

(ert-deftest config-jj-transient-empty-answer-aborts ()
  (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "")))
    (should-error (config-jj-transient--argv '("edit") nil t '("-r"))
                  :type 'user-error)))

(ert-deftest config-jj-transient-candidates-from-jj ()
  (config-jj-transient-tests--with-repo
    (should (equal "first"
                   (cdr (assoc "main" (config-jj-transient--candidates
                                       '("rebase" "--onto" ""))))))
    (should (assoc "@" (config-jj-transient--candidates '("rebase" "--onto" ""))))
    (let ((names (mapcar #'car (config-jj-transient--candidates
                                '("bookmark" "delete" "")))))
      (should (equal names '("main"))))))

(ert-deftest config-jj-transient-fileset-quoting ()
  "Names jj would parse as an expression are quoted; jj accepts the result."
  (config-jj-transient-tests--with-repo
    (let ((files (config-jj-transient--files)))
      (should (equal files '("a.txt" "b (1).txt")))
      (should (equal "a.txt" (config-jj-transient--fileset "a.txt" files)))
      (should (equal "glob:*.txt"
                     (config-jj-transient--fileset "glob:*.txt" files)))
      (should (equal "b\n"
                     (config-jj-transient-tests--jj
                      "file" "show" "--"
                      (config-jj-transient--fileset "b (1).txt" files)))))))

(ert-deftest config-jj-transient-run-reports ()
  "`run' executes asynchronously, echoing success and failure alike."
  (config-jj-transient-tests--with-repo
    (let* (messages
           (wait (lambda (process)
                   (with-timeout (10 (error "jj did not exit"))
                     (while (or (process-live-p process) (null messages))
                       (accept-process-output nil 0.05))))))
      (cl-letf (((symbol-function 'message)
                 (lambda (fmt &rest args)
                   (when fmt (push (apply #'format fmt args) messages)))))
        (funcall wait (config-jj-transient--run '("describe" "--message=hello")))
        (should (string-match-p "hello" (car messages)))
        (setq messages nil)
        (funcall wait (config-jj-transient--run '("edit" "-r=nonexistent")))
        (should (string-match-p "nonexistent" (car messages))))
      (should (equal "hello\n"
                     (config-jj-transient-tests--jj
                      "log" "--no-graph" "-r=@" "-T" "description"))))))

(ert-deftest config-jj-transient-view-renders-and-refreshes ()
  (config-jj-transient-tests--with-repo
    (save-window-excursion
      (let ((buffer (config-jj-transient--view
                     '("log" "--no-graph" "-r=@-" "--template=description"))))
        (unwind-protect
            (with-current-buffer buffer
              (should (equal "first\n" (buffer-string)))
              (config-jj-transient-tests--jj "describe" "-r=@-" "--message=second")
              (config-jj-transient--refresh-views (config-jj-transient--root))
              (should (equal "second\n" (buffer-string))))
          (kill-buffer buffer))))))

(ert-deftest config-jj-transient-prefers-git ()
  "Actions printing a diff pass `--git' unless given another format."
  (pcase-dolist
      (`(,menu ,key ,args . ,git)
       '(("-diff" "=" nil . t)
         ("-diff" "=" ("--stat") . nil)
         ("-diff" "=" ("--context=1") . t)
         ("-diff" "i" nil . t)
         ("-show" "o" nil . t)
         ("-show" "d" nil . nil)
         ("-log" "l" nil . nil)
         ("-log" "l" ("--patch") . t)
         ("-log" "a" ("--patch" "--summary") . nil)
         ("-evolog" "v" ("--patch") . t)
         ("-operation" "p" nil . nil)
         ("-operation" "s" ("--patch") . t)
         ("-operation" "d" nil . nil)))
    (let ((prefix (intern (concat "config-jj-transient" menu))))
      (should (equal (list prefix key args git)
                     (list prefix key args
                           (and (member "--git" (config-jj-transient-tests--press
                                                 prefix key args))
                                t)))))))

(ert-deftest config-jj-transient-diff-views ()
  "Git diffs open in `diff-mode', which finds the changed file and line."
  (config-jj-transient-tests--with-history
    ;; Paths in the output are relative to the root, filesets are not.
    (let ((default-directory (file-name-directory path)))
      (dolist (argv '(("diff" "--git" "--" "cwd:\"f (1).txt\"")
                      ("show" "--git")
                      ("log" "--no-graph" "--patch" "--git" "-r=@")))
        (with-current-buffer (config-jj-transient--view argv)
          (dotimes (_ 2)
            (should (derived-mode-p 'diff-mode))
            (should buffer-read-only)
            (goto-char (point-min))
            (re-search-forward (rx bol "+4"))
            (save-window-excursion
              (diff-goto-source)
              (should (eq file (current-buffer)))
              (should (equal 4 (line-number-at-pos))))
            ;; Rerunning still resolves the fileset.
            (revert-buffer))))
      (with-current-buffer (config-jj-transient--view '("show" "--git"))
        (goto-char (point-min))
        (re-search-forward "^Change ID")
        (should (equal "" (config-jj-transient-tests--description
                           (config-jj-transient--revision-at-point)))))
      ;; A word of the diff can look like a change id.
      (write-region "nonsupport\n" nil path nil 'silent)
      (with-current-buffer (config-jj-transient--view '("diff" "--git"))
        (goto-char (point-min))
        (re-search-forward "nonsupport")
        (should-not (config-jj-transient--revision-at-point)))
      ;; The graph indents diffs, and other formats are not diffs.
      (dolist (argv '(("log" "--patch" "--git" "-r=@") ("diff" "--stat")
                      ("status")))
        (with-current-buffer (config-jj-transient--view argv)
          (should-not (derived-mode-p 'diff-mode))
          (should (derived-mode-p 'config-jj-transient-view-mode)))))))

(ert-deftest config-jj-transient-log-shows-change ()
  "From any line of a log entry one can show exactly that version."
  (config-jj-transient-tests--with-repo
    (cl-flet ((shown (argv text)
                ;; The content line added by the change on the line of TEXT.
                (with-current-buffer (config-jj-transient--view argv)
                  (goto-char (point-min))
                  (search-forward text)
                  (config-jj-transient-show-at-point)
                  (should (derived-mode-p 'diff-mode))
                  (should (equal 1 (line-number-at-pos)))
                  (re-search-forward (rx bol "+" (not "+") (* nonl)))
                  (prog1 (match-string 0)
                    ;; The next one must not open where this one was left.
                    (goto-char (point-max))))))
      (save-window-excursion
        (cl-loop for (content . message) in
                 ;; A description starting like a change id.
                 '(("one" . "nonsupport") ("two" . "middle"))
                 do (write-region (concat content "\n") nil
                                  (expand-file-name "f" dir) nil 'silent)
                 do (config-jj-transient-tests--jj "commit" "-m" message))
        (write-region "draft\n" nil (expand-file-name "f" dir) nil 'silent)
        (config-jj-transient-tests--jj "describe" "-m" "wip")
        (write-region "final\n" nil (expand-file-name "f" dir) nil 'silent)
        (dolist (flags '(nil ("--no-graph") ("--patch" "--git")))
          (let ((argv `("log" "-r=::@" ,@flags)))
            (should (equal "+one" (shown argv "nonsupport")))
            (should (equal "+two" (shown argv "middle")))
            (should (equal "+final" (shown argv "wip")))))
        (should (equal "+draft" (shown '("evolog") "describe commit")))
        (should (equal "+final" (shown '("status") "(@)")))
        (with-current-buffer (config-jj-transient--view '("status"))
          (goto-char (point-min))
          (should-error (config-jj-transient-show-at-point)
                        :type 'user-error))))))

(ert-deftest config-jj-transient-change-actions ()
  "The menu of a log entry acts on that entry."
  (config-jj-transient-tests--with-repo
    (cl-letf (((symbol-function 'transient-scope) (lambda (&rest _) "xyz/1")))
      (pcase-dolist
          (`(,key ,args . ,expected)
           '(("n" nil run "new" "-r=xyz/1")
             ("N" nil run "new" "--insert-after=xyz/1")
             ("B" ("--ignore-immutable")
              run "new" "--ignore-immutable" "--insert-before=xyz/1")
             ("e" nil run "edit" "-r=xyz/1")
             ("e" ("--ignore-immutable")
              run "edit" "--ignore-immutable" "-r=xyz/1")
             ("d" nil run "describe" "-r=xyz/1")
             ("y" nil run "duplicate" "-r=xyz/1")
             ("V" nil run "revert" "--onto=@" "-r=xyz/1")
             ("a" nil run "abandon" "-r=xyz/1")
             ("M" nil run "squash" "-r=xyz/1")
             ("m" nil run "squash" "--into=xyz/1")
             ("S" nil term "split" "-r=xyz/1")
             ("E" nil term "diffedit" "-r=xyz/1")
             ("r" nil config-jj-transient-rebase "-r=xyz/1")
             ("b" nil run "bookmark" "set" "--to=xyz/1" "main")
             ("=" ("--ignore-immutable")
              view "diff" "--to=@" "--git" "--from=xyz/1")
             ("v" nil view "evolog" "-r=xyz/1")
             ("l" nil view "log" "-r=::xyz/1")))
        (should (equal (cons key expected)
                       (cons key (config-jj-transient-tests--press
                                  'config-jj-transient-change key args)))))
      (dolist (key '("RET" "s"))
        (should (eq 'config-jj-transient-show-at-point
                    (oref (config-jj-transient-tests--suffix
                           'config-jj-transient-change key)
                          command)))))))

(ert-deftest config-jj-transient-change-of-entry ()
  "The menu opens for the entry at point, and only on one."
  (config-jj-transient-tests--with-repo
    (save-window-excursion
      (let (scope)
        (cl-letf (((symbol-function 'transient-setup)
                   (lambda (_name _layout _edit &rest params)
                     (setq scope (plist-get params :scope)))))
          (config-jj-transient--view '("log" "-r=main"))
          (goto-char (point-min))
          (search-forward "first")
          (call-interactively #'config-jj-transient-change)
          (should (equal "first\n" (config-jj-transient-tests--jj
                                    "log" "--no-graph" "-r" scope
                                    "-T" "description")))
          (config-jj-transient--view '("status"))
          (goto-char (point-min))
          (should-error (call-interactively #'config-jj-transient-change)
                        :type 'user-error))))))

(ert-deftest config-jj-transient-status-recent-changes ()
  "The status ends with the latest ancestors of `@', which RET acts on."
  (config-jj-transient-tests--with-history
    (let ((config-jj-transient-recent-limit 3))
      (with-current-buffer (config-jj-transient--view '("status"))
        (cl-flet ((at (text)
                    (goto-char (point-min))
                    (search-forward text)
                    (when-let* ((rev (config-jj-transient--revision-at-point)))
                      (config-jj-transient-tests--description rev))))
          (should (equal "" (at "(@)")))
          (should-not (at "Working copy changes"))
          (should-not (at "Recent changes"))
          (let ((recent (point)))
            (should (equal 3 (count-lines (1+ recent) (point-max))))
            (should-error (search-forward "three")))
          (should (equal "four 100%" (at "four")))
          (should (equal "other" (at "other"))))))
    (with-current-buffer (config-jj-transient--view '("diff" "--" "status"))
      (should-not (string-search "Recent changes" (buffer-string))))
    ;; A failing status is not followed by the same error again.
    (let ((default-directory temporary-file-directory))
      (with-current-buffer (config-jj-transient--view '("status"))
        (should-not (string-search "Recent changes" (buffer-string)))
        (kill-buffer)))))

;; [SLOP] Written by Claude.
(ert-deftest config-jj-transient-view-modes ()
  "The mode of a view follows from what its lines are."
  (config-jj-transient-tests--with-repo
    (config-jj-transient-tests--jj "git" "remote" "add" "origin" "/nonexistent")
    (save-window-excursion
      (pcase-dolist
          (`(,mode . ,argvs)
           '((config-jj-transient-change-mode
              ("log") ("evolog") ("status") ("show" "--no-patch")
              ("show" "--stat") ("operation" "show") ("operation" "diff"))
             (config-jj-transient-diff-mode ("show" "--git") ("diff" "--git"))
             (config-jj-transient-workspace-mode ("workspace" "list"))
             (config-jj-transient-bookmark-mode ("bookmark" "list"))
             (config-jj-transient-tag-mode ("tag" "list"))
             (config-jj-transient-operation-mode ("operation" "log"))
             (config-jj-transient-remote-mode ("git" "remote" "list"))
             (config-jj-transient-file-mode
              ("file" "list") ("resolve" "--list") ("diff" "--summary")
              ("diff" "--types") ("diff" "--name-only"))
             (config-jj-transient-grep-mode
              ("file" "search" "--pattern=a")
              ("file" "search" "--pattern=a" "-r=@"))
             ;; The working copy may not have these lines.
             (config-jj-transient-view-mode
              ("file" "search" "--pattern=a" "-r=main")
              ("diff" "--stat") ("diff" "--color-words") ("version"))))
        (dolist (argv argvs)
          (with-current-buffer (config-jj-transient--view argv)
            (should (equal (list argv mode) (list argv major-mode)))
            (should buffer-read-only)
            (should (eq revert-buffer-function
                        #'config-jj-transient--render))))))))

;; [SLOP] Written by Claude.
(ert-deftest config-jj-transient-view-keys ()
  "Views share some keys; what RET and SPC do depends on their lines."
  (skip-unless (require 'evil nil t))
  (pcase-dolist
      (`(,kind ,ret ,spc)
       '(("view" nil nil)
         ("change" config-jj-transient-change config-jj-transient-change)
         ("workspace" config-jj-transient-open-workspace
          config-jj-transient-this-workspace)
         ("bookmark" config-jj-transient-show-at-point
          config-jj-transient-this-bookmark)
         ("tag" config-jj-transient-show-at-point config-jj-transient-this-tag)
         ("operation" config-jj-transient-show-operation
          config-jj-transient-this-operation)
         ("remote" config-jj-transient-this-remote config-jj-transient-this-remote)
         ("file" config-jj-transient-visit-listed-file
          config-jj-transient-file-dispatch)
         ("grep" compile-goto-error nil)))
    (let ((map (symbol-value
                (intern (format "config-jj-transient-%s-mode-map" kind)))))
      (cl-flet ((key (key)
                  (let ((command (lookup-key
                                  map (vconcat [normal-state] (kbd key)))))
                    (and (symbolp command) command))))
        (should (equal (list kind 'quit-window 'revert-buffer ret spc)
                       (list kind (key "q") (key "g r")
                             (key "RET") (key "SPC"))))))))

(defmacro config-jj-transient-tests--at (argv text &rest body)
  "Run BODY in the view of jj ARGV, with point after TEXT."
  (declare (indent 2) (debug t))
  `(save-window-excursion
     (with-current-buffer (config-jj-transient--view ,argv)
       (goto-char (point-min))
       (search-forward ,text)
       ,@body)))

(defun config-jj-transient-tests--press-item (prefix key)
  "Press KEY in PREFIX as opened on the item at point."
  (let ((item (config-jj-transient--item-at-point)))
    (cl-letf (((symbol-function 'transient-scope) (lambda (&rest _) item)))
      (config-jj-transient-tests--press prefix key))))

;; [SLOP] Written by Claude.
(ert-deftest config-jj-transient-items ()
  "Each listing yields the name on the line, as jj prints it."
  (config-jj-transient-tests--with-repo
    (let ((workspace (make-temp-file "jj-workspace-" t)))
      (unwind-protect
          (cl-flet ((item (argv text)
                      (config-jj-transient-tests--at argv text
                        (condition-case nil
                            (config-jj-transient--item-at-point)
                          (user-error nil)))))
            (config-jj-transient-tests--jj "git" "remote" "add" "origin" "/x")
            (config-jj-transient-tests--jj
             "bookmark" "create" "\"fix(x)\"" "gone" "--to=main")
            (config-jj-transient-tests--jj "tag" "set" "v1.0" "-r=main")
            (config-jj-transient-tests--jj
             "workspace" "add" "--name=ws 2" (expand-file-name "w" workspace))
            (should (equal "default" (item '("workspace" "list") "default")))
            (should (equal "ws 2" (item '("workspace" "list") "ws 2")))
            (should (equal "main" (item '("bookmark" "list") "main")))
            (should (equal "fix(x)" (item '("bookmark" "list") "fix(x)")))
            (should (equal "v1.0" (item '("tag" "list") "v1.0")))
            (should (equal "origin" (item '("git" "remote" "list") "/x")))
            ;; Errors are no names.
            (should-not (item '("bookmark" "list" "-r=nonexistent") "Error"))
            (config-jj-transient-tests--at '("workspace" "list") "ws 2"
              (config-jj-transient-open-workspace)
              (should (derived-mode-p 'dired-mode))
              (should (file-equal-p default-directory
                                    (expand-file-name "w" workspace)))
              (kill-buffer))
            (let ((ids (split-string
                        (config-jj-transient-tests--jj
                         "operation" "log" "--no-graph" "--limit=2"
                         "-T" "id.short() ++ \"\\n\"")
                        "\n" t)))
              (dolist (flags '(nil ("--no-graph") ("--op-diff")))
                (dolist (id ids)
                  (config-jj-transient-tests--at
                      `("operation" "log" "--limit=2" ,@flags) id
                    (should (equal id (config-jj-transient--item-at-point)))
                    ;; Its description is on the next line.
                    (forward-line 1)
                    (should (equal id (config-jj-transient--item-at-point))))))))
        (delete-directory workspace t)))))

;; [SLOP] Written by Claude.
(ert-deftest config-jj-transient-remote-bookmark-items ()
  "A tracked remote belongs to its bookmark, an untracked one to none."
  (config-jj-transient-tests--with-repo
    (cl-letf (((symbol-function 'config-jj-transient--output)
               (lambda (_) "main: kkkkkkkk 01234567 first
  @origin (behind by 1 commits): llllllll 89abcdef second
other@origin: mmmmmmmm 01234567 third
gone (deleted)
Rebased 1 descendant commits
Warning: Some warning:
  some file\n")))
      (dolist (text '("main" "@origin"))
        (config-jj-transient-tests--at '("bookmark" "list") text
          (should (equal "main" (config-jj-transient--item-at-point)))))
      (config-jj-transient-tests--at '("bookmark" "list") "gone"
        (should (equal "gone" (config-jj-transient--item-at-point))))
      ;; Neither are jj's messages, nor what is indented below them.
      (dolist (text '("other" "Rebased" "Warning" "some file"))
        (config-jj-transient-tests--at '("bookmark" "list") text
          (should-error (config-jj-transient--item-at-point)
                        :type 'user-error))))))

;; [SLOP] Written by Claude.
(ert-deftest config-jj-transient-item-actions ()
  "The menu of each item acts on it, matching its name exactly."
  (config-jj-transient-tests--with-repo
    (config-jj-transient-tests--jj "git" "remote" "add" "origin" "/x")
    (config-jj-transient-tests--jj "tag" "set" "v1" "-r=main")
    (pcase-dolist
        (`(,argv ,text ,menu . ,actions)
         '((("workspace" "list") "default" "workspace"
            ("f" run "workspace" "forget" "default"))
           (("bookmark" "list") "main" "bookmark"
            ("l" view "log" "-r=::\"main\"")
            ("m" run "bookmark" "move" "exact:\"main\"" "--to=main")
            ("r" run "bookmark" "rename" "\"main\"" "main")
            ("d" run "bookmark" "delete" "exact:\"main\"")
            ("f" run "bookmark" "forget" "exact:\"main\""))
           (("tag" "list") "v1" "tag"
            ("l" view "log" "-r=::\"v1\"")
            ("m" run "tag" "set" "--allow-move" "-r=main" "\"v1\"")
            ("d" run "tag" "delete" "exact:\"v1\""))
           (("git" "remote" "list") "origin" "remote"
            ("f" run "git" "fetch" "--remote=exact:\"origin\"")
            ("p" config-jj-transient-push "--remote=origin")
            ("r" run "git" "remote" "rename" "origin" "main")
            ("u" run "git" "remote" "set-url" "origin" "main"))))
      (config-jj-transient-tests--at argv text
        (pcase-dolist (`(,key . ,expected) actions)
          (should (equal (list menu key expected)
                         (list menu key
                               (config-jj-transient-tests--press-item
                                (intern (concat "config-jj-transient-this-" menu))
                                key)))))))
    (config-jj-transient-tests--at '("operation" "log" "--limit=1") "@"
      (let ((id (config-jj-transient--item-at-point)))
        (pcase-dolist
            (`(,key . ,expected)
             `(("RET" view "operation" "show" ,id)
               ("d" view "operation" "diff" ,(concat "--from=" id))
               ("r" run "operation" "restore" ,id)
               ("v" run "operation" "revert" ,id)))
          (should (equal (cons key expected)
                         (cons key (config-jj-transient-tests--press-item
                                    'config-jj-transient-this-operation
                                    key)))))))
    ;; What deletes for good asks first.
    (pcase-dolist (`(,argv ,text ,menu)
                   '((("workspace" "list") "default" "workspace")
                     (("git" "remote" "list") "origin" "remote")))
      (config-jj-transient-tests--at argv text
        (cl-letf (((symbol-function 'yes-or-no-p) #'ignore))
          (should-error (config-jj-transient-tests--press-item
                         (intern (concat "config-jj-transient-this-" menu)) "k")
                        :type 'user-error))))))

;; [SLOP] Written by Claude.
(ert-deftest config-jj-transient-show-operation-reuses-buffer ()
  (config-jj-transient-tests--with-repo
    (cl-flet ((show (line)
                (config-jj-transient-tests--at
                    '("operation" "log" "--no-graph" "--limit=2") ""
                  (forward-line line)
                  (config-jj-transient-show-operation)
                  (cons (current-buffer) (buffer-string)))))
      (let ((new (show 0)) (old (show 3)))
        (should (eq (car new) (car old)))
        (should-not (equal (cdr new) (cdr old)))))))

;; [SLOP] Written by Claude.
(ert-deftest config-jj-transient-item-names-accepted ()
  "jj itself accepts the arguments built for a name needing quotes."
  (config-jj-transient-tests--with-repo
    (cl-flet ((press (argv menu key)
                (config-jj-transient-tests--at argv "x(1)"
                  (apply #'config-jj-transient-tests--jj
                         (cdr (config-jj-transient-tests--press-item menu key))))))
      (config-jj-transient-tests--jj "bookmark" "create" "\"x(1)\"" "--to=@")
      (config-jj-transient-tests--jj "tag" "set" "\"x(1)\"" "-r=@")
      (let ((bookmarks '("bookmark" "list")) (tags '("tag" "list")))
        (press bookmarks 'config-jj-transient-this-bookmark "l")
        (press tags 'config-jj-transient-this-tag "l")
        (config-jj-transient-tests--jj "bookmark" "create" "other" "--to=@-")
        ;; The helper answers "main", which is the parent.
        (press tags 'config-jj-transient-this-tag "m")
        (should (string-match-p "first" (config-jj-transient-tests--jj
                                         "tag" "list")))
        (press tags 'config-jj-transient-this-tag "d")
        (should (equal "" (config-jj-transient-tests--jj "tag" "list")))
        (press bookmarks 'config-jj-transient-this-bookmark "d")
        (let ((left (config-jj-transient-tests--jj "bookmark" "list")))
          (should-not (string-search "x(1)" left))
          (should (string-search "main" left))
          (should (string-search "other" left)))))))

;; [SLOP] Written by Claude.
(ert-deftest config-jj-transient-listed-files ()
  "Files are visited from their line, as of the listed revision."
  (config-jj-transient-tests--with-history
    (cl-flet ((visit (argv text)
                (config-jj-transient-tests--at argv text
                  (config-jj-transient-visit-listed-file)
                  (if config-jj-transient--snapshot
                      (config-jj-transient-tests--shown)
                    (buffer-file-name)))))
      (dolist (argv '(("file" "list") ("diff" "--summary") ("diff" "--types")
                      ("diff" "--name-only")))
        (should (equal (list argv path)
                       (list argv (visit argv "f (1).txt")))))
      (dolist (argv '(("file" "list" "-r=subject('three')")
                      ("diff" "--summary" "-r=subject('three')")))
        (should (equal '("three" "1\n2\n") (visit argv "f (1).txt"))))
      ;; Paths are relative to where the command ran.
      (let ((default-directory dir))
        (should (equal path (visit '("file" "list") "sub/f (1).txt"))))
      (should-error (visit '("diff" "--summary" "-r=nonexistent") "Error")
                    :type 'user-error)
      ;; The file menu acts on the working copy, so only there.
      (config-jj-transient-tests--at '("file" "list") "f (1).txt"
        (should (equal '(view "diff" "--git" "-r=@" "--" "cwd:\"f (1).txt\"")
                       (config-jj-transient-tests--file "d"))))
      (config-jj-transient-tests--at '("file" "list" "-r=main") "a.txt"
        (should-not (config-jj-transient--current-files))))))

;; [SLOP] Written by Claude.
(ert-deftest config-jj-transient-listed-renames-and-conflicts ()
  (config-jj-transient-tests--with-repo
    (make-directory "d")
    (rename-file "a.txt" "d/a.txt")
    (dolist (argv '(("diff" "--summary") ("diff" "--types")
                    ("diff" "--name-only")))
      (config-jj-transient-tests--at argv "a.txt"
        (should (equal (list argv '("d/a.txt"))
                       (list argv (config-jj-transient--current-files))))))
    (dolist (content '("x\n" "y\n"))
      (config-jj-transient-tests--jj "new" "main" "-m" content)
      (write-region content nil "b (1).txt" nil 'silent))
    (config-jj-transient-tests--jj "new" "subject(x)" "subject(y)")
    (config-jj-transient-tests--at '("resolve" "--list") "b (1).txt"
      (should (equal '("b (1).txt") (config-jj-transient--current-files))))))

;; [SLOP] Written by Claude.
(ert-deftest config-jj-transient-file-search ()
  "Matches of a search can be visited, the first one too."
  (config-jj-transient-tests--with-history
    (dolist (visit (list (lambda ()
                           (goto-char (point-min))
                           (search-forward "f (1).txt")
                           (compile-goto-error))
                         (lambda () (next-error 1 t))))
      (with-current-buffer
          (config-jj-transient--view
           '("file" "search" "--line-number" "--pattern=^3$"))
        (funcall visit))
      (with-current-buffer (window-buffer)
        (should (equal path (buffer-file-name)))
        (should (equal 3 (line-number-at-pos)))))))

;; [SLOP] Written by Claude.
(ert-deftest config-jj-transient-show-file-from-menu ()
  "The Files menu shows a file as a snapshot, at the menu's revision."
  (config-jj-transient-tests--with-history
    (cl-letf (((symbol-function 'transient-args) (lambda (_) nil)))
      (config-jj-transient-show-file "f (1).txt"))
    (should (equal '("" "1\n2\n3\n4\n") (config-jj-transient-tests--shown)))
    (config-jj-transient-show-file "f (1).txt" "subject('three')")
    (should (equal '("three" "1\n2\n") (config-jj-transient-tests--shown)))))

;; [SLOP] Written by Claude.
(ert-deftest config-jj-transient-file-name-like-change ()
  "A file name spelled like a change id is not one."
  (config-jj-transient-tests--with-repo
    (write-region "x\n" nil (expand-file-name "nonsupport.txt") nil 'silent)
    (save-window-excursion
      (dolist (argv '(("status") ("file" "list") ("diff" "--summary")
                      ("show" "--summary")))
        (with-current-buffer (config-jj-transient--view argv)
          (goto-char (point-min))
          (search-forward "nonsupport")
          (should (equal (list argv nil)
                         (list argv (config-jj-transient--revision-at-point))))))
      ;; The id in the header of the detailed template has a line of its own.
      (with-current-buffer (config-jj-transient--view
                            '("show" "--no-patch" "-r=main"))
        (goto-char (point-min))
        (search-forward "Change ID")
        (should (equal "first" (config-jj-transient-tests--description
                                (config-jj-transient--revision-at-point))))))))

;; [SLOP] Written by Claude.
(ert-deftest config-jj-transient-log-header ()
  "The header of a log says which changes it lists, as jj understood it."
  (config-jj-transient-tests--with-repo
    (config-jj-transient-tests--jj "commit" "--message=second 100%")
    (save-window-excursion
      (cl-flet ((header (&rest argv)
                  (with-current-buffer (config-jj-transient--view argv)
                    (format-mode-line header-line-format))))
        (should (equal " Changes in ::@" (header "log" "-r=::@")))
        (should (equal " At most 2 changes in ::@, oldest first"
                       (header "log" "-r=::@" "--limit=2" "--reversed")))
        (should (equal " Changes in ::@"
                       (header "log" "-r=::@" "--no-graph" "--patch" "--git")))
        (should (equal " Changes in subject(\"*100%\")"
                       (header "log" "-r=subject(\"*100%\")")))
        ;; Given files, jj no longer defaults to `revsets.log'.
        (should (equal " Changes in all(), touching a.txt cwd:\"b (1).txt\""
                       (header "log" "--" "a.txt" "cwd:\"b (1).txt\"")))
        ;; What follows "--" is not a flag.
        (should (equal " Changes in all(), touching -r=main"
                       (header "log" "--" "-r=main")))
        ;; An alias is spelled out, as its name says little.
        ;; Not by `jj config set --repo', which writes to the user's directory.
        (let* ((config (expand-file-name ".jj/test.toml"))
               (process-environment (cons (concat "JJ_CONFIG=" config)
                                          process-environment)))
          (write-region "revsets.log = 'x()'
revset-aliases.'x()' = '''
@ |
  @-'''" nil config nil 'silent)
          (should (equal " Changes in x() = @ | @-" (header "log")))
          (write-region "revsets.log = '@-'" nil config nil 'silent)
          (should (equal " Changes in @-" (header "log"))))
        (should (equal "" (header "status")))))))

(ert-deftest config-jj-transient-view-directory-gone ()
  "A view survives moving to a change without the directory it ran in."
  (config-jj-transient-tests--with-history
    (let* ((default-directory (file-name-directory path))
           (status (config-jj-transient--view '("status")))
           (log (config-jj-transient--view '("log" "--" "f (1).txt")))
           (text (with-current-buffer log (buffer-string))))
      (let ((default-directory dir))
        (config-jj-transient-tests--jj "edit" "-r" "main"))
      (should-not (file-directory-p default-directory))
      (set-window-buffer (split-window) status)
      (config-jj-transient--refresh-views
       (with-current-buffer status (config-jj-transient--root)))
      (with-current-buffer status
        (goto-char (point-min))
        (should (search-forward "(@) :"))
        (should (string-match-p "first" (buffer-substring (point) (pos-eol)))))
      ;; Its filesets would mean other files elsewhere.
      (should (equal text (with-current-buffer log (buffer-string)))))))

(ert-deftest config-jj-transient-log-search ()
  "Searches find revisions by diff or description, without blocking."
  (config-jj-transient-tests--with-repo
    (cl-loop for (name content message) in
             '(("f" "needle(\"x\")\n" "add")
               ("g" "other\n" "about the needle")
               ("f" "gone\n" "remove")
               ("g" "needle\n" "elsewhere"))
             do (write-region content nil (expand-file-name name dir) nil 'silent)
             do (config-jj-transient-tests--jj "commit" "-m" message))
    (cl-flet ((found (key pattern &rest args)
                (cl-letf (((symbol-function 'read-string) (lambda (&rest _) pattern))
                          ((symbol-function 'transient-args) (lambda (_) args)))
                  (save-window-excursion
                    (call-interactively
                     (oref (config-jj-transient-tests--suffix
                            'config-jj-transient-log key)
                           command))
                    (let ((process config-jj-transient--process))
                      (should (process-live-p process))
                      (with-timeout (10 (error "jj did not exit"))
                        (while config-jj-transient--process
                          (accept-process-output nil 0.05))))
                    (cl-loop for message in '("add" "about" "remove" "elsewhere")
                             when (save-excursion
                                    (goto-char (point-min))
                                    (re-search-forward
                                     (rx bol (* (not (any alnum "\n")))
                                         (literal message))
                                     nil t))
                             collect message)))))
      (should (equal '("add" "remove" "elsewhere") (found "c" "needle")))
      (should (equal '("about") (found "d" "needle")))
      (should (equal '("add" "about" "remove" "elsewhere") (found "/" "needle")))
      ;; Quotes, backslashes and regexp syntax reach jj intact.
      (should (equal '("add" "remove") (found "c" "needle\\(\"[a-z]\"")))
      (should (equal '("add") (found "c" "needle" "-r=subject('add') | subject('about*')")))
      ;; The match must be in the given files, not merely in the same change.
      (should (equal '("elsewhere") (found "c" "needle" '("--" "g"))))
      (should (equal '("add" "remove" "elsewhere")
                     (found "c" "needle" '("--" "f" "g"))))
      (should (equal nil (found "c" "absent")))
      (should-error (found "c" "") :type 'user-error))))

(ert-deftest config-jj-transient-search-superseded ()
  "A finished search does not overwrite what its buffer shows by then."
  (config-jj-transient-tests--with-repo
    (save-window-excursion
      (let* ((buffer (config-jj-transient--view '("log" "-r=all()") t))
             (process (buffer-local-value 'config-jj-transient--process buffer)))
        (should (eq buffer (config-jj-transient--view
                            '("log" "--no-graph" "-r=@-" "-T=description"))))
        (while (process-live-p process) (accept-process-output nil 0.05))
        (accept-process-output nil 0.1)
        (should (equal "first\n" (buffer-string)))
        ;; Nor does killing the buffer leave jj running.
        (config-jj-transient--view '("log" "-r=all()") t)
        (setq process config-jj-transient--process)
        (kill-buffer)
        (with-timeout (5 (error "jj still running"))
          (while (process-live-p process) (accept-process-output nil 0.05)))))))

(ert-deftest config-jj-show-mode-description-face ()
  "Indented code in a hunk is not mistaken for the description."
  (with-temp-buffer
    (insert "Commit ID: 12ab\n\n    about\n\ndiff --git a/f b/f\n"
            "--- a/f\n+++ b/f\n@@ -1,2 +1,2 @@\n     code\n-2\n+X\n")
    (config-jj-show-mode)
    (font-lock-ensure)
    (cl-flet ((face (text)
                (goto-char (point-min))
                (search-forward text)
                (get-text-property (1- (point)) 'face)))
      (should (eq 'config-jj-show-description (face "about")))
      (should-not (eq 'config-jj-show-description (face "code"))))))

;;; The file menu

(defmacro config-jj-transient-tests--with-history (&rest body)
  "Run BODY visiting \"sub/f (1).txt\", which four changes touched.
Oldest first: `one' adds line 1, `two' deletes the file, `three' adds it
back with lines 1 and 2, `four' adds line 3.  A change to another file
follows, and `@' adds line 4.  FILE is bound to the file's buffer."
  (declare (indent 0) (debug t))
  `(config-jj-transient-tests--with-repo
     (let ((path (expand-file-name "sub/f (1).txt" dir))
           (inhibit-message t))
       (make-directory (file-name-directory path))
       (cl-loop for (message . content) in '(("one" . "1\n") ("two")
                                             ("three" . "1\n2\n")
                                             ("four 100%" . "1\n2\n3\n"))
                do (if content (write-region content nil path nil 'silent)
                     (delete-file path))
                do (config-jj-transient-tests--jj "commit" "-m" message))
       (write-region "x" nil (expand-file-name "other" dir) nil 'silent)
       (config-jj-transient-tests--jj "commit" "-m" "other")
       (write-region "1\n2\n3\n4\n" nil path nil 'silent)
       (let ((file (find-file-noselect path)))
         (unwind-protect
             (save-window-excursion
               (switch-to-buffer file)
               ,@body)
           (dolist (buffer (buffer-list))
             ;; Dired abbreviates its directory.
             (when (string-prefix-p dir (expand-file-name
                                         (buffer-local-value
                                          'default-directory buffer)))
               (with-current-buffer buffer (set-buffer-modified-p nil))
               (kill-buffer buffer))))))))

(defun config-jj-transient-tests--description (rev)
  "Return the first line of the description of REV."
  (config-jj-transient-tests--jj
   "log" "--no-graph" "-r" rev "-T" "description.first_line()"))

(defun config-jj-transient-tests--shown ()
  "Return (DESCRIPTION CONTENT) of the snapshot in the current buffer."
  (list (config-jj-transient-tests--description
         (car config-jj-transient--snapshot))
        (buffer-string)))

(defun config-jj-transient-tests--file (key)
  "Press KEY in the file menu; see `config-jj-transient-tests--press'."
  (config-jj-transient-tests--press 'config-jj-transient-file-dispatch key))

(ert-deftest config-jj-transient-file-actions ()
  "The file menu passes the file, and in a snapshot its revision."
  (config-jj-transient-tests--with-history
    (let ((quoted "cwd:\"f (1).txt\""))
      (pcase-dolist
          (`(,keys . ,expected)
           `(("s" run "squash" "--" ,quoted)
             ("m" run "squash" "--into=main" "--" ,quoted)
             ("A" run "absorb" "--" ,quoted)
             ("S" run "split" "--" ,quoted)
             ("c" run "commit" "--" ,quoted)
             ("r" run "restore" "--" ,quoted)
             ("E" term "diffedit" "--" ,quoted)
             ("x" term "resolve" "--" ,quoted)
             (", c" run "restore" "--from=main" "--" ,quoted)
             (", t" run "file" "track" "--" ,quoted)
             (", x" run "file" "untrack" "--" ,quoted)
             (", k" run "file" "delete" "--" ,quoted)
             ("d" view "diff" "--git" "-r=@" "--" ,quoted)
             ("D" config-jj-transient-diff "-r=@" ("--" ,quoted))
             ("l" view "log" "-r=::@" "--" ,quoted)
             ("L" config-jj-transient-log "-r=::@" ("--" ,quoted))
             ("g" view "status")))
        (should (equal (cons keys expected)
                       (cons keys (config-jj-transient-tests--file keys)))))
      (config-jj-transient-previous-version)
      (let ((rev (car config-jj-transient--snapshot)))
        (pcase-dolist
            (`(,keys . ,expected)
             `((", c" run "restore" ,(concat "--from=" rev) "--" ,quoted)
               ("d" view "diff" "--git" ,(concat "-r=" rev) "--" ,quoted)
               ("D" config-jj-transient-diff ,(concat "-r=" rev) ("--" ,quoted))
               ("L" config-jj-transient-log ,(concat "-r=::" rev) ("--" ,quoted))))
          (should (equal (cons keys expected)
                         (cons keys (config-jj-transient-tests--file keys)))))))))

(ert-deftest config-jj-transient-file-arguments-accepted ()
  "jj itself accepts the arguments built for the current file."
  (config-jj-transient-tests--with-history
    (cl-flet ((jj (words read)
                (apply #'config-jj-transient-tests--jj
                       (config-jj-transient--argv words nil t read))))
      (should (string-match-p "f (1).txt" (jj '("diff" "--summary")
                                              '((this-revision "-r=%s") this-files))))
      (should (equal 5 (length (split-string
                                (jj '("log" "--no-graph" "-T=change_id ++ '\n'")
                                    '((this-revision "-r=::%s") this-files))
                                "\n" t))))
      (jj '("squash") '(this-files))
      (should (equal "" (jj '("diff" "--summary") '(this-files)))))))

(ert-deftest config-jj-transient-file-versions ()
  "Stepping visits each version once, skips deletions, and keeps the line."
  (config-jj-transient-tests--with-history
    (goto-char (point-min))
    (forward-line 1)
    (config-jj-transient-previous-version)
    (should (equal '("four 100%" "1\n2\n3\n") (config-jj-transient-tests--shown)))
    (should (equal 2 (line-number-at-pos)))
    (should buffer-read-only)
    (should (string-search "four 100%" (format-mode-line header-line-format)))
    (let ((left (current-buffer)))
      (config-jj-transient-previous-version)
      (should-not (buffer-live-p left)))
    (should (equal '("three" "1\n2\n") (config-jj-transient-tests--shown)))
    (config-jj-transient-previous-version)
    (should (equal '("one" "1\n") (config-jj-transient-tests--shown)))
    (should-error (config-jj-transient-previous-version) :type 'user-error)
    (config-jj-transient-next-version)
    (should (equal '("three" "1\n2\n") (config-jj-transient-tests--shown)))
    (config-jj-transient-next-version)
    (config-jj-transient-next-version)
    (should (eq file (current-buffer)))
    (should-error (config-jj-transient-next-version) :type 'user-error)
    (config-jj-transient-goto-version "subject('three')")
    (should (equal '("three" "1\n2\n") (config-jj-transient-tests--shown)))
    (should-error (config-jj-transient-goto-version "subject('two')")
                  :type 'user-error)
    (config-jj-transient-visit-file)
    (should (eq file (current-buffer)))))

(defun config-jj-transient-tests--blamed ()
  "Return the description of the change blamed for each line."
  (mapcar (lambda (ov) (config-jj-transient-tests--description
                        (overlay-get ov 'config-jj-blame-change-id)))
          (sort (seq-filter (lambda (ov) (overlay-get ov 'config-jj-blame))
                            (overlays-in (point-min) (point-max)))
                :key #'overlay-start)))

(ert-deftest config-jj-transient-file-blame ()
  "Blame works in snapshots, as of their revision, and follows stepping."
  (config-jj-transient-tests--with-history
    (config-jj-transient-tests--file "b")
    (should (equal '("three" "three" "four 100%" "")
                   (config-jj-transient-tests--blamed)))
    (config-jj-transient-previous-version)
    (should (equal '("three" "three" "four 100%")
                   (config-jj-transient-tests--blamed)))
    (config-jj-transient-previous-version)
    (should (equal '("three" "three") (config-jj-transient-tests--blamed)))
    (config-jj-transient-quit-snapshot)
    (should-not (config-jj-transient-tests--blamed))
    (should buffer-read-only)
    (config-jj-transient-tests--file "b")
    (should (equal '("three" "three") (config-jj-transient-tests--blamed)))
    (config-jj-transient-visit-file)
    (config-jj-blame-mode -1)
    (should-not buffer-read-only)))

(ert-deftest config-jj-transient-blame-from-files-menu ()
  "The Files menu blames the chosen file, at the menu's revision."
  (config-jj-transient-tests--with-history
    (cl-letf (((symbol-function 'transient-args) (lambda (_) nil)))
      (config-jj-transient-blame-file "f (1).txt")
      (should (eq file (current-buffer)))
      (should (equal 4 (length (config-jj-transient-tests--blamed)))))
    (config-jj-transient-blame-file "f (1).txt" "subject('three')")
    (should (equal "three" (car (config-jj-transient-tests--shown))))
    (should (equal 2 (length (config-jj-transient-tests--blamed))))
    ;; The same version again reuses the buffer.
    (config-jj-transient-goto-version "subject('three')")
    (should (equal 2 (length (config-jj-transient-tests--blamed))))
    (should-error (config-jj-transient-blame-file "f (1).txt" "subject('two')")
                  :type 'user-error)))

(ert-deftest config-jj-transient-file-line-revision ()
  (config-jj-transient-tests--with-history
    (cl-flet ((introduced (line)
                (goto-char (point-min))
                (forward-line (1- line))
                (config-jj-transient-tests--description
                 (config-jj-transient--line-revision))))
      (should (equal "three" (introduced 2)))
      (should (equal "four 100%" (introduced 3)))
      (should (equal "" (introduced 4)))
      (config-jj-transient-previous-version)
      (should (equal "three" (introduced 2)))
      (should-error (progn (goto-char (point-max))
                           (config-jj-transient--read 'this-line nil))
                    :type 'user-error))))

(ert-deftest config-jj-transient-file-dired ()
  "In Dired the menu acts on the marked files."
  (config-jj-transient-tests--with-history
    (switch-to-buffer (dired-noselect dir))
    (dolist (name '("a.txt" "other"))
      (dired-goto-file (expand-file-name name dir))
      (dired-mark 1))
    (should (equal (config-jj-transient-tests--file "d")
                   '(view "diff" "--git" "-r=@" "--" "a.txt" "other")))
    (should (equal '("--" "cwd:\"a b\"")
                   (cl-letf (((symbol-function 'dired-get-marked-files)
                              (lambda (&rest _) '("a b"))))
                     (config-jj-transient--current-filesets))))
    (goto-char (point-min))
    (dired-unmark-all-marks)
    (should-not (config-jj-transient--current-files))))

(ert-deftest config-jj-transient-file-falls-back ()
  "Where there is no file, the main menu opens instead."
  (config-jj-transient-tests--with-repo
    (with-temp-buffer
      (setq default-directory dir)
      (let (menu)
        (cl-letf (((symbol-function 'transient-setup)
                   (lambda (name &rest _) (setq menu name))))
          (call-interactively #'config-jj-transient-file-dispatch))
        (should (eq menu 'config-jj-transient))))))

(ert-deftest config-jj-transient-file-saves-first ()
  "An action on a modified file offers to save it, as jj reads the disk."
  (config-jj-transient-tests--with-history
    (goto-char (point-max))
    (insert "5\n")
    (let ((answer nil) (after-save-hook nil))
      (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) answer)))
        (config-jj-transient-tests--file "d")
        (should (buffer-modified-p))
        (should-error (config-jj-transient-tests--file "o") :type 'user-error)
        (setq answer t)
        (config-jj-transient-tests--file "d")
        (should-not (buffer-modified-p))))))

(ert-deftest config-jj-transient-file-keys-unique ()
  "No two suffixes shown together share a key, in any kind of buffer."
  (config-jj-transient-tests--with-history
    (cl-flet ((check ()
                (let ((keys (cl-loop for obj in (transient-suffixes
                                                 'config-jj-transient-file-dispatch)
                                     unless (oref obj inactive)
                                     collect (oref obj key))))
                  (should (> (length keys) 5))
                  (should (equal keys (seq-uniq keys))))))
      (check)
      (config-jj-transient-previous-version)
      (check)
      (switch-to-buffer (dired-noselect dir))
      (check))))

(provide 'config-jj-transient-tests)
