;;; config-jj-transient-tests.el --- config-jj-transient test cases  -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'ert)
(require 'config-jj-transient)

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
  "Return every transient prefix defined by config-jj-transient."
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

(ert-deftest config-jj-transient-flags-exist ()
  "Every flag an action can send is documented by `jj SUBCOMMAND --help'."
  (let ((help (make-hash-table :test #'equal))
        missing)
    (dolist (prefix (config-jj-transient-tests--prefixes))
      (dolist (action (config-jj-transient-tests--actions prefix))
        (let* ((words (oref action words))
               (subcommand (seq-take-while
                            (lambda (w) (not (string-prefix-p "-" w))) words))
               (flags (append
                       (seq-filter (lambda (w) (string-prefix-p "-" w)) words)
                       (seq-filter (lambda (r) (and (stringp r)
                                                    (string-prefix-p "-" r)))
                                   (oref action read))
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

(ert-deftest config-jj-transient-flags-combine ()
  "jj accepts together whatever flags a menu lets one set together.
A bogus `--at-operation' stops jj after parsing, so nothing runs."
  (config-jj-transient-tests--with-repo
    (let (clashes)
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
            (let* ((flags (seq-filter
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
                      (with-temp-buffer
                        (setq default-directory dir)
                        (apply #'process-file "jj" nil t nil
                               "--at-operation=ffffffffffff"
                               (append (oref action words)
                                       (mapcar value (seq-uniq (list a b)))
                                       read))
                        (when (string-match-p "cannot be used with"
                                              (buffer-string))
                          (push (list (append (oref action words) (list a b) read)
                                      (car (split-string (buffer-string) "\n\n")))
                                clashes))))))))))
      (should-not clashes))))

(ert-deftest config-jj-transient-option-completion-context ()
  "Reading an option asks jj about that flag of that subcommand."
  (let ((transient-show-menu nil)
        (buffer (generate-new-buffer "jj-transient-keys"))
        asked)
    (cl-letf (((symbol-function 'config-jj-transient--candidates)
               (lambda (argv) (push argv asked) nil))
              ((symbol-function 'completing-read) (lambda (&rest _) "x")))
      (unwind-protect
          (save-window-excursion
            (switch-to-buffer buffer)
            (when (fboundp 'evil-emacs-state) (evil-emacs-state))
            (local-set-key [f13] #'config-jj-transient)
            (execute-kbd-macro (vconcat [f13] (kbd "R - s C-g C-g")))
            (execute-kbd-macro (vconcat [f13] (kbd "b - t C-g C-g"))))
        (kill-buffer buffer)))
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

(ert-deftest config-jj-transient-keystrokes ()
  "Typing through the menus runs the command each key advertises."
  (config-jj-transient-tests--with-repo
    (let ((buffer (generate-new-buffer "jj-transient-keys"))
          (transient-show-menu nil)
          argv)
      (cl-letf (((symbol-function 'config-jj-transient--run)
                 (lambda (args) (setq argv args)))
                ((symbol-function 'config-jj-transient--view)
                 (lambda (args) (setq argv (cons 'view args))))
                ((symbol-function 'config-jj-transient--term)
                 (lambda (args) (setq argv (cons 'term args))))
                ((symbol-function 'completing-read)
                 (lambda (&rest _) "main")))
        (unwind-protect
            (save-window-excursion
              (switch-to-buffer buffer)
              (setq default-directory dir)
              (when (fboundp 'evil-emacs-state) (evil-emacs-state))
              (local-set-key [f13] #'config-jj-transient)
              (pcase-dolist
                  (`(,keys . ,expected)
                   '(("e" "edit" "-r=main")
                     ("u" "undo")
                     ("U" "redo")
                     ("." view "status")
                     ("@" term "arrange")
                     ("n n" "new")
                     ("n - e a" "new" "--no-edit" "--insert-after=main")
                     ("n b" "new" "--insert-before=main")
                     ("s i" term "squash" "--interactive")
                     ("R - r t" "rebase" "--onto=trunk()" "-r=main")
                     ("R o" "rebase" "--onto=main")
                     ("V o" "revert" "-r=@" "--onto=main")
                     ("l - F - G l" view "log" "--git" "--no-graph")
                     ("= - f i" view "interdiff" "--from=main")
                     ("b - t d" "bookmark" "delete" "main")
                     ("b - t s" "bookmark" "set" "--to=main" "main")
                     ("g p - n b" "git" "push" "--dry-run" "--bookmark=main")
                     ("p d" view "operation" "diff" "--from=main")))
                (setq argv nil)
                (execute-kbd-macro (vconcat [f13] (kbd keys)))
                (should (equal (cons keys expected) (cons keys argv)))))
          (kill-buffer buffer))))))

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
                   '("diff" "--from=x")))))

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

(provide 'config-jj-transient-tests)
