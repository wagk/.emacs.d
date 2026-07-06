;; -*- lexical-binding: t; -*-

(require 'grep)

;;; Keyword regexp ─────────────────────────────────────────────────────────────

(cl-defun config-jj-todo--keywords ()
  "Return the list of TODO keywords to scan for.
Derived from `hl-todo-keyword-faces' when available; falls back to
a minimal hard-coded list."
  (if (and (boundp 'hl-todo-keyword-faces) hl-todo-keyword-faces)
      (mapcar #'car hl-todo-keyword-faces)
    '("TODO")))

(cl-defun config-jj-todo--pcre ()
  "Return a PCRE that matches any configured TODO keyword."
  (concat "\\b(" (string-join (config-jj-todo--keywords) "|") ")\\b"))

(cl-defun config-jj-todo--elisp-regexp ()
  "Return an Elisp regexp that matches any configured TODO keyword."
  (concat "\\<\\(" (string-join (config-jj-todo--keywords) "\\|") "\\)\\>"))

;;; Repository root ─────────────────────────────────────────────────────────────

(cl-defun config-jj-todo--repo-root (&optional directory)
  "Return the jj repository root containing DIRECTORY.
Signals `user-error' if DIRECTORY is not inside a jj repository."
  (let* ((dir (or directory default-directory))
         (root (locate-dominating-file dir ".jj")))
    (unless root
      (user-error "Not in a jj repository"))
    (expand-file-name root)))

;;; Tree scan ──────────────────────────────────────────────────────────────────

(cl-defun config-jj-todo-tree (&optional directory)
  "List all TODO keywords in the current jj repository via ripgrep.
Results land in a `grep-mode' buffer; RET / next-error navigate to
each match."
  (interactive)
  (unless (executable-find "rg")
    (user-error "rg not found; install ripgrep"))
  (let* ((default-directory (config-jj-todo--repo-root directory))
         (cmd (concat "rg --no-heading --line-number --column --color=never"
                      " -e " (shell-quote-argument (config-jj-todo--pcre)))))
    (compilation-start cmd 'grep-mode (lambda (_) "*jj-todo tree*"))))

;;; Branch scan ────────────────────────────────────────────────────────────────

(cl-defun config-jj-todo--run-diff (root)
  "Run `jj diff' from ROOT and return output as a string.
Signals an error if jj exits non-zero."
  (with-temp-buffer
    (let ((default-directory root)
          (exit-code (call-process "jj" nil t nil
                                   "--no-pager" "diff"
                                   "--from" "fork_point(trunk() | @)"
                                   "--to"   "@"
                                   "--git"
                                   "--color=never")))
      (unless (zerop exit-code)
        (error "jj diff failed: %s" (buffer-string)))
      (buffer-string))))

(cl-defun config-jj-todo--parse-diff (diff-text keyword-regexp)
  "Parse unified-diff DIFF-TEXT and return matching added lines.
Each element is (FILE LINE-NUMBER TEXT) for lines matching
KEYWORD-REGEXP.  Only `+' (added) lines are examined."
  (with-temp-buffer
    (insert diff-text)
    (goto-char (point-min))
    (let (results file new-line)
      ;; Walk the diff line by line.
      (while (not (eobp))
        (let ((line (buffer-substring-no-properties
                     (line-beginning-position)
                     (line-end-position))))
          (cond
           ;; New file header: "+++ b/<path>"
           ((string-match "^\\+\\+\\+ b/\\(.+\\)$" line)
            (setq file    (match-string 1 line)
                  new-line nil))
           ;; Hunk header: "@@ -old +new[,cnt] @@"
           ((string-match "^@@ [^+]*\\+\\([0-9]+\\)" line)
            (setq new-line (string-to-number (match-string 1 line))))
           ;; Added line: "+" (but not "+++" already matched above)
           ((and new-line file (string-match "^\\+\\(.\\)" line))
            (let ((text (substring line 1)))
              (when (string-match-p keyword-regexp text)
                (push (list file new-line text) results)))
            (cl-incf new-line))
           ;; Context line (space prefix): new-line advances
           ((and new-line (string-match "^ " line))
            (cl-incf new-line))
           ;; Removed line: new-line does NOT advance
           ))
        (forward-line 1))
      (nreverse results))))

(cl-defun config-jj-todo--render-grep-buffer (rows root)
  "Populate a `grep-mode' buffer with ROWS and display it.
Each row is (FILE LINE TEXT); paths are relative to ROOT."
  (let ((buf (get-buffer-create "*jj-todo branch*")))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        ;; grep-mode requires a command line header for next-error to work.
        (insert (format "jj-todo branch scan in %s\n\n" root))
        (if rows
            (dolist (r rows)
              (insert (format "%s:%d:%s\n" (nth 0 r) (nth 1 r) (nth 2 r))))
          (insert "(no TODO items found in branch diff)\n"))
        (grep-mode)
        ;; Relative paths in the buffer must resolve against the repo root.
        (setq-local default-directory root)
        (goto-char (point-min))))
    (pop-to-buffer buf)))

(cl-defun config-jj-todo-branch (&optional directory)
  "List TODO keywords added by the current jj branch.
Only lines *added* relative to `fork_point(trunk() | @)' are
considered; pre-existing TODOs on untouched lines are excluded.
Results land in a `grep-mode' buffer; RET / next-error navigate."
  (interactive)
  (let* ((root   (config-jj-todo--repo-root directory))
         (re     (config-jj-todo--elisp-regexp))
         (diff   (config-jj-todo--run-diff root))
         (rows   (config-jj-todo--parse-diff diff re)))
    (config-jj-todo--render-grep-buffer rows root)))

(with-eval-after-load 'evil
  (evil-ex-define-cmd "todo" #'config-jj-todo-branch))

(provide 'config-jj-todo)
