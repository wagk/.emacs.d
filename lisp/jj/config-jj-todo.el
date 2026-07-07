;; -*- lexical-binding: t; -*-

(require 'grep)

;;; Customization ──────────────────────────────────────────────────────────────

(defgroup config-jj-todo nil
  "Scan jj repositories for TODO keywords."
  :group 'tools
  :prefix "config-jj-todo-")

(defcustom config-jj-todo-keywords nil
  "TODO keywords to scan for.
When nil, keywords are derived from `hl-todo-keyword-faces' (or a
minimal fallback).  Otherwise this explicit list is used verbatim."
  :type '(choice (const :tag "Derive from hl-todo" nil)
                 (repeat string))
  :group 'config-jj-todo)

(defcustom config-jj-todo-ignore-file-regexps nil
  "Emacs regexps matched against a match's repo-relative file path.
A TODO whose file path matches any regexp in this list is discarded
from row-based results (`config-jj-todo-all-consult',
`config-jj-todo-branch', `config-jj-todo-branch-consult').
Does not affect `config-jj-todo-all', which streams ripgrep output
directly without materialising rows."
  :type '(repeat regexp)
  :group 'config-jj-todo)

;;; Keyword regexp ─────────────────────────────────────────────────────────────

(cl-defun config-jj-todo--keywords ()
  "Return the list of TODO keywords to scan for.
Honours `config-jj-todo-keywords'; when that is nil, derives from
`hl-todo-keyword-faces' and falls back to a minimal hard-coded list."
  (cond
   (config-jj-todo-keywords)
   ((and (boundp 'hl-todo-keyword-faces) hl-todo-keyword-faces)
    (mapcar #'car hl-todo-keyword-faces))
   (t '("TODO"))))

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

;;; Row filter ─────────────────────────────────────────────────────────────

(cl-defun config-jj-todo--filter-rows (rows)
  "Drop ROWS whose file path matches `config-jj-todo-ignore-file-regexps'.
ROWS is a list of (FILE LINE TEXT); FILE is repo-relative."
  (if (null config-jj-todo-ignore-file-regexps)
      rows
    (cl-remove-if
     (lambda (row)
       (let ((file (nth 0 row)))
         (seq-some (lambda (re) (string-match-p re file))
                   config-jj-todo-ignore-file-regexps)))
     rows)))

;;; All scan ───────────────────────────────────────────────────────────────────

(cl-defun config-jj-todo-all (&optional directory)
  "List all TODO keywords in the current jj repository via ripgrep.
Results land in a `grep-mode' buffer; RET / next-error navigate to
each match."
  (interactive)
  (unless (executable-find "rg")
    (user-error "rg not found; install ripgrep"))
  (let* ((default-directory (config-jj-todo--repo-root directory))
         (cmd (concat "rg --no-heading --line-number --column --color=never"
                      " -e " (shell-quote-argument (config-jj-todo--pcre)))))
    (compilation-start cmd 'grep-mode (lambda (_) "*jj-todo*"))))

(cl-defun config-jj-todo--tree-rows (root)
  "Scan ROOT for TODO keywords via ripgrep.
Return a list of (FILE LINE TEXT), the same shape as
`config-jj-todo--parse-diff'."
  (unless (executable-find "rg")
    (user-error "rg not found; install ripgrep"))
  (let* ((default-directory root)
         (raw (with-temp-buffer
                (call-process "rg" nil t nil
                              "--null" "--color=never" "--line-number"
                              "--no-heading" "--with-filename"
                              "-e" (config-jj-todo--pcre))
                (buffer-string)))
         acc)
    (dolist (line (split-string raw "\n" t))
      ;; rg --null output: FILE\0LINE:TEXT
      (when (string-match "\\`\\([^\0]+\\)\0\\([0-9]+\\):\\(.*\\)\\'" line)
        (push (list (match-string 1 line)
                    (string-to-number (match-string 2 line))
                    (match-string 3 line))
              acc)))
    (config-jj-todo--filter-rows (nreverse acc))))

;;; Consult candidate ──────────────────────────────────────────────────────────

(cl-defun config-jj-todo--make-candidate (file line text &optional hide-prefix)
  "Build a propertized consult-grep candidate from FILE, LINE (integer), TEXT.
Faces are stamped by `consult--format-file-line-match' so that
`consult--grep-position' can decode the file and line for jump/preview;
the `consult--prefix-group' property drives per-file grouping.
When HIDE-PREFIX is non-nil, the leading \"FILE:LINE:\" is hidden from
display (kept in the string for jump) so the todo text aligns at the
left margin; the file and line are surfaced via `config-jj-todo--annotate'."
  (let ((str (consult--format-file-line-match file line (string-trim-left text))))
    (put-text-property 0 (length file) 'consult--prefix-group file str)
    (when hide-prefix
      ;; Hide "FILE:LINE:" — length is FILE + ":" + digits + ":".
      (put-text-property 0 (+ (length file) 2 (length (number-to-string line)))
                         'display "" str))
    str))

(cl-defun config-jj-todo--annotate (cand)
  "Return CAND's \"FILE:LINE\" as a column-aligned annotation.
Exposes the file to `orderless-annotation' (the `&' dispatcher) so
candidates can be filtered by file.  `consult--annotate-align' pads
the annotation into a stable column."
  (when-let* ((file (get-text-property 0 'consult--prefix-group cand)))
    (let* ((file-end (next-single-property-change 0 'face cand))
           (line-end (next-single-property-change (1+ file-end) 'face cand))
           (line (substring-no-properties cand (1+ file-end) line-end)))
      (consult--annotate-align cand (concat file ":" line)))))

(cl-defun config-jj-todo--consult (rows root prompt empty-message)
  "Display ROWS in a consult minibuffer rooted at ROOT.
ROWS is a list of (FILE LINE TEXT).  PROMPT is the minibuffer prompt;
EMPTY-MESSAGE is shown when ROWS is empty.  The file is hidden from
each candidate and surfaced as an annotation; selecting a candidate
jumps to the line."
  (require 'consult)
  (let* ((rows  (sort rows (lambda (a b) (string< (car a) (car b)))))
         (cands (mapcar (lambda (r)
                          (config-jj-todo--make-candidate
                           (nth 0 r) (nth 1 r) (nth 2 r) t))
                        rows))
         (default-directory root))
    (if (null cands)
        (message "%s" empty-message)
      (consult--read
       cands
       :prompt prompt
       :category 'consult-grep
       ;; :group #'consult--prefix-group
       :annotate #'config-jj-todo--annotate
       :state (consult--grep-state)
       :lookup #'consult--lookup-member
       :require-match t
       :sort nil))))

;;; Branch scan ────────────────────────────────────────────────────────────────

(cl-defun config-jj-todo--run-diff (root)
  "Run `jj diff' from ROOT and return output as a string.
Signals an error if jj exits non-zero."
  (with-temp-buffer
    (let ((default-directory root)
          (exit-code (call-process "jj" nil t nil
                                   "--no-pager" "diff"
                                   "--from" "fork_point(trunk() | @)"
                                   "--to" "@"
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
    ;; Keywords are upper-case; avoid matching lower-case substrings
    ;; such as "todo" inside identifiers like `config-jj-todo'.
    (let ((case-fold-search nil)
          results file new-line)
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
           ;; Added line: starts with "+" (the "+++" header is matched
           ;; above).  Must also match a bare "+" (an added blank line),
           ;; else the new-file line counter drifts.
           ((and new-line file (string-prefix-p "+" line))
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
      (config-jj-todo--filter-rows (nreverse results)))))

(cl-defun config-jj-todo--render-grep-buffer (rows root)
  "Populate a `grep-mode' buffer with ROWS and display it.
Each row is (FILE LINE TEXT); paths are relative to ROOT."
  (let ((buf (get-buffer-create "*jj-todo*")))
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

;;; Consult interfaces ─────────────────────────────────────────────────────────

(cl-defun config-jj-todo-branch-consult (&optional directory)
  "Show TODOs added by the current jj branch in a consult minibuffer.
Only added lines relative to `fork_point(trunk() | @)' are scanned.
The file is shown as an annotation; selecting a candidate jumps
directly to the line."
  (interactive)
  (let* ((root (config-jj-todo--repo-root directory))
         (diff (config-jj-todo--run-diff root))
         (rows (config-jj-todo--parse-diff diff (config-jj-todo--elisp-regexp))))
    (config-jj-todo--consult rows root "Branch TODO: "
                             "No TODO items found in branch diff")))

(cl-defun config-jj-todo-all-consult (&optional directory)
  "Show all TODOs in the jj repository in a consult minibuffer.
Scans the entire working tree via ripgrep.  The file is shown as an
annotation; selecting a candidate jumps directly to the line."
  (interactive)
  (let* ((root (config-jj-todo--repo-root directory))
         (rows (config-jj-todo--tree-rows root)))
    (config-jj-todo--consult rows root "All TODO: "
                             "No TODO items found in repository")))

(with-eval-after-load 'evil
  (evil-ex-define-cmd "to[do]" #'config-jj-todo-branch-consult)
  (evil-ex-define-cmd "ft" #'config-jj-todo-branch-consult)
  (evil-ex-define-cmd "tf" #'config-jj-todo-branch-consult)
  (evil-ex-define-cmd "fta" #'config-jj-todo-all-consult)
  (evil-ex-define-cmd "ta" #'config-jj-todo-all-consult))

(provide 'config-jj-todo)
