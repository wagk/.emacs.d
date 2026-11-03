;; -*- lexical-binding: t; -*-

;; `git-link' derives every part of a forge URL by shelling out to git.
;; That breaks under jj twice: colocated repos sit on a detached HEAD, so
;; `git symbolic-ref' finds no branch, and workspaces created by `jj
;; workspace add' have no `.git' at all, so even `rev-parse' fails.  The
;; advice below re-derives root, remotes, bookmark and commit from jj
;; whenever `.jj' is present, and otherwise defers to the original.

(declare-function git-link--remote "git-link")

;;; jj interrogation ───────────────────────────────────────────────────────────

(cl-defun config-jj-git-link--root (&optional directory)
  "Return the jj root containing DIRECTORY, or nil.
Doubles as the dispatch predicate for the advice below, so unlike
`config-jj-todo--repo-root' this must not signal."
  (locate-dominating-file (or directory default-directory) ".jj"))

(cl-defun config-jj-git-link--exec (&rest args)
  "Run jj with ARGS, returning its stdout as a list of lines.
Return nil if jj exits non-zero.  Mirrors `git-link--exec', including
its use of `process-file' so that TRAMP directories keep working."
  (ignore-errors
    (with-temp-buffer
      (when (zerop (apply #'process-file "jj" nil (current-buffer) nil
                          "--no-pager" "--color=never" args))
        (goto-char (point-min))
        (cl-loop until (eobp)
                 collect (buffer-substring-no-properties
                          (line-beginning-position)
                          (line-end-position))
                 do (forward-line 1))))))

(cl-defun config-jj-git-link--workspace-root ()
  "Return the root of the jj workspace containing `default-directory'.
This is the workspace root, not the repo root: in a workspace created by
`jj workspace add' the two differ, and the files being linked live under
the former."
  (when-let* ((dir (car (config-jj-git-link--exec "workspace" "root"))))
    (if (file-remote-p default-directory)
        (concat (file-remote-p default-directory) dir)
      dir)))

(cl-defun config-jj-git-link--remote-alist ()
  "Return the git remotes jj knows about as an alist of (NAME . URL)."
  (cl-loop for line in (config-jj-git-link--exec "git" "remote" "list")
           for parts = (split-string line nil t)
           when (cdr parts)
             collect (cons (car parts) (cadr parts))))

(cl-defun config-jj-git-link--anchor (revset template)
  "Render TEMPLATE against REVSET.
An empty revset is not an error in jj, so an empty result is normalised
to nil."
  (let ((line (car (config-jj-git-link--exec
                    "log" "--no-graph" "-r" revset "-T" template))))
    (unless (string-empty-p (or line "")) line)))

(cl-defun config-jj-git-link--bookmark (remote)
  "Return the nearest ancestor bookmark name pushed to REMOTE, or nil.
Bookmarks already merged into trunk are skipped: stale feature branches
linger on the remote and would otherwise win whenever `@' sits on an
unbookmarked trunk commit.  The filter is required: an unfiltered
`remote_bookmarks' emits the name once per tracking entry."
  (config-jj-git-link--anchor
   (format "latest(::@ & remote_bookmarks(remote=%S) ~ ::trunk())" remote)
   (format "remote_bookmarks.filter(|b| b.remote() == %S).map(|b| b.name()).join(\"\\n\")"
           remote)))

(cl-defun config-jj-git-link--bookmark-commit (remote)
  "Return the newest ancestor of `@' that exists on REMOTE.
Falls back to `@-' — the git HEAD — when nothing has been pushed yet."
  (or (config-jj-git-link--anchor
       (format "latest(heads(::@ & ::remote_bookmarks(remote=%S)))" remote)
       "commit_id")
      (car (config-jj-git-link--exec
            "log" "--no-graph" "-r" "@-" "-T" "commit_id"))))

;;; git-link advice ────────────────────────────────────────────────────────────

;; Advising ahead of the definition rather than inside
;; `with-eval-after-load': `git-link--*' are internal, so there are no
;; autoloads to hook, and `advice-add' on a symbol that is still void
;; wraps the eventual `defun'.  This keeps git-link lazily loaded.

(define-advice git-link--repo-root
    (:around (orig-fn &rest args) jj)
  (if (config-jj-git-link--root)
      (config-jj-git-link--workspace-root)
    (apply orig-fn args)))

(define-advice git-link--remotes
    (:around (orig-fn &rest args) jj)
  (if (config-jj-git-link--root)
      (mapcar #'car (config-jj-git-link--remote-alist))
    (apply orig-fn args)))

(define-advice git-link--remote-url
    (:around (orig-fn name &rest args) jj)
  (if (config-jj-git-link--root)
      (cdr (assoc name (config-jj-git-link--remote-alist)))
    (apply orig-fn name args)))

;; Upstream derives this from the branch's `branch.*.remote' config,
;; which no jj workspace has.
(define-advice git-link--remote
    (:around (orig-fn &rest args) jj)
  (if (config-jj-git-link--root)
      (let ((remotes (mapcar #'car (config-jj-git-link--remote-alist))))
        (if (= 1 (length remotes)) (car remotes) "origin"))
    (apply orig-fn args)))

;; Advised whole rather than at the `git-link--current-branch' leaf:
;; `git-link-default-branch' is consulted first and would shadow the
;; bookmark.  A nil bookmark still falls through to that ordering.
(define-advice git-link--branch
    (:around (orig-fn &rest args) jj)
  (or (when (config-jj-git-link--root)
        (config-jj-git-link--bookmark (git-link--remote)))
      (apply orig-fn args)))

;; The leaf, not `git-link--commit', so the git-timemachine and
;; magit-blob branches of the latter stay intact.  `@-' is skipped in
;; favour of the newest pushed ancestor because unpushed commits 404 on
;; the forge.
(define-advice git-link--last-commit
    (:around (orig-fn &rest args) jj)
  (if (config-jj-git-link--root)
      (config-jj-git-link--bookmark-commit (git-link--remote))
    (apply orig-fn args)))

(provide 'config-jj-git-link)
