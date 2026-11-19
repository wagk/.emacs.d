;; -*- lexical-binding: t; -*-

;; Org links to jj revisions, in the spirit of orgit.  Format:
;;
;;   jj:DIRECTORY::CHANGE-ID@COMMIT-ID
;;
;; Both ids are stored because neither survives everything alone: a
;; change id follows rewrites but vanishes on `jj abandon' (and becomes
;; ambiguous when divergent), while a commit id is frozen to one
;; snapshot but still resolves after the commit is hidden, until
;; garbage collection.  Following prefers the change id and falls back
;; to the commit id.  "@COMMIT-ID" is optional, so hand-written links
;; may carry any single-revision revset, e.g. "jj:~/repo::main".  A
;; revset ending in "@" plus hex digits is read as REVSET@COMMIT-ID.

(require 'ol)
(require 'config-jj-git-link)

(declare-function config-jj-show "config-jj-show-mode")
(declare-function git-link--remote "git-link")
(declare-function git-link--parse-remote "git-link")
(declare-function git-link--handler "git-link")
(declare-function git-link--web-host "git-link")
(defvar git-link-commit-remote-alist)

(defconst config-jj-org-link--ids-template
  "change_id ++ \" \" ++ commit_id ++ \" \" ++ description.first_line() ++ \"\\n\""
  "Template yielding one \"CHANGE COMMIT SUBJECT\" line per revision.")

(cl-defun config-jj-org-link--resolve (revset)
  "Return (CHANGE-ID COMMIT-ID SUBJECT) for REVSET in `default-directory'.
Return nil unless REVSET names exactly one revision, so that divergent
change ids fall through to the caller's fallback."
  (let ((lines (config-jj-git-link--exec
                ;; `ui.log-word-wrap' would split long subjects.
                "--config" "ui.log-word-wrap=false"
                "log" "--no-graph" "--ignore-working-copy"
                "-r" revset "-T" config-jj-org-link--ids-template)))
    (when (= 1 (length lines))
      (split-string (car lines) " " nil))))

(cl-defun config-jj-org-link--parse (path)
  "Split link PATH into (DIRECTORY REVSET COMMIT-OR-NIL)."
  (unless (string-match (rx bos (group (+? anything)) "::"
                            (group (+? anything))
                            (? "@" (group (+ hex))) eos)
                        path)
    (user-error "Malformed jj link: %s" path))
  (list (file-name-as-directory (match-string 1 path))
        (match-string 2 path)
        (match-string 3 path)))

;;; Store ─────────────────────────────────────────────────────────────────────

(cl-defun config-jj-org-link--revision-at-point ()
  "Return the jj revision the current buffer or point refers to, or nil."
  (cond
   ((derived-mode-p 'config-jj-show-mode)
    (save-excursion
      (goto-char (point-min))
      (when (re-search-forward (rx bol "Commit ID: " (group (+ hex))) nil t)
        (match-string-no-properties 1))))
   ((bound-and-true-p config-jj-blame-mode)
    (cl-loop for ov in (overlays-in (line-beginning-position)
                                    (1+ (line-beginning-position)))
             thereis (overlay-get ov 'config-jj-blame-change-id)))))

(cl-defun config-jj-org-link-store ()
  "Store a jj link for the revision in a jj show or jj blame buffer."
  (when-let* ((rev (config-jj-org-link--revision-at-point))
              (root (directory-file-name (config-jj-git-link--root)))
              (ids (or (let ((default-directory (file-name-as-directory root)))
                         (config-jj-org-link--resolve rev))
                       ;; Otherwise org silently stores some other link type.
                       (progn (message "jj: %s does not resolve to one revision" rev)
                              nil))))
    (pcase-let ((`(,change ,commit . ,subject) ids))
      (org-link-store-props
       :type "jj"
       :link (format "jj:%s::%s@%s" (abbreviate-file-name root) change commit)
       :description (format "%s %s: %s"
                            (file-name-nondirectory (directory-file-name root))
                            (substring change 0 8)
                            (if (equal subject '(""))
                                "(no description set)"
                              (string-join subject " ")))))))

;;; Follow ────────────────────────────────────────────────────────────────────

(cl-defun config-jj-org-link-follow (path _arg)
  "Show the revision named by jj link PATH.
Fall back to the stored commit id when the change id no longer names
exactly one revision."
  (pcase-let* ((`(,dir ,rev ,commit) (config-jj-org-link--parse path))
               (default-directory dir))
    (unless (file-directory-p dir)
      (user-error "No such directory: %s" dir))
    (require 'config-jj-show-mode)
    (cond
     ((config-jj-org-link--resolve rev)
      (config-jj-show rev dir))
     (commit
      (message "jj: %s no longer resolves uniquely; showing commit %s"
               rev (substring commit 0 12))
      (config-jj-show commit dir))
     (t (user-error "jj: %s does not resolve to one revision" rev)))))

;;; Export ────────────────────────────────────────────────────────────────────

(cl-defun config-jj-org-link--forge-url (dir commit)
  "Return the forge URL for COMMIT in DIR, or nil.
Nil unless COMMIT is an ancestor of some remote bookmark: anything else
404s on the forge."
  (require 'git-link nil t)
  (let ((default-directory dir))
    (when-let* (((fboundp 'git-link--remote))
                ((file-directory-p dir))
                ((config-jj-git-link--anchor
                  (format "%s & ::remote_bookmarks()" commit) "commit_id"))
                (url (cdr (assoc (git-link--remote)
                                 (config-jj-git-link--remote-alist))))
                (info (git-link--parse-remote url))
                (handler (git-link--handler git-link-commit-remote-alist
                                            (car info))))
      (funcall handler (git-link--web-host (car info)) (cadr info) commit))))

(cl-defun config-jj-org-link-export (path desc backend _info)
  "Export jj link PATH as a forge commit URL where possible.
Use the stored commit id rather than the change id: it names exactly
what was linked, and forges know nothing of change ids."
  (pcase-let* ((`(,dir ,rev ,commit) (config-jj-org-link--parse path))
               (commit (or commit
                           (let ((default-directory dir))
                             (nth 1 (ignore-errors
                                      (config-jj-org-link--resolve rev))))))
               (url (and commit (config-jj-org-link--forge-url dir commit)))
               (desc (or desc rev)))
    (pcase backend
      ((guard (null url)) desc)
      ((or 'html '5html) (format "<a href=\"%s\">%s</a>" url desc))
      ('md (format "[%s](%s)" desc url))
      ('latex (format "\\href{%s}{%s}" url desc))
      ('texinfo (format "@uref{%s,%s}" url desc))
      (_ (format "%s (%s)" desc url)))))

(org-link-set-parameters "jj"
                         :follow #'config-jj-org-link-follow
                         :store #'config-jj-org-link-store
                         :export #'config-jj-org-link-export)

(provide 'config-jj-org-link)
