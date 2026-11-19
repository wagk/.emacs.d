;; -*- lexical-binding: t; -*-

;; Org links to jj revisions, in the spirit of orgit.  Formats:
;;
;;   jj:DIRECTORY::CHANGE-ID[@COMMIT-ID]               a revision
;;   jj:DIRECTORY::CHANGE-ID[@COMMIT-ID]::PATH::LINE   a place in a file
;;
;; By default (see `config-jj-org-link-include-commit') both ids are
;; stored because neither survives everything alone: a
;; change id follows rewrites but vanishes on `jj abandon' (and becomes
;; ambiguous when divergent), while a commit id is frozen to one
;; snapshot but still resolves after the commit is hidden, until
;; garbage collection.  Following prefers the change id and falls back
;; to the commit id.  "@COMMIT-ID" is optional, so hand-written links
;; may carry any single-revision revset, e.g. "jj:~/repo::main".  A
;; revset ending in "@" plus hex digits is read as REVSET@COMMIT-ID.
;;
;; File links pin `@' as freshly snapshotted, so PATH::LINE refers to
;; the code exactly as it was when the link was stored.  For them the
;; commit id is preferred and the change id is the fallback.
;;
;; [SLOP] Author: Claude

(require 'ol)
(require 'config-jj-git-link)

(declare-function config-jj-show "config-jj-show-mode")
(declare-function git-link--remote "git-link")
(declare-function git-link--parse-remote "git-link")
(declare-function git-link--handler "git-link")
(declare-function git-link--web-host "git-link")
(declare-function which-function "which-func")
(defvar git-link-commit-remote-alist)
(defvar git-link-remote-alist)

(defcustom config-jj-org-link-include-commit t
  "Which stored jj links carry the \"@COMMIT-ID\" part.
Without it a link is shorter but has nothing to fall back on once its
change id is abandoned or divergent, and a file link follows the change
id of `@', whose contents move on every edit, so its line can drift."
  :type '(choice (const :tag "All links" t)
                 (const :tag "No links" nil)
                 (const :tag "Only file links" file)
                 (const :tag "Only revision links" revision))
  :group 'personal)

(cl-defun config-jj-org-link--rev-spec (kind change commit)
  "Return CHANGE, plus \"@COMMIT\" if wanted for links of KIND.
KIND is `file' or `revision'; see `config-jj-org-link-include-commit'."
  (if (memq config-jj-org-link-include-commit (list t kind))
      (format "%s@%s" change commit)
    change))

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

(cl-defun config-jj-org-link--fileset (path)
  "Return a jj fileset matching exactly PATH, relative to the workspace root.
Elisp string syntax doubles as jj string-literal syntax for the escapes
that matter here (quote and backslash)."
  (format "root-file:%S" path))

(cl-defun config-jj-org-link--parse (path)
  "Split link PATH into (DIRECTORY REVSET COMMIT FILE LINE).
COMMIT, FILE and LINE are nil when absent; LINE is a number."
  (unless (string-match (rx bos (group (+? anything)) "::"
                            (group (+? anything))
                            (? "@" (group (+ hex)))
                            (? "::" (group (+? anything))
                               (? "::" (group (+ digit))))
                            eos)
                        path)
    (user-error "Malformed jj link: %s" path))
  (list (file-name-as-directory (match-string 1 path))
        (match-string 2 path)
        (match-string 3 path)
        (match-string 4 path)
        (when-let* ((line (match-string 5 path))) (string-to-number line))))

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

(cl-defun config-jj-org-link--resolve-or-warn (rev)
  "Resolve REV like `config-jj-org-link--resolve', messaging on failure.
Without the message org silently stores some other link type."
  (or (config-jj-org-link--resolve rev)
      (progn (message "jj: %s does not resolve to one revision" rev)
             nil)))

(cl-defun config-jj-org-link--store-revision (rev root)
  "Store a link to revision REV of the workspace at ROOT."
  (when-let* ((ids (let ((default-directory (file-name-as-directory root)))
                     (config-jj-org-link--resolve-or-warn rev))))
    (pcase-let ((`(,change ,commit . ,subject) ids))
      (org-link-store-props
       :type "jj"
       :link (format "jj:%s::%s" (abbreviate-file-name root)
                     (config-jj-org-link--rev-spec 'revision change commit))
       :description (format "%s %s: %s"
                            (file-name-nondirectory root)
                            (substring change 0 8)
                            (if (equal subject '(""))
                                "(no description set)"
                              (string-join subject " ")))))))

(cl-defun config-jj-org-link--tracked-p (file)
  "Return non-nil if jj tracks FILE in `@'.
Stderr is discarded, unlike in `config-jj-git-link--exec': jj warns
there about unmatched paths, which would read as a match."
  (with-temp-buffer
    (and (zerop (process-file "jj" nil '(t nil) nil "--no-pager"
                              "file" "list" "-r" "@"
                              (config-jj-org-link--fileset file)))
         (> (buffer-size) 0))))

(cl-defun config-jj-org-link--store-file (root)
  "Store a link to the current line of the visited file, as of `@'.
Return nil for files jj does not track, so org falls back to `file:'."
  (let* ((default-directory (file-name-as-directory root))
         (file (file-relative-name buffer-file-name default-directory))
         (line (line-number-at-pos nil t)))
    ;; Not `--ignore-working-copy': this snapshot is what freezes `@' to
    ;; the file's current contents before `--resolve' reads its ids.
    (when (config-jj-org-link--tracked-p file)
      (when (buffer-modified-p)
        (message "jj: buffer has unsaved changes; line %d may not match" line))
      (when-let* ((ids (config-jj-org-link--resolve-or-warn "@")))
        (let ((defun-name (progn (require 'which-func)
                                 (ignore-errors (which-function)))))
          (org-link-store-props
           :type "jj"
           :link (format "jj:%s::%s::%s::%d" (abbreviate-file-name root)
                         (config-jj-org-link--rev-spec 'file (nth 0 ids) (nth 1 ids))
                         file line)
           :description (if defun-name
                            (format "%s:%d (%s)" file line defun-name)
                          (format "%s:%d" file line))))))))

(cl-defun config-jj-org-link-store (&optional _interactive)
  "Store a jj link for the thing at point.
In jj show buffers and on jj blame lines, link the revision.  In any
other non-org buffer visiting a file tracked by jj, link the line.  Org
buffers are left alone so their heading links keep working."
  (when-let* ((root (config-jj-git-link--root)))
    (let ((root (directory-file-name root)))
      (if-let* ((rev (config-jj-org-link--revision-at-point)))
          (config-jj-org-link--store-revision rev root)
        (when (and buffer-file-name (not (derived-mode-p 'org-mode)))
          (config-jj-org-link--store-file root))))))

;;; Follow ────────────────────────────────────────────────────────────────────

(cl-defun config-jj-org-link--pick-revision (rev commit &optional commit-first)
  "Return whichever of REV and COMMIT names exactly one revision.
Prefer REV, or COMMIT when COMMIT-FIRST is non-nil.  Signal if neither
is usable."
  (let ((order (if commit-first (list commit rev) (list rev commit))))
    (or (cl-loop for r in order
                 for first = t then nil
                 when (and r (config-jj-org-link--resolve r))
                 return (progn
                          (unless first
                            (message "jj: %s no longer resolves uniquely; using %s"
                                     (car order) r))
                          r))
        (user-error "jj: %s does not resolve to one revision" rev))))

(cl-defun config-jj-org-link--unchanged-p (rev file)
  "Return non-nil if FILE is identical at REV and in the working copy.
Unlike `config-jj-git-link--exec', distinguishes failure (e.g. FILE
absent at REV) from an empty diff."
  (with-temp-buffer
    (and (zerop (process-file "jj" nil t nil "--no-pager" "--color=never"
                              "diff" "--summary" "--from" rev
                              (config-jj-org-link--fileset file)))
         (zerop (buffer-size)))))

(cl-defun config-jj-org-link--show-snapshot (dir rev file)
  "Show FILE as of REV in a read-only buffer, and return that buffer.
DIR is the workspace root."
  (let* ((path (expand-file-name file dir))
         (buf (get-buffer-create
               ;; Full relative path: basenames collide across directories.
               (format "%s@%s" file (substring rev 0 (min 8 (length rev)))))))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        (let ((default-directory dir))
          (unless (zerop (process-file "jj" nil t nil "--no-pager"
                                       "file" "show" "-r" rev
                                       (config-jj-org-link--fileset file)))
            (error "jj file show failed: %s" (buffer-string))))
        ;; Mode from the real file name, but with hooks delayed: they
        ;; would start LSP servers and the like for a buffer that has no
        ;; file behind it.
        (let ((buffer-file-name path))
          (delay-mode-hooks (set-auto-mode)))
        (font-lock-mode 1)
        (setq default-directory (let ((d (file-name-directory path)))
                                  (if (file-directory-p d) d dir))
              header-line-format (format "jj snapshot: %s at %s" file rev)
              buffer-read-only t)
        (set-buffer-modified-p nil)))
    (pop-to-buffer buf)
    buf))

(cl-defun config-jj-org-link--follow-file (dir rev file line live)
  "Visit FILE at LINE as of REV in workspace DIR.
Visit the working-copy file when LIVE is non-nil or the file is
unchanged since REV, so the location is editable; otherwise show the
snapshot the link was taken from."
  (if (or live (config-jj-org-link--unchanged-p rev file))
      (find-file (expand-file-name file dir))
    (config-jj-org-link--show-snapshot dir rev file))
  (when line
    (let ((pos (save-restriction
                 (widen)
                 (goto-char (point-min))
                 (forward-line (1- line))
                 (point))))
      ;; Keep the user's narrowing unless the target lies outside it.
      (unless (<= (point-min) pos (point-max))
        (widen))
      (goto-char pos))))

(cl-defun config-jj-org-link-follow (path arg)
  "Follow jj link PATH.
Revision links open in `config-jj-show-mode'.  File links open the
working-copy file if it is unchanged since the linked revision, else a
read-only snapshot; with prefix ARG, always the working-copy file."
  (pcase-let* ((`(,dir ,rev ,commit ,file ,line) (config-jj-org-link--parse path))
               (default-directory dir))
    (unless (file-directory-p dir)
      (user-error "No such directory: %s" dir))
    ;; A file link's LINE is only meaningful against the exact snapshot,
    ;; and the change id of `@' moves on every edit, so the commit wins.
    (let ((rev (config-jj-org-link--pick-revision rev commit file)))
      (if file
          (config-jj-org-link--follow-file dir rev file line arg)
        (require 'config-jj-show-mode)
        (config-jj-show rev dir)))))

;;; Export ────────────────────────────────────────────────────────────────────

(cl-defun config-jj-org-link--forge-url (dir commit &optional file line)
  "Return the forge URL for COMMIT in DIR, or nil.
With FILE, link that file (at LINE) as of COMMIT instead.  Nil unless
COMMIT is an ancestor of some remote bookmark: anything else 404s on the
forge."
  (require 'git-link nil t)
  (let ((default-directory dir))
    (when-let* (((fboundp 'git-link--remote))
                ((file-directory-p dir))
                ((config-jj-git-link--anchor
                  (format "%s & ::remote_bookmarks()" commit) "commit_id"))
                (url (cdr (assoc (git-link--remote)
                                 (config-jj-git-link--remote-alist))))
                (info (git-link--parse-remote url))
                (handler (git-link--handler (if file
                                                git-link-remote-alist
                                              git-link-commit-remote-alist)
                                            (car info)))
                (host (git-link--web-host (car info))))
      (if file
          (funcall handler host (cadr info) file nil commit line nil)
        (funcall handler host (cadr info) commit)))))

(cl-defun config-jj-org-link-export (path desc backend _info)
  "Export jj link PATH as a forge URL where possible.
Use the stored commit id rather than the change id: it names exactly
what was linked, and forges know nothing of change ids."
  (pcase-let* ((`(,dir ,rev ,commit ,file ,line) (config-jj-org-link--parse path))
               (commit (or commit
                           (let ((default-directory dir))
                             (nth 1 (ignore-errors
                                      (config-jj-org-link--resolve rev))))))
               (url (and commit
                         (config-jj-org-link--forge-url dir commit file line)))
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
