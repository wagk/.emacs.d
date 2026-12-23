;; -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'diff-mode)

(eval-when-compile (require 'general nil t)) ;; `general-define-key' macro

(defface config-jj-show-header-key
  `((default . (:foreground unspecified
                :inherit sol-light-foreground)))
  "Face for header field names (Commit ID:, Author:, etc.)."
  :group 'personal)

(defface config-jj-show-header-value
  `((default . (:foreground unspecified
                :inherit sol-foreground)))
  "Face for header field values."
  :group 'personal)

(defface config-jj-show-description
  `((default . (:foreground unspecified
                :inherit sol-strong-foreground)))
  "Face for the commit description."
  :group 'personal)

(defconst config-jj-show--template
  (concat
   "\"Commit ID: \" ++ commit_id ++ \"\\n\""
   " ++ \"Change ID: \" ++ change_id ++ \"\\n\""
   " ++ \"Author   : \" ++ author.name()"
   " ++ \" <\" ++ author.email() ++ \">\""
   " ++ \" (\" ++ format_timestamp(author.timestamp()) ++ \")\\n\""
   " ++ \"Committer: \" ++ committer.name()"
   " ++ \" <\" ++ committer.email() ++ \">\""
   " ++ \" (\" ++ format_timestamp(committer.timestamp()) ++ \")\\n\""
   " ++ if(bookmarks,"
   "       \"Bookmarks: \" ++ bookmarks.map(|b| b.name()).join(\" \") ++ \"\\n\")"
   " ++ \"\\n\""
   " ++ if(description,"
   "       \"    \" ++ indent(\"    \", description) ++ \"\\n\","
   "       \"    (no description set)\\n\")")
  "Template for `jj show'.
Produces header lines compatible with `config-jj-show-mode' font-lock.")

(cl-defun config-jj-show--match-description (limit)
  "Font-lock matcher for a description line before LIMIT.
Context lines of a hunk may be indented as much, so skip those."
  (cl-loop while (re-search-forward (rx bol (>= 4 " ") (group (+ nonl))) limit t)
           thereis (save-match-data
                     (save-excursion
                       (forward-line 0)
                       (or (not (re-search-backward
                                 (rx bol (or "@@ " "Commit ID:")) nil t))
                           (not (looking-at-p "@@ ")))))))

(defvar config-jj-show-mode-font-lock-keywords
  `((,(rx bol (group (or "Commit ID" "Change ID" "Author" "Committer" "Bookmarks")
                     (* nonl) ":") (group (* nonl)))
     (1 'config-jj-show-header-key)
     (2 'config-jj-show-header-value))
    (config-jj-show--match-description
     (1 'config-jj-show-description)))
  "Font-lock keywords for jj show header lines.")

(define-derived-mode config-jj-show-mode diff-mode "jj-show"
  "Major mode for displaying `jj show' output.
Derives from `diff-mode' so diff hunks are navigable and highlighted.
Header lines get additional font-lock rules."
  (font-lock-add-keywords nil config-jj-show-mode-font-lock-keywords)
  (setq buffer-read-only t))

(cl-defun config-jj-show (revision &optional directory)
  "Display `jj show' output for REVISION in a dedicated buffer.
DIRECTORY defaults to `default-directory'."
  (interactive "sRevision: ")
  (let* ((dir (or directory default-directory))
         (buf-name (format "*jj show %s*" revision))
         (buf (get-buffer-create buf-name)))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        ;; Buffers are reused by revision name, possibly across repos;
        ;; later lookups (e.g. `config-jj-org-link-store') rely on this.
        (setq default-directory (file-name-as-directory dir))
        (let ((default-directory dir))
          (let ((exit-code (call-process "jj" nil t nil
                                         "--no-pager" "show"
                                         "--color=never"
                                         ;; Overrides `ui.diff-formatter', whose
                                         ;; output `diff-mode' cannot parse.
                                         "--git"
                                         "-T" config-jj-show--template
                                         "-r" revision)))
            (unless (zerop exit-code)
              (error "jj show failed: %s" (buffer-string)))))
        (goto-char (point-min))
        (config-jj-show-mode)))
    (pop-to-buffer buf)))

(with-eval-after-load 'evil
  (general-define-key
   :states 'normal
   :keymaps 'config-jj-show-mode-map
   "q" #'quit-window))

(provide 'config-jj-show-mode)
