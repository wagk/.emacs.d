;; -*- lexical-binding: t; -*-

;; config-todo -- line-based TODO file mode
;;
;; Schema: [PREFIX] KIND DATE [DATE] [PRIORITY] DESCRIPTION [#tag ...] [-- ANNOTATION]
;;
;; PREFIX    - optional alphanumeric grouping prefix (e.g. "foobar")
;; KIND      - TODO, DONE, SKIP, or SIDE
;; DATE      - ISO 8601 creation date (YYYY-MM-DD)
;; [DATE]    - ISO 8601 completion date, inserted when marking DONE/SKIP
;; [PRIORITY]- one or more + characters (e.g. "+", "+++")
;; [#tag]    - space-delimited #tag or @tag labels
;; [-- ANNOTATION] - free-form trailing note after " -- "
;; Deadline  - !!!YYYY-MM-DD inline marker, rendered in red
;;
;; Sort order is defined by `config-todo-kind-order'.

;; Unit tests at config-todo-tests.el

(defgroup config-todo nil
  "Line-based TODO file mode."
  :group 'personal)

(defcustom config-todo-file "~/TODO"
  "TODO file."
  :group 'config-todo
  :type 'file)

(defcustom config-todo-kind-order '("TODO" "SIDE" "SKIP" "DONE")
  "Order of KIND keywords for sorting.
Keywords earlier in the list appear first. Unknown keywords sort last."
  :group 'config-todo
  :type '(repeat string))

;;; Faces

(defface config-todo-todo-face
  '((t . (:bold t :inherit sol-superstrong-foreground)))
  "Face for TODO keyword."
  :group 'config-todo)

(defface config-todo-done-face
  '((t . (:strike-through t :inherit sol-light-foreground)))
  "Face for DONE keyword."
  :group 'config-todo)

(defface config-todo-skip-face
  '((t . (:strike-through t :inherit sol-light-foreground)))
  "Face for SKIP keyword."
  :group 'config-todo)

(defface config-todo-side-face
  '((t . (:inherit sol-foreground)))
  "Face for SIDE keyword."
  :group 'config-todo)

(defface config-todo-date-face
  '((t . (:weight semi-light :inherit sol-foreground)))
  "Face for ISO 8601 dates."
  :group 'config-todo)

(defface config-todo-priority-face
  `((t . (:inherit (sol-strong-foreground sol-superlight-background))))
  "Face for priority markers (+++)."
  :group 'config-todo)

(defface config-todo-deadline-face
  `((t . (:foreground ,sol-red)))
  "Face for deadline markers (!!!YYYY-MM-DD)."
  :group 'config-todo)

(defface config-todo-tag-face
  `((t . (:foreground ,sol-cyan :inherit sol-light-foreground)))
  "Face for #tags."
  :group 'config-todo)

(defface config-todo-priority-line-face
  '((t . ()))
  "Face for entire TODO lines with priority."
  :group 'config-todo)

(defface config-todo-annotation-marker-face
  '((t . (:inherit sol-strong-foreground)))
  "Face for the -- marker in annotations."
  :group 'config-todo)

(defface config-todo-annotation-face
  '((t . (:inherit sol-foreground)))
  "Face for annotations (-- text)."
  :group 'config-todo)

(defface config-todo-done-annotation-face
  '((t . (:inherit config-todo-annotation-face)))
  "Face for annotations on DONE lines."
  :group 'config-todo)

(defface config-todo-done-line-face
  '((t . (:strike-through t :inherit sol-light-foreground)))
  "Face for entire DONE lines."
  :group 'config-todo)

(defface config-todo-skip-line-face
  '((t . (:strike-through t :inherit sol-light-foreground)))
  "Face for entire SKIP lines."
  :group 'config-todo)

(defface config-todo-filepath-face
  `((t . (:foreground ,sol-yellow :inherit sol-foreground)))
  "Face for file paths (~/...)."
  :group 'config-todo)

(defface config-todo-link-face
  `((t . (:inherit link)))
  "Face for URLs."
  :group 'config-todo)

(defface config-todo-group-face
  `((t . (:inherit sol-light-foreground)))
  "Face for grouping prefix."
  :group 'config-todo)

;;; Regexps

(defconst config-todo-timestamp-rx
  (rx (= 4 (any digit)) "-" (any "0-1") (any digit) "-" (any "0-3") (any digit))
  "Regexp matching an ISO 8601 date (YYYY-MM-DD).")

(defconst config-todo-group-prefix-rx
  (rx line-start (group (one-or-more (any alnum "-" "_"))) " "
      (group (or "TODO" "DONE" "SKIP" "SIDE")) word-boundary)
  "Regexp matching a grouping prefix before a KIND keyword.")

(defconst config-todo-font-lock-keywords
  `(;; Grouping prefix
    (,config-todo-group-prefix-rx
     (1 'config-todo-group-face))
    ;; DONE lines: entire line gets strikethrough + faded
    (,(rx line-start (optional (one-or-more (any alnum "-" "_")) " ") "DONE" (zero-or-more any) line-end)
     (0 'config-todo-done-line-face t))
    ;; DONE annotations: override strikethrough for the result part
    (,(rx line-start (optional (one-or-more (any alnum "-" "_")) " ") "DONE" (one-or-more any) (group " -- ") (group (one-or-more any)) line-end)
     (1 'config-todo-annotation-marker-face t)
     (2 'config-todo-done-annotation-face t))
    ;; SKIP lines: same styling as DONE
    (,(rx line-start (optional (one-or-more (any alnum "-" "_")) " ") "SKIP" (zero-or-more any) line-end)
     (0 'config-todo-skip-line-face t))
    (,(rx line-start (optional (one-or-more (any alnum "-" "_")) " ") "SKIP" (one-or-more any) (group " -- ") (group (one-or-more any)) line-end)
     (1 'config-todo-annotation-marker-face t)
     (2 'config-todo-done-annotation-face t))
    ;; Priority +++
    (,(rx (group (>= 1 "+")))
     (1 'config-todo-priority-face))
    ;; ;; TODO lines with priority: background highlight
    ;; something's wrong with how this interacts with other faces
    ;; (,(rx line-start "TODO" (one-or-more any) (>= 1 "+") (zero-or-more any) (optional "\n"))
    ;;   (0 'config-todo-priority-line-face append))
    ;; KIND keywords at start of line (with optional group prefix)
    (,(rx line-start (optional (one-or-more (any alnum "-" "_")) " ") (group "TODO") word-boundary)
     (1 'config-todo-todo-face))
    (,(rx line-start (optional (one-or-more (any alnum "-" "_")) " ") (group "DONE") word-boundary)
     (1 'config-todo-done-face))
    (,(rx line-start (optional (one-or-more (any alnum "-" "_")) " ") (group "SKIP") word-boundary)
     (1 'config-todo-skip-face))
    (,(rx line-start (optional (one-or-more (any alnum "-" "_")) " ") (group "SIDE") word-boundary)
     (1 'config-todo-side-face))
    ;; Deadline !!!YYYY-MM-DD
    (,(rx (group (>= 1 "!") (= 4 (any digit)) "-" (any "0-1") (any digit) "-" (any "0-3") (any digit)))
     (1 'config-todo-deadline-face))
    ;; ISO dates (not part of deadline)
    (,(rx word-boundary
          (group (= 4 (any digit)) "-" (any "0-1") (any digit) "-" (any "0-3") (any digit))
          word-boundary)
     (1 'config-todo-date-face))
    ;; Tags #word or @word (only when delimited by spaces or at line boundaries)
    (,(rx (or line-start " ") (group (any "#@") (one-or-more (any alnum "-" "_"))) word-boundary)
     (1 'config-todo-tag-face))
    ;; URLs
    (,(rx (group (or "https://" "http://") (one-or-more (not (any space)))))
     (1 'config-todo-link-face))
    ;; File paths ~/...
    (,(rx (group "~/" (one-or-more (not (any space)))))
     (1 'config-todo-filepath-face))
    ;; Annotation -- text (at end of line, after content)
    (,(rx (group " -- ") (group (one-or-more any)) line-end)
     (1 'config-todo-annotation-marker-face)
     (2 'config-todo-annotation-face)))
  "Font-lock keywords for `config-todo-mode'.")

;;; Commands

(cl-defun config-todo-organize ()
  "Normalize each line and then sort buffer."
  (interactive)
  (config-todo--normalize-every-line)
  (config-todo--remove-dangling-lines)
  (delete-duplicate-lines (point-min) (point-max) nil nil nil t)
  (config-todo--sort-todos)
  (goto-char (point-min)))

(cl-defun config-todo--line-keyword (line)
  "Extract the KIND keyword from LINE, skipping any grouping prefix."
  ;; Match the first run of uppercase letters after an optional PREFIX<space>.
  (if (string-match (rx bos (optional (one-or-more (any alnum "-" "_")) " ") (group (+ upper))) line)
      (match-string 1 line)
    ""))

(cl-defun config-todo--keyword-rank (keyword)
  "Return sort rank for KEYWORD based on `config-todo-kind-order'.
Lower rank sorts first. Unknown keywords get a high rank."
  (or (cl-position keyword config-todo-kind-order :test #'string=)
      most-positive-fixnum))

(cl-defun config-todo--sort-todos ()
  "Sort lines by `config-todo-kind-order', then by content descending."
  (let* ((lines (split-string (buffer-substring-no-properties
                               (point-min) (point-max))
                              "\n" t "[ \t]+"))
         (sorted (sort lines
                       (lambda (a b)
                         (let ((ra (config-todo--keyword-rank (config-todo--line-keyword a)))
                               (rb (config-todo--keyword-rank (config-todo--line-keyword b))))
                           (if (= ra rb)
                               ;; Within the same kind, sort reverse-alphabetically
                               ;; so newer dates (larger strings) rise to the top.
                               (string> (downcase a) (downcase b))
                             ;; Higher rank index means later in kind-order (e.g. DONE),
                             ;; which sorts first — pushing completed items to the top.
                             (> ra rb)))))))
    (delete-region (point-min) (point-max))
    (insert (string-join sorted "\n") "\n")))

(cl-defun config-todo--group-todos ()
  "Group lines by `config-todo-kind-order', preserving order within each group."
  (let* ((lines (split-string (buffer-substring-no-properties
                               (point-min) (point-max))
                              "\n" t "[ \t]+"))
         (groups (make-hash-table :test 'equal))
         ;; Accumulates keywords in first-seen order for later sorting.
         (keywords nil))
    (dolist (line lines)
      (let ((key (config-todo--line-keyword line)))
        (unless (gethash key groups)
          (push key keywords))
        ;; push reverses insertion order; nreverse below restores it.
        (push line (gethash key groups))))
    ;; Sort keyword list ascending by kind-order rank (TODO first).
    (setq keywords (sort keywords
                         (lambda (a b)
                           (< (config-todo--keyword-rank a)
                              (config-todo--keyword-rank b)))))
    (delete-region (point-min) (point-max))
    (dolist (key keywords)
      (dolist (line (nreverse (gethash key groups)))
        (insert line "\n")))))

(cl-defun config-todo--normalize-line (line)
  "Trim LINE. Return nil if the line is date-only (with optional prefix)."
  (let ((line (string-trim line)))
    ;; A "dangling" line is one whose entire content is [PREFIX] [KIND] DATE
    ;; with nothing after the date — i.e. the user opened a new line but
    ;; hasn't typed a description yet.
    (if (string-match (rx line-start
                          (optional (one-or-more (any alnum "-" "_")) " ")
                          (optional (any "A-Z") (one-or-more (any "A-Z")))
                          (optional " ")
                          (regexp config-todo-timestamp-rx)
                          line-end)
                      line)
        nil line)))

(cl-defun config-todo--normalize-every-line ()
  "Trim lines in buffer."
  (save-excursion
    (goto-char (point-min))
    (while (not (eobp))
      (let* ((raw (buffer-substring-no-properties
                   (line-beginning-position)
                   (line-end-position)))
             (trimmed (string-trim raw)))
        (unless (string= raw trimmed)
          (delete-region (line-beginning-position) (line-end-position))
          (insert trimmed)))
      (forward-line))))

(cl-defun config-todo--remove-dangling-lines ()
  "Remove lines that contain only a keyword and date with no description."
  (save-excursion
    (goto-char (point-min))
    (while (not (eobp))
      (let ((line (string-trim (buffer-substring-no-properties
                                (line-beginning-position)
                                (line-end-position)))))
        (if (or (string-empty-p line)
                (not (config-todo--normalize-line line)))
            ;; Delete the line including its newline. Do NOT call forward-line:
            ;; after deletion the next line is already at point.
            (delete-region (line-beginning-position)
                           (min (1+ (line-end-position)) (point-max)))
          (forward-line))))))

(defvar-local config-todo--prev-line-marker nil
  "Marker at the beginning of the line point was on before the last command.")

(cl-defun config-todo--remove-dangling-line-on-leave ()
  "Remove the previous line if it became dangling after point left it."
  (let ((bol (save-excursion (beginning-of-line) (point))))
    ;; Only act when point has moved to a different line since last command.
    (when config-todo--prev-line-marker
      (let ((prev (marker-position config-todo--prev-line-marker)))
        (when (and prev (/= prev bol))
          (save-excursion
            (goto-char prev)
            (let ((line (string-trim (buffer-substring-no-properties
                                      (line-beginning-position)
                                      (line-end-position)))))
              (when (and (not (string-empty-p line))
                         (not (config-todo--normalize-line line)))
                (delete-region (line-beginning-position)
                               (min (1+ (line-end-position)) (point-max)))))))))
    ;; Advance the marker to the current line for the next command.
    (let ((new-bol (save-excursion (beginning-of-line) (point))))
      (if config-todo--prev-line-marker
          (set-marker config-todo--prev-line-marker new-bol)
        (setq config-todo--prev-line-marker (copy-marker new-bol))))))

(cl-defun config-todo--toggle-done ()
  "Toggle the current line between TODO and DONE.
When toggling to DONE, insert a completion date after the creation date.
Preserves any grouping prefix."
  (save-excursion
    (beginning-of-line)
    (cond
     ((looking-at (rx (group (optional (one-or-more (any alnum "-" "_")) " ")) "TODO" (group (+ any))))
      (let ((prefix (match-string 1))
            (rest (match-string 2))
            (today (format-time-string "%F")))
        (delete-region (line-beginning-position) (line-end-position))
        (insert prefix "DONE" rest)
        ;; Insert completion date after the creation date
        (beginning-of-line)
        (when (looking-at (rx (optional (one-or-more (any alnum "-" "_")) " ") "DONE "
                              (group (= 4 (any digit)) "-" (any "0-1") (any digit)
                                     "-" (any "0-3") (any digit))))
          (goto-char (match-end 1))
          (insert " " today))))
     ((looking-at (rx (group (optional (one-or-more (any alnum "-" "_")) " ")) (group (or "DONE" "SKIP"))))
      (let* ((prefix (match-string 1))
             (kind (match-string 2))
             (line (buffer-substring-no-properties
                    (line-beginning-position) (line-end-position))))
        (delete-region (line-beginning-position) (line-end-position))
        ;; Replace DONE/SKIP with TODO and remove the second date if present
        (let ((new-line (replace-regexp-in-string
                         (rx line-start (group (optional (one-or-more (any alnum "-" "_")) " "))
                             (or "DONE" "SKIP") " "
                             (group (= 4 (any digit)) "-" (any "0-1") (any digit)
                                    "-" (any "0-3") (any digit))
                             " " (= 4 (any digit)) "-" (any "0-1") (any digit)
                             "-" (any "0-3") (any digit))
                         "\\1TODO \\2"
                         line)))
          ;; If no second date was present, just swap the kind keyword
          (when (string-match (rx (optional (one-or-more (any alnum "-" "_")) " ") (or "DONE" "SKIP")) new-line)
            (setq new-line (concat prefix "TODO" (substring line (+ (length prefix) (length kind))))))
          (insert new-line)))))))

(cl-defun config-todo-do ()
  "Toggle between TODO and DONE states."
  (interactive)
  (save-excursion
    (config-todo--toggle-done)))

(cl-defun config-todo--toggle-skip ()
  "Toggle the current line between TODO and SKIP.
Behaves like `config-todo--toggle-done' but uses SKIP instead of DONE.
Preserves any grouping prefix."
  (save-excursion
    (beginning-of-line)
    (cond
     ((looking-at (rx (group (optional (one-or-more (any alnum "-" "_")) " ")) "TODO" (group (+ any))))
      (let ((prefix (match-string 1))
            (rest (match-string 2))
            (today (format-time-string "%F")))
        (delete-region (line-beginning-position) (line-end-position))
        (insert prefix "SKIP" rest)
        (beginning-of-line)
        (when (looking-at (rx (optional (one-or-more (any alnum "-" "_")) " ") "SKIP "
                              (group (= 4 (any digit)) "-" (any "0-1") (any digit)
                                     "-" (any "0-3") (any digit))))
          (goto-char (match-end 1))
          (insert " " today))))
     ((looking-at (rx (group (optional (one-or-more (any alnum "-" "_")) " ")) "SKIP"))
      (let* ((prefix (match-string 1))
             (line (buffer-substring-no-properties
                    (line-beginning-position) (line-end-position))))
        (delete-region (line-beginning-position) (line-end-position))
        (let ((new-line (replace-regexp-in-string
                         (rx line-start (group (optional (one-or-more (any alnum "-" "_")) " ")) "SKIP "
                             (group (= 4 (any digit)) "-" (any "0-1") (any digit)
                                    "-" (any "0-3") (any digit))
                             " " (= 4 (any digit)) "-" (any "0-1") (any digit)
                             "-" (any "0-3") (any digit))
                         "\\1TODO \\2"
                         line)))
          ;; Fallback when no completion date was present: swap keyword directly.
          ;; 4 = (length "SKIP").
          (when (string-match (rx (optional (one-or-more (any alnum "-" "_")) " ") "SKIP") new-line)
            (setq new-line (concat prefix "TODO" (substring line (+ (length prefix) 4)))))
          (insert new-line)))))))

(cl-defun config-todo-skip ()
  "Toggle between TODO and SKIP states."
  (interactive)
  (save-excursion
    (config-todo--toggle-skip)))

(cl-defun config-todo--group-prefix-at-point ()
  "Return the grouping prefix on the current line, or nil."
  (save-excursion
    (beginning-of-line)
    (when (looking-at (rx (group (one-or-more (any alnum "-" "_"))) " "
                          (or "TODO" "DONE" "SKIP" "SIDE") word-boundary))
      (match-string-no-properties 1))))

(cl-defun config-todo--prefix-date-on-newline ()
  "Insert `TODO YYYY-MM-DD ' on empty new lines.
Copies the grouping prefix from the line where point came from."
  (when (and (bolp) (eolp) (not (use-region-p)))
    (let* ((above (save-excursion
                    (when (zerop (forward-line -1))
                      (config-todo--group-prefix-at-point))))
           (below (save-excursion
                    (when (zerop (forward-line 1))
                      (config-todo--group-prefix-at-point))))
           ;; evil-open-above inserts a line above point's original line,
           ;; so the source line ends up below.
           (group-prefix (if (eq this-command 'evil-open-above)
                             below
                           above)))
      (beginning-of-line)
      (insert (if group-prefix
                  (format-time-string (concat group-prefix " TODO %F "))
                (format-time-string "TODO %F ")))
      (end-of-line))))

(cl-defun config-todo--collect-tags ()
  "Return a list of unique tag names (without # or @) from the buffer."
  (let (tags)
    (save-excursion
      (goto-char (point-min))
      (while (re-search-forward (rx (any "#@") (group (one-or-more (any alnum "-" "_")))) nil t)
        (push (match-string-no-properties 1) tags)))
    (delete-dups tags)))

(cl-defun config-todo--collect-prefixes ()
  "Return a list of unique group prefixes from the buffer."
  (let (prefixes)
    (save-excursion
      (goto-char (point-min))
      (while (re-search-forward config-todo-group-prefix-rx nil t)
        (push (match-string-no-properties 1) prefixes)))
    (delete-dups prefixes)))

(cl-defun config-todo--capf ()
  "Completion-at-point function for #tags and @tags."
  (save-excursion
    (let ((end (point)))
      ;; Walk back over the partial tag name to find the sigil character.
      (skip-chars-backward "[:alnum:]-_")
      (when (memq (char-before) '(?# ?@))
        ;; point is now at the first char of the tag name, just after # or @.
        (list (point) end
              (completion-table-dynamic (lambda (_) (config-todo--collect-tags)))
              :exclusive 'no)))))

(cl-defun config-todo-tag-word ()
  "Toggle a # prefix on the word under point."
  (interactive)
  (if (eq (char-before) ?#)
      ;; Point is right after #; remove it.
      (delete-char -1)
    (if (eq (char-after) ?#)
        ;; Point is on #; remove it.
        (delete-char 1)
      ;; No # adjacent; insert one before the word.
      (skip-chars-backward "[:alnum:]_-")
      (insert "#"))))

(cl-defun config-todo-archive-toggle ()
  "Toggle visibility of DONE and SKIP lines."
  (interactive)
  (if (seq-find (lambda (ov) (overlay-get ov 'config-todo-archived))
                (overlays-in (point-min) (point-max)))
      (config-todo--archive-show)
    (config-todo--archive-hide)))

(cl-defun config-todo--archive-hide ()
  "Hide all DONE and SKIP lines with invisible overlays."
  (save-excursion
    (goto-char (point-min))
    (while (not (eobp))
      (when (looking-at (rx (optional (one-or-more (any alnum "-" "_")) " ")
                            (or "DONE" "SKIP") word-boundary))
        ;; Include the trailing newline in the overlay so the line takes no
        ;; vertical space. min guards against going past the buffer end.
        (let ((ov (make-overlay (line-beginning-position)
                                (min (1+ (line-end-position)) (point-max)))))
          (overlay-put ov 'config-todo-archived t)
          (overlay-put ov 'invisible t)))
      (forward-line))))

(cl-defun config-todo--archive-show ()
  "Remove all config-todo-archived overlays."
  (dolist (ov (overlays-in (point-min) (point-max)))
    (when (overlay-get ov 'config-todo-archived)
      (delete-overlay ov))))

(cl-defun config-todo-open ()
  "Open `config-todo-file' and activate `config-todo-mode'."
  (interactive)
  (find-file config-todo-file)
  (config-todo-mode))

(cl-defun config-todo-add (description prefix)
  "Append a new TODO entry to `config-todo-file'.
Prompts for DESCRIPTION then an optional group PREFIX (empty means none)."
  (interactive
   (list (read-string "TODO: ")
         (completing-read "Group prefix (empty for none): "
                          (with-current-buffer (find-file-noselect config-todo-file)
                            (config-todo--collect-prefixes))
                          nil nil nil nil "")))
  (let ((line (concat (unless (string-empty-p prefix) (concat prefix " "))
                      (format-time-string "TODO %F ")
                      description)))
    (with-current-buffer (find-file-noselect config-todo-file)
      (goto-char (point-max))
      (unless (bolp) (insert "\n"))
      (insert line "\n")
      (save-buffer))))

;;; Mode

(define-derived-mode config-todo-mode text-mode "config-todo"
  "Line-based TODO text file mode."
  (setq font-lock-defaults '(config-todo-font-lock-keywords))
  (hl-line-mode 1)
  (add-hook 'completion-at-point-functions #'config-todo--capf nil t)
  (add-hook 'post-command-hook #'config-todo--prefix-date-on-newline nil t)
  ;; Append (:append t) so this runs after prefix-date-on-newline; otherwise
  ;; it could delete a freshly inserted TODO line before the user types anything.
  (add-hook 'post-command-hook #'config-todo--remove-dangling-line-on-leave t t)
  (add-hook 'before-save-hook #'config-todo--remove-dangling-lines nil t))

(with-eval-after-load 'evil
  (general-define-key
   :keymaps 'config-todo-mode-map
   :states '(normal insert)
   "TAB" #'completion-at-point)
  (general-define-key
   :keymaps 'config-todo-mode-map
   :states 'normal
   "C-c C-c" #'config-todo-do
   "C-c C-a" #'config-todo-archive-toggle
   "C-c C-t" #'config-todo-tag-word
   "C-c C-s" #'(lambda () (interactive)
                 (evil-ex-sort (point-min) (point-max) "i"))))

(add-to-list 'auto-mode-alist
             `(,(concat "\\`" (regexp-quote (expand-file-name config-todo-file)) "\\'")
               . config-todo-mode))

(provide 'config-todo)
