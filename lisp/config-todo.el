;; -*- lexical-binding: t; -*-

;; config-todo -- line-based TODO file mode
;;
;; Schema: [PREFIX] KIND DATE [DATE] [NUMBER] [PRIORITY] DESCRIPTION [#tag ...] [-- ANNOTATION]
;;
;; PREFIX    - optional non-whitespace grouping prefix (e.g. "foobar", "rust-1.94")
;; KIND      - TODO or DONE
;; DATE      - ISO 8601 creation date (YYYY-MM-DD)
;; [DATE]    - ISO 8601 completion date, inserted when marking DONE
;; [NUMBER]  - hierarchical number like 1. or 1.2. or 1.2.1. (digits separated by ., trailing .)
;; [PRIORITY]- one or more + characters (e.g. "+", "+++")
;; [#tag]    - space-delimited #tag or @tag labels
;; [-- ANNOTATION] - free-form trailing note after " -- ". There can be more than one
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

(defcustom config-todo-done-file "~/DONE"
  "Archive file for completed (DONE) items."
  :group 'config-todo
  :type 'file)

(defcustom config-todo-kind-order '("TODO" "DONE")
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

(defface config-todo-date-face
  '((t . (:weight semi-light :inherit sol-foreground)))
  "Face for ISO 8601 dates."
  :group 'config-todo)

(defface config-todo-priority-face
  `((t . (:foreground unspecified
          :background ,sol-red
          :inherit (sol-superlight-foreground))))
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

(defface config-todo-number-face
  `((t . (:foreground ,sol-yellow :inherit sol-foreground)))
  "Face for hierarchical numbers (1.2.1.)."
  :group 'config-todo)

;;; Regexps

(defconst config-todo-timestamp-rx
  (rx (= 4 (any digit)) "-" (any "0-1") (any digit) "-" (any "0-3") (any digit))
  "Regexp matching an ISO 8601 date (YYYY-MM-DD).")

(defconst config-todo-word-rx (rx (one-or-more (not (any " \t\n"))))
  "Regexp matching a WORD (any non-whitespace sequence).")

(defconst config-todo-group-prefix-rx
  (rx line-start (group (regexp config-todo-word-rx)) " "
      (group (or "TODO" "DONE")) word-boundary)
  "Regexp matching a grouping prefix before a KIND keyword.")

(defconst config-todo--prefix-rx
  (rx (optional (regexp config-todo-word-rx) " "))
  "Regexp matching an optional grouping prefix followed by a space.")

(defconst config-todo--dates-rx
  (rx (regexp config-todo-timestamp-rx)
      (optional " " (regexp config-todo-timestamp-rx)))
  "Regexp matching one or two ISO dates (creation + optional completion).")

(defconst config-todo-number-rx
  (rx (one-or-more digit) (zero-or-more "." (one-or-more digit)) ".")
  "Regexp matching a hierarchical number like 1. or 1.2. or 1.2.1.")

(defconst config-todo-font-lock-keywords
  `(;; Grouping prefix
    (,config-todo-group-prefix-rx
     (1 'config-todo-group-face))
    ;; DONE lines: entire line gets strikethrough + faded
    (,(rx line-start (regexp config-todo--prefix-rx) "DONE" (zero-or-more any) line-end)
     (0 'config-todo-done-line-face t))
    ;; DONE annotations: override strikethrough for the result part
    (,(rx line-start (regexp config-todo--prefix-rx) "DONE" (one-or-more any) (group " -- ") (group (one-or-more any)) line-end)
     (1 'config-todo-annotation-marker-face t)
     (2 'config-todo-done-annotation-face t))
    ;; Priority +++
    (,(rx (group (>= 1 "+")))
     (1 'config-todo-priority-face))
    ;; KIND keywords at start of line (with optional group prefix)
    (,(rx line-start (regexp config-todo--prefix-rx) (group "TODO") word-boundary)
     (1 'config-todo-todo-face))
    (,(rx line-start (regexp config-todo--prefix-rx) (group "DONE") word-boundary)
     (1 'config-todo-done-face))
    ;; Deadline !!!YYYY-MM-DD
    (,(rx (group (>= 1 "!") (= 4 (any digit)) "-" (any "0-1") (any digit) "-" (any "0-3") (any digit)))
     (1 'config-todo-deadline-face))
    ;; ISO dates (not part of deadline)
    (,(rx word-boundary
          (group (= 4 (any digit)) "-" (any "0-1") (any digit) "-" (any "0-3") (any digit))
          word-boundary)
     (1 'config-todo-date-face))
    ;; Hierarchical numbers (1. or 1.2. or 1.2.1.)
    (,(rx (or line-start " ") (group (regexp config-todo-number-rx)) " ")
     (1 'config-todo-number-face))
    ;; Tags #word or @word (only when delimited by spaces or at line boundaries)
    (,(rx (or line-start " ") (group (any "#@") (regexp config-todo-word-rx)) word-boundary)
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

;;; Number helpers

(defconst config-todo--after-dates-rx
  (rx (regexp config-todo--prefix-rx)
      (or "TODO" "DONE") " "
      (regexp config-todo--dates-rx)
      " ")
  "Regexp matching everything up to and including the space after dates.")

(cl-defun config-todo--parse-number (str)
  "Parse STR like \"1.2.1.\" into list (1 2 1)."
  (mapcar #'string-to-number (split-string (string-trim-right str "\\.") "\\.")))

(cl-defun config-todo--format-number (nums)
  "Format list NUMS like (1 2 1) into \"1.2.1.\"."
  (concat (mapconcat #'number-to-string nums ".") "."))

(cl-defun config-todo--number-at-point ()
  "Extract the number string from the current line, or nil."
  (save-excursion
    (beginning-of-line)
    (when (looking-at (rx (regexp config-todo--after-dates-rx)
                          (group (regexp config-todo-number-rx))
                          " "))
      (match-string-no-properties 1))))

(cl-defun config-todo--replace-number (new-num-str)
  "Replace the number on the current line with NEW-NUM-STR.
If NEW-NUM-STR is nil, remove the number and its trailing space."
  (save-excursion
    (beginning-of-line)
    (when (looking-at (rx (regexp config-todo--after-dates-rx)
                          (group (regexp config-todo-number-rx) " ")))
      (replace-match (if new-num-str (concat new-num-str " ") "")
                     t t nil 1))))

(cl-defun config-todo--insert-number (num-str)
  "Insert NUM-STR as a number on the current line (which has no number yet)."
  (save-excursion
    (beginning-of-line)
    (when (looking-at (rx (regexp config-todo--after-dates-rx)))
      (goto-char (match-end 0))
      (insert num-str " "))))

(cl-defun config-todo-add-subnumber ()
  "Append a .1 sublevel to the number; insert 1. if no number exists."
  (interactive)
  (let ((num (config-todo--number-at-point)))
    (if num
        (let ((parsed (config-todo--parse-number num)))
          (config-todo--replace-number
           (config-todo--format-number (append parsed '(1)))))
      (config-todo--insert-number "1.")))
  (end-of-line))

(cl-defun config-todo-remove-subnumber ()
  "Remove the last sublevel; strip the number entirely when single-level."
  (interactive)
  (let ((num (config-todo--number-at-point)))
    (when num
      (let ((parsed (config-todo--parse-number num)))
        (if (= 1 (length parsed))
            (config-todo--replace-number nil)
          (config-todo--replace-number
           (config-todo--format-number (butlast parsed)))))))
  (end-of-line))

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
  (if (string-match (rx bos (regexp config-todo--prefix-rx) (group (+ upper))) line)
      (match-string 1 line)
    ""))

(cl-defun config-todo--keyword-rank (keyword)
  "Return sort rank for KEYWORD based on `config-todo-kind-order'.
Lower rank sorts first. Unknown keywords get a high rank."
  (or (cl-position keyword config-todo-kind-order :test #'string=)
      most-positive-fixnum))

(cl-defun config-todo--line-number (line)
  "Extract a parsed number list from LINE, or nil."
  (when (string-match (rx (regexp config-todo--after-dates-rx)
                          (group (regexp config-todo-number-rx))
                          " ")
                      line)
    (config-todo--parse-number (match-string 1 line))))

(cl-defun config-todo--number< (a b)
  "Return t if number list A sorts before B.
Segment-wise numeric comparison; shorter prefixes sort first."
  (cl-loop for x in a
           for y in b
           when (/= x y) return (< x y)
           finally return (< (length a) (length b))))

(cl-defun config-todo--sort-todos ()
  "Sort lines by `config-todo-kind-order', then by number/content.
Numbered lines within the same kind sort by numeric hierarchy ascending.
Non-numbered lines sort reverse-alphabetically (newer dates first)."
  (let* ((lines (split-string (buffer-substring-no-properties
                               (point-min) (point-max))
                              "\n" t "[ \t]+"))
         (sorted (sort lines
                       (lambda (a b)
                         (let ((ra (config-todo--keyword-rank (config-todo--line-keyword a)))
                               (rb (config-todo--keyword-rank (config-todo--line-keyword b))))
                           (if (/= ra rb)
                               (> ra rb)
                             (let ((na (config-todo--line-number a))
                                   (nb (config-todo--line-number b)))
                               (cond
                                ;; Both have numbers: sort by hierarchy
                                ((and na nb) (config-todo--number< na nb))
                                ;; Numbered before non-numbered
                                (na t)
                                (nb nil)
                                ;; Neither has number: reverse-alpha
                                (t (string> (downcase a) (downcase b)))))))))))
    (delete-region (point-min) (point-max))
    (insert (string-join sorted "\n") "\n")))


(cl-defun config-todo--normalize-line (line)
  "Trim LINE. Return nil if the line is date-only (with optional prefix)."
  (let ((line (string-trim line)))
    ;; A "dangling" line is one whose entire content is
    ;; [PREFIX] [KIND] DATE [DATE] [NUMBER] with no description text.
    (if (string-match (rx line-start
                          (regexp config-todo--prefix-rx)
                          (optional (any "A-Z") (one-or-more (any "A-Z")))
                          (optional " ")
                          (regexp config-todo--dates-rx)
                          (optional " " (regexp config-todo-number-rx))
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
     ((looking-at (rx (group (regexp config-todo--prefix-rx)) "TODO" (group (+ any))))
      (let ((prefix (match-string 1))
            (rest (match-string 2))
            (today (format-time-string "%F")))
        (delete-region (line-beginning-position) (line-end-position))
        (insert prefix "DONE" rest)
        ;; Insert completion date after the creation date
        (beginning-of-line)
        (when (looking-at (rx (regexp config-todo--prefix-rx) "DONE "
                              (group (regexp config-todo-timestamp-rx))))
          (goto-char (match-end 1))
          (insert " " today))))
     ((looking-at (rx (group (regexp config-todo--prefix-rx))
                      "DONE "
                      (group (regexp config-todo-timestamp-rx))
                      (optional " " (regexp config-todo-timestamp-rx))
                      (group (+ any))))
      (let ((prefix (match-string 1))
            (date1 (match-string 2))
            (rest (match-string 3)))
        (delete-region (line-beginning-position) (line-end-position))
        (insert prefix "TODO " date1 rest))))))

(cl-defun config-todo-do ()
  "Toggle between TODO and DONE states."
  (interactive)
  (save-excursion
    (if (use-region-p)
        (let ((end (copy-marker (region-end))))
          (goto-char (region-beginning))
          (while (< (point) end)
            (config-todo--toggle-done)
            (forward-line 1))
          (set-marker end nil))
      (config-todo--toggle-done))))

(cl-defun config-todo--group-prefix-at-point ()
  "Return the grouping prefix on the current line, or nil."
  (save-excursion
    (beginning-of-line)
    (when (looking-at (rx (group (regexp config-todo-word-rx)) " "
                          (or "TODO" "DONE") word-boundary))
      (match-string-no-properties 1))))

(cl-defun config-todo--next-sibling-number (num-str)
  "Return the next sibling number string for NUM-STR.
E.g. \"1.2.\" -> \"1.3.\", \"3.\" -> \"4.\"."
  (let* ((parsed (config-todo--parse-number num-str))
         (last-seg (car (last parsed))))
    (config-todo--format-number
     (append (butlast parsed) (list (1+ last-seg))))))

(cl-defun config-todo--prefix-date-on-newline ()
  "Insert `TODO YYYY-MM-DD ' on empty new lines.
Copies the grouping prefix from the source line. When the source line has
a number, the new line gets the next sibling number."
  (when (and (bolp) (eolp) (not (use-region-p)))
    (let* ((source-above (not (eq this-command 'evil-open-above)))
           (group-prefix (save-excursion
                           (when (zerop (forward-line (if source-above -1 1)))
                             (config-todo--group-prefix-at-point))))
           (source-num (save-excursion
                         (when (zerop (forward-line (if source-above -1 1)))
                           (config-todo--number-at-point))))
           (number-part (if source-num
                            (concat (config-todo--next-sibling-number source-num) " ")
                          "")))
      (beginning-of-line)
      (insert (if group-prefix
                  (format-time-string (concat group-prefix " TODO %F " number-part))
                (format-time-string (concat "TODO %F " number-part))))
      (end-of-line))))

(cl-defun config-todo--collect-tags ()
  "Return a list of unique tag names (without # or @) from the buffer."
  (let (tags)
    (save-excursion
      (goto-char (point-min))
      (while (re-search-forward (rx (any "#@") (group (regexp config-todo-word-rx))) nil t)
        (push (match-string-no-properties 1) tags)))
    (delete-dups tags)))

(cl-defun config-todo--collect-prefixes (&optional kind)
  "Return a list of unique group prefixes from the buffer.
When KIND is non-nil, only collect prefixes from lines with that kind."
  (let (prefixes)
    (save-excursion
      (goto-char (point-min))
      (while (re-search-forward config-todo-group-prefix-rx nil t)
        (when (or (null kind) (string= kind (match-string-no-properties 2)))
          (push (match-string-no-properties 1) prefixes))))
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

(cl-defun config-todo-toggle-group ()
  "Toggle a grouping prefix on the current line.
If the line has a prefix, remove it.
If it has none, completing-read one from existing prefixes."
  (interactive)
  (save-excursion
    (beginning-of-line)
    (let ((prefix (config-todo--group-prefix-at-point)))
      (if prefix
          (delete-char (1+ (length prefix)))
        (when (looking-at (rx (or "TODO" "DONE") word-boundary))
          (let ((new (completing-read "Group prefix: "
                                      (config-todo--collect-prefixes))))
            (unless (string-empty-p new)
              (insert new " "))))))))

(cl-defun config-todo--adjust-last-segment (delta)
  "Add DELTA to the last segment of the number on the current line.
Skip adjustment if the line has no number."
  (let ((num (config-todo--number-at-point)))
    (when num
      (let* ((parsed (config-todo--parse-number num))
             (new-last (+ (car (last parsed)) delta)))
        (when (> new-last 0)
          (config-todo--replace-number
           (config-todo--format-number
            (append (butlast parsed) (list new-last)))))))))

(cl-defun config-todo-move-line-down ()
  "Move the current line down one line, adjusting numbers."
  (interactive)
  (unless (save-excursion (forward-line 1) (eobp))
    (let ((col (current-column)))
      (beginning-of-line)
      (forward-line 1)
      (transpose-lines 1)
      (forward-line -1)
      ;; Increment moved line (now lower), decrement displaced line (now higher)
      (config-todo--adjust-last-segment 1)
      (save-excursion
        (forward-line -1)
        (config-todo--adjust-last-segment -1))
      (move-to-column col))))

(cl-defun config-todo-move-line-up ()
  "Move the current line up one line, adjusting numbers."
  (interactive)
  (unless (= (line-beginning-position) (point-min))
    (let ((col (current-column)))
      (beginning-of-line)
      (transpose-lines 1)
      (forward-line -2)
      ;; Decrement moved line (now higher), increment displaced line (now lower)
      (config-todo--adjust-last-segment -1)
      (save-excursion
        (forward-line 1)
        (config-todo--adjust-last-segment 1))
      (move-to-column col))))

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

(cl-defun config-todo-archive-refile ()
  "Move DONE lines from the current buffer into `config-todo-done-file'.
DONE lines whose prefix group still has TODO items are kept."
  (interactive)
  (let ((active-prefixes (config-todo--collect-prefixes "TODO"))
        done-lines
        skipped-prefixes)
    (save-excursion
      (goto-char (point-min))
      (while (not (eobp))
        (if (looking-at (rx (optional (group (regexp config-todo-word-rx)) " ")
                            "DONE" word-boundary))
            (let ((prefix (match-string-no-properties 1)))
              (if (and prefix (member prefix active-prefixes))
                  (progn
                    (cl-pushnew prefix skipped-prefixes :test #'string=)
                    (forward-line))
                (push (buffer-substring-no-properties
                       (line-beginning-position) (line-end-position))
                      done-lines)
                (delete-region (line-beginning-position)
                               (min (1+ (line-end-position)) (point-max)))))
          (forward-line))))
    (when done-lines
      (with-current-buffer (find-file-noselect config-todo-done-file)
        (goto-char (point-max))
        (unless (or (= (point-min) (point-max)) (bolp))
          (insert "\n"))
        (dolist (line (nreverse done-lines))
          (insert line "\n"))
        (delete-duplicate-lines (point-min) (point-max) nil nil nil t)
        (save-buffer))
      (message "Archived %d done item(s) to %s"
               (length done-lines) config-todo-done-file))
    (when skipped-prefixes
      (message "Kept done item(s) for active groups: %s"
               (string-join (sort skipped-prefixes #'string<) ", ")))))

(cl-defun config-todo-open ()
  "Open `config-todo-file' and activate `config-todo-mode'."
  (interactive)
  (find-file config-todo-file)
  (config-todo-mode))

(cl-defun config-todo-append (kind description prefix)
  "Append a new KIND entry to `config-todo-file'.
Prompts for KIND, DESCRIPTION, then an optional group PREFIX (empty means none)."
  (let* ((today (format-time-string "%F"))
         (dates (if (string= kind "DONE")
                    (concat today " " today)
                  today))
         (line (concat (unless (string-empty-p prefix) (concat prefix " "))
                       kind " " dates " "
                       description)))
    (with-current-buffer (find-file-noselect config-todo-file)
      (goto-char (point-max))
      (unless (bolp) (insert "\n"))
      (insert line "\n")
      (save-buffer))))

(cl-defun config-todo-add-todo (description prefix)
  (interactive
   (list (read-string "TODO: ")
         (completing-read "Group prefix (empty for none): "
                          (with-current-buffer (find-file-noselect config-todo-file)
                            (config-todo--collect-prefixes "TODO"))
                          nil nil nil nil "")))
  (config-todo-append "TODO" description prefix))

(cl-defun config-todo-add-done (description prefix)
  (interactive
   (list (read-string "DONE: ")
         (completing-read "Group prefix (empty for none): "
                          (with-current-buffer (find-file-noselect config-todo-file)
                            (config-todo--collect-prefixes))
                          nil nil nil nil "")))
  (config-todo-append "DONE" description prefix))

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
   "C-c C-a" #'config-todo-archive-refile
   "C-c C-g" #'config-todo-toggle-group
   "C-c C-t" #'config-todo-tag-word
   "C-c C-s" #'(lambda () (interactive)
                 (evil-ex-sort (point-min) (point-max)))
   "M-l" #'config-todo-add-subnumber
   "M-h" #'config-todo-remove-subnumber
   "M-j" #'config-todo-move-line-down
   "M-k" #'config-todo-move-line-up)

  (general-define-key
   :keymaps 'config-todo-mode-map
   :states 'insert
   "M-l" #'config-todo-add-subnumber
   "M-h" #'config-todo-remove-subnumber))

(add-to-list 'auto-mode-alist
             `(,(concat "\\`" (regexp-quote (expand-file-name config-todo-file)) "\\'")
               . config-todo-mode))
(add-to-list 'auto-mode-alist
             `(,(concat "\\`" (regexp-quote (expand-file-name config-todo-done-file)) "\\'")
               . config-todo-mode))

(provide 'config-todo)
