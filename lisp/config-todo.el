;; -*- lexical-binding: t; -*-

;; The `(when (locate-library "evil") ...)' / `(require 'X nil t)' guards
;; below are deliberately silent.  These files are loaded interpreted during
;; the elpaca bootstrap window when evil/general/etc. are queued but not yet
;; installed; eager macro-expansion evaluates `eval-when-compile' even on
;; interpreted load, so a strict `(require 'evil)' would hard-fail init.
;; The race that produced broken .elc from these silent skips is prevented
;; separately by `compile-angel-on-load-compile-load-history nil' in
;; config-prelude.el.
(eval-when-compile
  (when (locate-library "evil")
    (let ((after-load-alist nil) (after-load-functions nil))
      (require 'evil))) ;; evil-define-motion, evil-define-text-object
  (require 'general nil t)) ;; `general-define-key' macro

(require 'config-theme) ; sol-cyan, sol-yellow used in :foreground forms below

(declare-function config-todo-forward-section "config-todo")
(declare-function config-todo-backward-section "config-todo")
(declare-function config-todo-around-section "config-todo")
(declare-function --evil-define-splits "config-evil-helpers")

;; Forward declarations: defined later in this file.
(defvar config-todo-timestamp-gradient-mode)
(defvar config-todo--fold-overlays)

;; config-todo -- line-based TODO file mode
;;
;; Schema: [PREFIX] STATE DATE [DATE] [NUMBER] DESCRIPTION [#tag ...] [-- ANNOTATION]
;;
;; Separator lines (ignored by parser, used to segment the file):
;;   --- QUEUE-KIND ---...
;;
;; GROUP      - optional non-whitespace grouping prefix (e.g. "foobar", "rust-1.94")
;; STATE      - TODO, DONE, or NOTE
;; DATE       - ISO 8601 creation date (YYYY-MM-DD)
;; [DATE]     - ISO 8601 completion date, inserted when marking DONE
;; [ORDERING] - hierarchical number like 1 or 1.2 or 1.2.1 (digits separated by .)
;; [#tag]     - space-delimited #tag or @tag labels
;; [-- ANNOTATION] - free-form trailing note after " -- ". There can be more than one
;;

;; Design:
;; we need to determine just how far do we want to do wrt to "simply
;; run :sort". This conflicts fundamentally with ORDERING, which wants
;; to be sort resistant (we solved this by having the ordering be a
;; sequence of numbers that is resistent to sorting, but we still need
;; to draw a line in the sand for this)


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

(cl-defun config-todo--date-face ()
  "Return a face for the date matched by font-lock.
When `config-todo-timestamp-gradient-mode' is enabled, compute an
age-based foreground color; otherwise return `config-todo-date-face'."
  (if config-todo-timestamp-gradient-mode
      `(:foreground ,(config-todo--interpolate-color
                      (config-todo--date-recency-ratio (match-string 1))))
    'config-todo-date-face))

;;; Faces

(defface config-todo-todo-face
  '((t . (:inherit sol-strong-foreground)))
  "Face for TODO keyword."
  :group 'config-todo)

(defface config-todo-done-face
  '((t . (:strike-through t :inherit sol-light-foreground)))
  "Face for DONE keyword."
  :group 'config-todo)

(defface config-todo-note-face
  '((t . (:inherit sol-foreground)))
  "Face for NOTE keyword."
  :group 'config-todo)

(defface config-todo-date-face
  '((t . (:weight semi-light :inherit sol-foreground)))
  "Face for ISO 8601 dates."
  :group 'config-todo)

(defface config-todo-tag-face
  `((t . (:foreground ,sol-cyan :inherit sol-light-foreground)))
  "Face for #tags."
  :group 'config-todo)

(defface config-todo-annotation-marker-face
  '((t . (:inherit sol-foreground)))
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
  `((t . (:weight semi-light
          :inherit link)))
  "Face for URLs."
  :group 'config-todo)

(defface config-todo-group-face
  `((t . (:inherit sol-light-foreground)))
  "Face for grouping prefix."
  :group 'config-todo)

(defface config-todo-separator-face
  `((default . (:italic t
                :weight bold
                :extend t
                :inherit (sol-superlight-background sol-foreground)))
    (((supports (:underline))) . (:underline t)))
  "Face for the whole line part of separator lines (QUEUE-KIND)."
  :group 'config-todo)

(defface config-todo-separator-label-face
  `((t . (:italic t
          :weight bold
          :inherit (sol-superlight-background
                    sol-foreground))))
  "Face for the label part of separator lines (QUEUE-KIND)."
  :group 'config-todo)

(defface config-todo-ordering-face
  `((t . (:inherit sol-strong-foreground)))
  "Face for hierarchical numbers (1.2.1.)."
  :group 'config-todo)

(defface config-todo-fold-indicator-face
  '((t . (:slant italic :inherit (sol-foreground sol-superlight-background))))
  "Face for section fold count indicators."
  :group 'config-todo)

(defface config-todo-group-current-face
  `((t . (:weight bold :inherit (sol-superlight-background sol-foreground))))
  "Face for group prefixes matching the current line's group."
  :group 'config-todo)

;;; Regexps

(defconst config-todo-timestamp-rx
  (rx (= 4 (any digit)) "-" (any "0-1") (any digit) "-" (any "0-3") (any digit))
  "Regexp matching an ISO 8601 date (YYYY-MM-DD).")

(defconst config-todo-word-rx (rx (one-or-more (not (any " \t\n"))))
  "Regexp matching a WORD (any non-whitespace sequence).")

(defconst config-todo-group-prefix-rx
  (rx line-start (group (regexp config-todo-word-rx)) " "
      (group (or "TODO" "DONE" "NOTE")) word-boundary)
  "Regexp matching a grouping prefix before a STATE keyword.")

(defconst config-todo--prefix-rx
  (rx (optional (regexp config-todo-word-rx) " "))
  "Regexp matching an optional grouping prefix followed by a space.")

(defconst config-todo-ordering-rx
  (rx (one-or-more digit) "."
      (optional (one-or-more digit) (zero-or-more "." (one-or-more digit))))
  "Regexp matching a hierarchical ordering like 1. or 1.2 or 1.2.1.
Single-level orderings require a trailing dot (1.) to disambiguate from
plain description text.")

(defconst config-todo-separator-rx
  (rx line-start (group (>= 3 "-") " " (group (minimal-match (one-or-more not-newline))) " " (>= 3 "-")) (? "\n"))
  "Regexp matching a separator line like \"--- QUEUE-KIND ---\".
Group 1 is the entire line content; group 2 is the label.")

(defconst config-todo-font-lock-keywords
  `(;; Separator lines (QUEUE-KIND ---)
    (,config-todo-separator-rx
     (0 'config-todo-separator-face)
     (2 'config-todo-separator-label-face t))
    ;; Grouping prefix
    (,config-todo-group-prefix-rx
     (1 'config-todo-group-face))
    ;; DONE lines: entire line gets strikethrough + faded
    (,(rx line-start (regexp config-todo--prefix-rx) "DONE" (zero-or-more not-newline) line-end)
     (0 'config-todo-done-line-face t))
    ;; DONE annotations: override strikethrough for the result part
    (,(rx line-start (regexp config-todo--prefix-rx) "DONE" (one-or-more not-newline) (group " -- ") (group (one-or-more not-newline)) line-end)
     (1 'config-todo-annotation-marker-face t)
     (2 'config-todo-done-annotation-face t))
    ;; STATE keywords at start of line (with optional group prefix)
    (,(rx line-start (regexp config-todo--prefix-rx) (group "TODO") word-boundary)
     (1 'config-todo-todo-face))
    (,(rx line-start (regexp config-todo--prefix-rx) (group "DONE") word-boundary)
     (1 'config-todo-done-face))
    ;; ISO dates
    (,(rx word-boundary
          (group (= 4 (any digit)) "-" (any "0-1") (any digit) "-" (any "0-3") (any digit))
          word-boundary)
     (1 (config-todo--date-face)))
    ;; Hierarchical numbers (1. or 1.2. or 1.2.1.)
    (,(rx (or line-start " ") (group (regexp config-todo-ordering-rx)) " ")
     (1 'config-todo-ordering-face))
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
    (,(rx (group " -- ") (group (one-or-more anychar)) line-end)
     (1 'config-todo-annotation-marker-face)
     (2 'config-todo-annotation-face)))
  "Font-lock keywords for `config-todo-mode'.")

;;; Struct

(cl-defstruct config-todo-item
  "Maps to a single line of the TODO file"
  prefix state date done-date ordering item)

(cl-defun config-todo--parse-line (&optional line)
  "Parse LINE (or the current buffer line) into a `config-todo-item', or nil.
Returns nil for non-todo lines and for dangling lines (no item text)."
  (let ((str (or line
                 (buffer-substring-no-properties
                  (line-beginning-position) (line-end-position)))))
    (when (string-match
           (rx line-start
               (optional (group (regexp config-todo-word-rx)) " ")   ; 1: prefix
               (group (or "TODO" "DONE" "NOTE")) " "                 ; 2: state
               (group (regexp config-todo-timestamp-rx))             ; 3: date
               (optional " " (group (regexp config-todo-timestamp-rx))) ; 4: done-date
               " "
               (optional (group (regexp config-todo-ordering-rx)) " ") ; 5: ordering
               (group (zero-or-more anychar)))                       ; 6: item
           str)
      ;; Capture all groups before any call that resets match-data
      ;; (config-todo--parse-ordering uses split-string internally).
      (let ((prefix    (match-string 1 str))
            (state     (match-string 2 str))
            (date      (match-string 3 str))
            (done-date (match-string 4 str))
            (ordering  (match-string 5 str))
            (item      (match-string 6 str)))
        ;; A dangling line has only an ordering as its item (no space after
        ;; the ordering meant it couldn't match group 5).
        (unless (and (null ordering)
                     (string-match-p
                      (rx bos (regexp config-todo-ordering-rx) eos) item))
          (make-config-todo-item
           :prefix    prefix
           :state     state
           :date      date
           :done-date done-date
           :ordering  (when ordering (config-todo--parse-ordering ordering))
           :item      item))))))

(cl-defun config-todo--serialize-item (it)
  "Serialize a `config-todo-item' back to a line string."
  (concat
   (when (config-todo-item-prefix it)
     (concat (config-todo-item-prefix it) " "))
   (config-todo-item-state it) " "
   (config-todo-item-date it)
   (when (config-todo-item-done-date it)
     (concat " " (config-todo-item-done-date it)))
   " "
   (when (config-todo-item-ordering it)
     (concat (config-todo--format-ordering (config-todo-item-ordering it)) " "))
   (config-todo-item-item it)))

(cl-defun config-todo--replace-line (it)
  "Replace the current buffer line with the serialization of IT."
  (save-excursion
    (delete-region (line-beginning-position) (line-end-position))
    (insert (config-todo--serialize-item it))))

;;; Number helpers

(cl-defun config-todo--parse-ordering (str)
  "Parse STR like \"1.\" or \"1.2.1\" into list (1) or (1 2 1)."
  (mapcar #'string-to-number
          (split-string (string-trim-right str "\\.") "\\.")))

(cl-defun config-todo--format-ordering (nums)
  "Format list NUMS like (1 2 1) into \"1.2.1\", or (1) into \"1.\"."
  (if (= 1 (length nums))
      (concat (number-to-string (car nums)) ".")
    (mapconcat #'number-to-string nums ".")))

(cl-defun config-todo--ordering-at-point ()
  "Return the ordering string from the current line, or nil."
  (let ((it (config-todo--parse-line)))
    (when it (config-todo-item-ordering it))))

(cl-defun config-todo-add-subnumber ()
  "Append a .1 sublevel to the ordering; insert 1. if no ordering exists.

When the item already has an ordering, this is a no-op when there is no
immediately preceding same-group item (the depth increase would produce an
invalid first item), or when the current depth already exceeds its depth.

When inserting on an unordered item, the whole merged group is renumbered."
  (interactive)
  (let ((it (config-todo--parse-line)))
    (when it
      (let ((o (config-todo-item-ordering it)))
        (if o
            (let ((prev-o
                   (when (> (line-number-at-pos) 1)
                     (save-excursion
                       (forward-line -1)
                       (let ((prev-it (config-todo--parse-line)))
                         (when (and prev-it
                                    (config-todo-item-ordering prev-it)
                                    (equal (config-todo-item-prefix prev-it)
                                           (config-todo-item-prefix it)))
                           (config-todo-item-ordering prev-it)))))))
              (when (and prev-o (<= (length o) (length prev-o)))
                (setf (config-todo-item-ordering it) (append o '(1)))
                (config-todo--replace-line it)
                (config-todo--renumber-group-at-point)))
          (setf (config-todo-item-ordering it) '(1))
          (config-todo--replace-line it)
          (config-todo--renumber-group-at-point)))))
  (end-of-line))

(cl-defun config-todo-remove-subnumber ()
  "Remove the last sublevel; strip ordering entirely when single-level.

When the ordering is stripped entirely, the original group is split in two.
Both halves are renumbered independently (each from 1) since they are now
separate groups."
  (interactive)
  (let ((it (config-todo--parse-line)))
    (when (and it (config-todo-item-ordering it))
      (let* ((o     (config-todo-item-ordering it))
             (new-o (when (> (length o) 1) (butlast o))))
        (setf (config-todo-item-ordering it) new-o)
        (config-todo--replace-line it)
        (if (null new-o)
            ;; Ordering stripped: split into two groups, renumber each from 1.
            (let ((cur-start (line-beginning-position)))
              (save-excursion
                (forward-line -1)
                (when (config-todo--ordering-at-point)
                  (config-todo--renumber-region
                   (config-todo--ordering-group-start (point))
                   cur-start)))
              (save-excursion
                (forward-line 1)
                (when (config-todo--ordering-at-point)
                  (config-todo--renumber-region
                   (point)
                   (config-todo--ordering-group-end (point))))))
          ;; Ordering reduced: renumber the whole group.
          (config-todo--renumber-group-at-point)))))
  (end-of-line))

;;; Commands

(defvar-local config-todo--prev-line-marker nil
  "Marker at the BOL of the line point occupied at the end of the last command.

Updated by `config-todo--update-prev-line-marker', which runs as a
`post-command-hook' after every command.  The update happens after
`config-todo--prefix-date-on-newline', so the marker always reflects where
point was when the previous command finished — not where it is now.  This
makes it valid as a source line for `config-todo--prefix-date-on-newline':
when evil opens a new line (o or O), the marker still points to the line
the cursor just left.

Uses insertion type t so that a newline inserted at the marker position
(as evil-open-above does at the current line's BOL) advances the marker
past the insertion, keeping it on the original source line rather than on
the newly created empty line.")

(defvar-local config-todo--newline-inserted nil
  "Non-nil when a newline was purely inserted during the current command.
Set by `config-todo--after-change-track-newline'; cleared by
`config-todo--update-prev-line-marker' at the end of each command cycle.
Guards `config-todo--prefix-date-on-newline' against firing on commands
that merely empty a line (e.g. evil dw) rather than opening a new one.")

(cl-defun config-todo--update-prev-line-marker ()
  "Advance `config-todo--prev-line-marker' to the current line."
  ;; NOTE: set-marker's third arg is a buffer, not an insertion type.
  ;; Insertion type t is set once via copy-marker and persists on the marker object.
  (let ((new-bol (save-excursion (beginning-of-line) (point))))
    (if config-todo--prev-line-marker
        (set-marker config-todo--prev-line-marker new-bol)
      (setq config-todo--prev-line-marker (copy-marker new-bol t))))
  (setq config-todo--newline-inserted nil))

(cl-defun config-todo--toggle-done ()
  "Toggle the current line between TODO and DONE.
When toggling to DONE, insert a completion date. Preserves all other fields."
  (let ((it (config-todo--parse-line)))
    (when it
      (if (string= (config-todo-item-state it) "TODO")
          (setf (config-todo-item-state it) "DONE"
                (config-todo-item-done-date it) (format-time-string "%F"))
        (setf (config-todo-item-state it) "TODO"
              (config-todo-item-done-date it) nil))
      (config-todo--replace-line it))))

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
  (let ((it (config-todo--parse-line)))
    (when it (config-todo-item-prefix it))))

(cl-defun config-todo--assign-orderings (items)
  "Return a parallel list of new ordering lists for ITEMS.
ITEMS is a list of `config-todo-item' structs.  Items with no
ordering produce nil in the corresponding output position.

Numbering always starts from 1.  Algorithm: carry PREV (last
emitted ordering) as state.  For each item at depth D:
  - D <= length(prev): same or shallower -- slice prefix,
    increment element at D.
  - D =  length(prev)+1: one level deeper -- append 1 to prev
    (first child).
Items may not grow by more than one level at a time."
  (let ((prev nil))
    (mapcar
     (lambda (it)
       (let ((o (config-todo-item-ordering it)))
         (if (null o)
             nil
           (let* ((d   (length o))
                  (new (if (<= d (length prev))
                           ;; Same depth or shallower: keep first d-1 elements of
                           ;; prev as the shared prefix, increment element at depth d.
                           (append (cl-subseq prev 0 (1- d))
                                   (list (1+ (nth (1- d) prev))))
                         ;; Exactly one level deeper (or first item with no anchor): first child.
                         ;; When prev=nil and d=1, this fires and correctly returns (1).
                         (append prev (list 1)))))
             (setq prev new)
             new))))
     items)))

(cl-defun config-todo--renumber-region (start end)
  "Renumber all ordered TODO lines between START and END.
Numbering always starts from 1, preserving depth structure."
  (let* ((entries
          (save-excursion
            (goto-char start)
            (beginning-of-line)
            (let (acc)
              (while (< (point) end)
                (let ((it (config-todo--parse-line)))
                  (when it
                    (push (cons (line-beginning-position) it) acc)))
                (forward-line 1))
              (nreverse acc))))
         (new-orderings
          (config-todo--assign-orderings (mapcar #'cdr entries))))
    ;; Apply backwards so earlier buffer positions stay valid.
    (cl-mapcar (lambda (entry new-o)
                 (save-excursion
                   (goto-char (car entry))
                   (setf (config-todo-item-ordering (cdr entry)) new-o)
                   (config-todo--replace-line (cdr entry))))
               (nreverse entries)
               (nreverse new-orderings))))

(cl-defun config-todo--ordering-group-start (pos)
  "Return the buffer position of the first line of the ordering group at POS.
An ordering group is a maximal contiguous sequence of lines where every
line is a valid `config-todo-item', has an ordering, and shares the same
prefix (including nil).  Walk backward from POS until either the buffer
start or a line that breaks one of those conditions is reached.
POS is assumed to be on a valid ordered TODO line."
  (save-excursion
    (goto-char pos)
    (beginning-of-line)
    (let* ((it     (config-todo--parse-line))
           (prefix (and it (config-todo-item-prefix it))))
      (while (and (> (line-beginning-position) (point-min))
                  (let ((prev (save-excursion
                                (forward-line -1)
                                (config-todo--parse-line))))
                    (and prev
                         (config-todo-item-ordering prev)
                         (equal (config-todo-item-prefix prev) prefix))))
        (forward-line -1))
      (line-beginning-position))))

(cl-defun config-todo--ordering-group-end (pos)
  "Return the buffer position AFTER the last line of the ordering group at POS.
Returns the `line-beginning-position' of the first line not in the group,
or `point-max' if the group runs to end of buffer.  See
`config-todo--ordering-group-start' for the group definition."
  (save-excursion
    (goto-char pos)
    (beginning-of-line)
    (let* ((it     (config-todo--parse-line))
           (prefix (and it (config-todo-item-prefix it))))
      ;; Walk forward as long as the next line belongs to the same group.
      (while (and (not (eobp))
                  (let ((next (save-excursion
                                (forward-line 1)
                                (and (not (eobp))
                                     (config-todo--parse-line)))))
                    (and next
                         (config-todo-item-ordering next)
                         (equal (config-todo-item-prefix next) prefix))))
        (forward-line 1))
      ;; Now on the last line of the group.  Return start of the following line.
      (save-excursion (forward-line 1) (point)))))

(cl-defun config-todo--renumber-group-at-point ()
  "Renumber the entire ordering group containing point.
Does nothing if point is not on an ordered item."
  (when (config-todo--ordering-at-point)
    (let ((pos (point)))
      (config-todo--renumber-region
       (config-todo--ordering-group-start pos)
       (config-todo--ordering-group-end pos)))))

(cl-defun config-todo--renumber-after-deletion (pos)
  "Renumber the ordering group at POS after a line has been deleted.
If POS is not on a valid ordered TODO line, do nothing."
  ;; save-excursion alone is insufficient here: replace-line deletes and
  ;; re-inserts each line, which moves any marker that falls within the
  ;; deleted span to BOL.  Save the column explicitly so we can restore it
  ;; after save-excursion may have left us at BOL.
  (let ((col (current-column)))
    (save-excursion
      (goto-char pos)
      (config-todo--renumber-group-at-point))
    (move-to-column col)))

(defvar-local config-todo--lines-in-region-before nil
  "Line count in the changed region before modification.")

(cl-defun config-todo--before-change-track-lines (beg end)
  "Save line count in the region about to change."
  (setq config-todo--lines-in-region-before (count-lines beg end)))

(cl-defun config-todo--after-change-renumber (beg end _old-len)
  "Renumber ordering group at BEG if a line was deleted."
  (when (and config-todo--lines-in-region-before
             (< (count-lines beg end)
                config-todo--lines-in-region-before))
    (let ((inhibit-modification-hooks t))
      (config-todo--renumber-after-deletion beg))))

(cl-defun config-todo--after-change-track-newline (beg end old-len)
  "Set `config-todo--newline-inserted' when a newline is purely inserted."
  (when (and (zerop old-len)
             (save-excursion
               (goto-char beg)
               (search-forward "\n" end t)))
    (setq config-todo--newline-inserted t)))

(cl-defun config-todo--prefix-date-on-newline ()
  "Insert `TODO YYYY-MM-DD ' on empty new lines.
Copies the grouping prefix from the source line (tracked via
`config-todo--prev-line-marker'). The marker must be on the immediately
adjacent line; if it's further away a warning is shown and insertion is skipped.
Ordering depth is taken from the line directly above; a placeholder of that
depth is inserted, then the group is renumbered to assign the correct value."
  (when (and (bolp) (eolp) (not (use-region-p))
             config-todo--prev-line-marker
             config-todo--newline-inserted)
    (let* ((m     (marker-position config-todo--prev-line-marker))
           (above (save-excursion (forward-line -1) (line-beginning-position)))
           (below (save-excursion (forward-line  1) (line-beginning-position))))
      (when m
        (if (or (= m above) (= m below))
            (let* ((group-prefix (save-excursion
                                   (goto-char m)
                                   (config-todo--group-prefix-at-point)))
                   (above-depth  (save-excursion
                                   (forward-line -1)
                                   (let ((above-o (config-todo--ordering-at-point)))
                                     (and above-o (length above-o)))))
                   (number-part  (when above-depth
                                   (concat (config-todo--format-ordering
                                            (make-list above-depth 1))
                                           " "))))
              (beginning-of-line)
              (insert (if group-prefix
                          (format-time-string (concat group-prefix " TODO %F " (or number-part "")))
                        (format-time-string (concat "TODO %F " (or number-part "")))))
              (end-of-line)
              (when above-depth
                (config-todo--renumber-group-at-point))
              (end-of-line))
          (message "config-todo: marker not adjacent (marker=%d above=%d below=%d)"
                   m above below))))))

(cl-defun config-todo--collect-tags ()
  "Return a list of unique tag names (without # or @) from the buffer."
  (let (tags)
    (save-excursion
      (goto-char (point-min))
      (while (re-search-forward (rx (any "#@") (group (regexp config-todo-word-rx))) nil t)
        (push (match-string-no-properties 1) tags)))
    (delete-dups tags)))

(cl-defun config-todo--collect-prefixes (&optional state)
  "Return a list of unique group prefixes from the buffer.
When STATE is non-nil, only collect prefixes from lines with that state."
  (let (prefixes)
    (save-excursion
      (goto-char (point-min))
      (while (not (eobp))
        (let ((it (config-todo--parse-line)))
          (when (and it
                     (or (null state) (string= state (config-todo-item-state it)))
                     (config-todo-item-prefix it))
            (cl-pushnew (config-todo-item-prefix it) prefixes :test #'string=)))
        (forward-line)))
    prefixes))

(cl-defun config-todo--collect-separators ()
  "Return a list of separator labels from the buffer, in file order."
  (let (labels)
    (save-excursion
      (goto-char (point-min))
      (while (re-search-forward config-todo-separator-rx nil t)
        (push (match-string-no-properties 2) labels)))
    (nreverse labels)))

(cl-defun config-todo--format-separator (label)
  "Format a separator line for LABEL, matching existing separator style."
  (let* ((prefix (concat "--- " label " "))
         (width (max (or fill-column 90) (+ (length prefix) 3)))
         (dashes (make-string (- width (length prefix)) ?-)))
    (concat prefix dashes)))

(cl-defun config-todo--separator-insert-pos (label)
  "Return buffer position where a new item should be inserted under LABEL.
This is just before the next separator line, or `point-max' for
the last section."
  (save-excursion
    (goto-char (point-min))
    (let ((rx (concat "^-\\{3,\\} " (regexp-quote label) " -\\{3,\\}")))
      (when (re-search-forward rx nil t)
        (forward-line 1)
        (if (re-search-forward config-todo-separator-rx nil t)
            (match-beginning 0)
          (point-max))))))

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

(cl-defun config-todo--toggle-group-line (new-prefix)
  "Toggle the group prefix on the current line.
If NEW-PREFIX is nil, remove any existing prefix.
If NEW-PREFIX is a string, add it when the line has no prefix."
  (beginning-of-line)
  (let ((current (config-todo--group-prefix-at-point)))
    (cond
     ((and (null new-prefix) current)
      (delete-char (1+ (length current))))
     ((and new-prefix (null current)
           (looking-at (rx (or "TODO" "DONE") word-boundary)))
      (insert new-prefix " ")))))

(cl-defun config-todo-toggle-group ()
  "Toggle a grouping prefix on the current line or active region.
Determines the action from the first line: if it has a prefix, remove it
from all lines; if not, completing-read one prefix and add it to all lines."
  (interactive)
  (if (use-region-p)
      (let* ((end (copy-marker (region-end)))
             (any-prefix (save-excursion
                           (goto-char (region-beginning))
                           (beginning-of-line)
                           (catch 'found
                             (while (< (point) end)
                               (when (config-todo--group-prefix-at-point)
                                 (throw 'found t))
                               (forward-line 1)))))
             (new-prefix (unless any-prefix
                           (let ((p (completing-read "Group prefix: "
                                                     (config-todo--collect-prefixes))))
                             (unless (string-empty-p p) p)))))
        (save-excursion
          (goto-char (region-beginning))
          (beginning-of-line)
          (while (< (point) end)
            (config-todo--toggle-group-line new-prefix)
            (forward-line 1)))
        (set-marker end nil))
    (save-excursion
      (beginning-of-line)
      (let ((prefix (config-todo--group-prefix-at-point)))
        (config-todo--toggle-group-line (unless prefix
                                          (let ((p (completing-read "Group prefix: "
                                                                    (config-todo--collect-prefixes))))
                                            (unless (string-empty-p p) p))))))))

(cl-defun config-todo--adjust-last-segment (delta)
  "Add DELTA to the last segment of the ordering on the current line.
Skip adjustment if the line has no ordering."
  (let ((it (config-todo--parse-line)))
    (when (and it (config-todo-item-ordering it))
      (let* ((o        (config-todo-item-ordering it))
             (new-last (+ (car (last o)) delta)))
        (when (> new-last 0)
          (setf (config-todo-item-ordering it)
                (append (butlast o) (list new-last)))
          (config-todo--replace-line it))))))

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
        (let ((it (config-todo--parse-line)))
          (if (and it (string= (config-todo-item-state it) "DONE"))
              (let ((prefix (config-todo-item-prefix it)))
                (if (and prefix (member prefix active-prefixes))
                    (progn
                      (cl-pushnew prefix skipped-prefixes :test #'string=)
                      (forward-line))
                  (push (buffer-substring-no-properties
                         (line-beginning-position) (line-end-position))
                        done-lines)
                  (delete-region (line-beginning-position)
                                 (min (1+ (line-end-position)) (point-max)))))
            (forward-line)))))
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

(cl-defun config-todo-append (state description prefix)
  "Serialize a STATE item and insert it at point in the current buffer."
  (let* ((today (format-time-string "%F"))
         (line (config-todo--serialize-item
                (make-config-todo-item
                 :prefix    (unless (string-empty-p prefix) prefix)
                 :state     state
                 :date      today
                 :done-date (when (string= state "DONE") today)
                 :item      description))))
    (unless (bolp) (insert "\n"))
    (insert line "\n")))

(cl-defun config-todo--goto-separator (separator)
  "Move point to the insertion position for SEPARATOR in the current buffer.
Creates SEPARATOR at end of buffer if it does not exist yet."
  (let ((pos (config-todo--separator-insert-pos separator)))
    (if pos
        (goto-char pos)
      (goto-char (point-max))
      (unless (bolp) (insert "\n"))
      (insert (config-todo--format-separator separator) "\n"))))

(cl-defun config-todo-add-todo (description prefix separator)
  "Add a new TODO under SEPARATOR in `config-todo-file'.
Creates SEPARATOR if it does not exist yet."
  (interactive
   (let* ((desc (read-string "TODO: "))
          (buf (find-file-noselect config-todo-file))
          (pfx (completing-read "Group prefix (empty for none): "
                                (with-current-buffer buf
                                  (config-todo--collect-prefixes "TODO"))
                                nil nil nil nil ""))
          (separators (with-current-buffer buf
                        (config-todo--collect-separators)))
          (choice (completing-read "Separator: " separators)))
     (list desc pfx choice)))
  (with-current-buffer (find-file-noselect config-todo-file)
    (config-todo--goto-separator separator)
    (config-todo-append "TODO" description prefix)
    (save-buffer)))

(cl-defun config-todo-add-done (description prefix separator)
  "Add a new DONE item under SEPARATOR in `config-todo-file'.
Creates SEPARATOR if it does not exist yet."
  (interactive
   (let* ((desc (read-string "DONE: "))
          (buf (find-file-noselect config-todo-file))
          (pfx (completing-read "Group prefix (empty for none): "
                                (with-current-buffer buf
                                  (config-todo--collect-prefixes "DONE"))
                                nil nil nil nil ""))
          (separators (with-current-buffer buf
                        (config-todo--collect-separators)))
          (choice (completing-read "Separator: " separators)))
     (list desc pfx choice)))
  (with-current-buffer (find-file-noselect config-todo-file)
    (config-todo--goto-separator separator)
    (config-todo-append "DONE" description prefix)
    (save-buffer)))

;;; Line movement

(defun config-todo-move-line-up ()
  "Move the current line up one line."
  (interactive)
  (unless (= (line-beginning-position) (point-min))
    ;; Save column before the swap: transpose-lines leaves point at col 0, so
    ;; we capture the current display column and restore it after moving, so
    ;; the cursor rides along with the line instead of snapping to the start.
    (let ((col (current-column)))
      (config-todo--remove-folds-in-region
       (save-excursion (forward-line -1) (point)) (line-end-position))
      (transpose-lines 1)
      (forward-line -2)
      (move-to-column col))))

(defun config-todo-move-line-down ()
  "Move the current line down one line."
  (interactive)
  (unless (= (line-end-position) (point-max))
    ;; Same col trick as move-line-up.
    (let ((col (current-column)))
      (config-todo--remove-folds-in-region
       (line-beginning-position) (save-excursion (forward-line 1) (line-end-position)))
      (forward-line 1)
      (transpose-lines 1)
      (forward-line -1)
      (move-to-column col))))

(cl-defun config-todo--group-bounds-at-point ()
  "Return (start . end) for the group containing point.
A group is a maximal contiguous run of todo lines sharing the same prefix.
start is the beginning of the first line; end is the beginning of the line
after the last (exclusive).  Returns nil if point is not on a todo line."
  (let ((it (config-todo--parse-line)))
    (when it
      (let ((prefix (config-todo-item-prefix it)))
        (cons
         (save-excursion
           (while (and (> (line-beginning-position) (point-min))
                       (save-excursion
                         (forward-line -1)
                         (let ((prev (config-todo--parse-line)))
                           (and prev (equal (config-todo-item-prefix prev) prefix)))))
             (forward-line -1))
           (line-beginning-position))
         (save-excursion
           (while (save-excursion
                    (forward-line 1)
                    (and (not (eobp))
                         (let ((next (config-todo--parse-line)))
                           (and next (equal (config-todo-item-prefix next) prefix)))))
             (forward-line 1))
           (forward-line 1)
           (point)))))))

(defun config-todo-move-group-up ()
  "Move the group at point up past the immediately preceding group."
  (interactive)
  (let ((bounds (config-todo--group-bounds-at-point)))
    (when bounds
      (let* ((g-start    (car bounds))
             (g-end      (cdr bounds))
             (cur-offset (- (line-beginning-position) g-start))
             (prev-start
              (when (> g-start (point-min))
                (save-excursion
                  (goto-char g-start)
                  (forward-line -1)
                  (let ((it (config-todo--parse-line)))
                    (when it
                      (let ((prev-prefix (config-todo-item-prefix it)))
                        (while (and (> (line-beginning-position) (point-min))
                                    (save-excursion
                                      (forward-line -1)
                                      (let ((n (config-todo--parse-line)))
                                        (and n (equal (config-todo-item-prefix n)
                                                      prev-prefix)))))
                          (forward-line -1))
                        (line-beginning-position))))))))
        (when prev-start
          (config-todo--remove-folds-in-region prev-start g-end)
          (let ((col       (current-column))
                (prev-text (buffer-substring prev-start g-start))
                (cur-text  (buffer-substring g-start g-end)))
            (delete-region prev-start g-end)
            (goto-char prev-start)
            (insert cur-text prev-text)
            (goto-char (+ prev-start cur-offset))
            (move-to-column col)))))))

(defun config-todo-move-group-down ()
  "Move the group at point down past the immediately following group."
  (interactive)
  (let ((bounds (config-todo--group-bounds-at-point)))
    (when bounds
      (let* ((g-start    (car bounds))
             (g-end      (cdr bounds))
             (cur-offset (- (line-beginning-position) g-start))
             (next-end
              (save-excursion
                (goto-char g-end)
                (let ((it (config-todo--parse-line)))
                  (when it
                    (let ((next-prefix (config-todo-item-prefix it)))
                      (while (save-excursion
                               (forward-line 1)
                               (and (not (eobp))
                                    (let ((n (config-todo--parse-line)))
                                      (and n (equal (config-todo-item-prefix n)
                                                    next-prefix)))))
                        (forward-line 1))
                      (forward-line 1)
                      (point)))))))
        (when next-end
          (config-todo--remove-folds-in-region g-start next-end)
          (let ((col       (current-column))
                (cur-text  (buffer-substring g-start g-end))
                (next-text (buffer-substring g-end next-end)))
            (delete-region g-start next-end)
            (goto-char g-start)
            (insert next-text cur-text)
            (goto-char (+ g-start (length next-text) cur-offset))
            (move-to-column col)))))))

;;; Group highlight

(defvar-local config-todo--group-highlight-overlays nil
  "Overlays highlighting group prefixes matching point's group.")

(defvar-local config-todo--group-highlight-prefix 'none
  "The group prefix currently highlighted, or symbol `none' when unset.")

(cl-defun config-todo--update-group-highlight ()
  "Highlight group prefixes matching the current line's group.
Tracks the previous prefix to avoid redundant buffer scans."
  (let ((prefix (config-todo--group-prefix-at-point)))
    (unless (equal prefix config-todo--group-highlight-prefix)
      (mapc #'delete-overlay config-todo--group-highlight-overlays)
      (setq config-todo--group-highlight-overlays nil
            config-todo--group-highlight-prefix prefix)
      (when prefix
        (save-excursion
          (goto-char (point-min))
          (let ((rx (concat "^" (regexp-quote prefix) " "
                            "\\(?:TODO\\|DONE\\|NOTE\\)\\b")))
            (while (re-search-forward rx nil t)
              (let ((ov (make-overlay (line-beginning-position)
                                      (+ (line-beginning-position) (length prefix)))))
                (overlay-put ov 'face 'config-todo-group-current-face)
                (push ov config-todo--group-highlight-overlays)))))))))

;;; Mode

(define-derived-mode config-todo-mode text-mode "config-todo"
  "Line-based TODO text file mode."
  (setq font-lock-defaults '(config-todo-font-lock-keywords))
  (setq-local paragraph-separate (concat "[ \t\f]*$\\|" config-todo-separator-rx))
  (setq-local paragraph-start    (concat "\f\\|[ \t]*$\\|" config-todo-separator-rx))
  (hl-line-mode 1)
  (add-hook 'completion-at-point-functions #'config-todo--capf nil t)
  (add-hook 'post-command-hook #'config-todo--prefix-date-on-newline nil t)
  ;; Append (:append t) so this runs after prefix-date-on-newline.
  (add-hook 'post-command-hook #'config-todo--update-prev-line-marker t t)
  (add-hook 'before-change-functions #'config-todo--before-change-track-lines nil t)
  (add-hook 'after-change-functions #'config-todo--after-change-renumber nil t)
  (add-hook 'after-change-functions #'config-todo--after-change-track-newline nil t)
  ;; Group highlight: ordering does not matter; only reads the parsed line.
  (add-hook 'post-command-hook #'config-todo--update-group-highlight nil t)
  (add-hook 'after-revert-hook
            (lambda () (setq config-todo--fold-overlays nil)) nil t))

;;; Date gradient
;;
;; Age-based color gradient for dates, matching the visual pattern
;; in config-jj-blame-mode.  Opt-in via `config-todo-timestamp-gradient-mode'.

(define-minor-mode config-todo-timestamp-gradient-mode
  "Toggle age-based recency gradient on dates.
Refontifies the buffer on toggle."
  :lighter " todo-grad"
  :group 'config-todo
  ;; `font-lock-fontify-buffer' is interactive-only; flush+ensure is the
  ;; programmatic equivalent.
  (font-lock-flush)
  (font-lock-ensure))

(defcustom config-todo-gradient-recent-color "#859900"
  "Foreground color for recent dates (default: solarized green)."
  :type 'color
  :group 'config-todo)

(defcustom config-todo-gradient-old-color "#dc322f"
  "Foreground color for old dates (default: solarized red)."
  :type 'color
  :group 'config-todo)

(defcustom config-todo-gradient-range-days (* 30 6)
  "Age in days at which dates are fully the old color.
Dates newer than this are interpolated; older ones are clamped."
  :type 'integer
  :group 'config-todo)

(cl-defun config-todo--date-recency-ratio (date-string)
  "Return a ratio in [0.0, 1.0] for how recent DATE-STRING is.
0.0 means >= `config-todo-gradient-range-days' old; 1.0 means now."
  (let* ((time (date-to-time date-string))
         (age-seconds (float-time (time-subtract nil time)))
         (range-seconds (* config-todo-gradient-range-days 86400.0))
         (ratio (- 1.0 (/ age-seconds range-seconds))))
    (max 0.0 (min 1.0 ratio))))

(cl-defun config-todo--interpolate-color (ratio)
  "Interpolate between old and recent gradient colors by RATIO.
RATIO 0.0 = old color, 1.0 = recent color."
  (let ((c0 (color-values config-todo-gradient-old-color))
        (c1 (color-values config-todo-gradient-recent-color)))
    (cl-flet ((lerp (a b) (min 255 (max 0 (ash (+ a (round (* ratio (- b a)))) -8)))))
      (format "#%02x%02x%02x"
              (lerp (nth 0 c0) (nth 0 c1))
              (lerp (nth 1 c0) (nth 1 c1))
              (lerp (nth 2 c0) (nth 2 c1))))))

;; end date gradient stuff

;;; Folding

(defvar-local config-todo--fold-overlays nil
  "List of fold overlays currently active in this buffer.")

(cl-defun config-todo--section-fold-bounds ()
  "Return (START . END) for the foldable content of the section at point.
START is the buffer position of the first content line after the separator.
END is the buffer position of the start of the next separator (exclusive),
or `point-max'.  Returns nil when point is not within a separator-headed
section, or the section contains no content."
  (save-excursion
    (beginning-of-line)
    (let ((sep-start
           (cond
            ((looking-at config-todo-separator-rx)
             (line-beginning-position))
            ((re-search-backward config-todo-separator-rx nil t)
             (line-beginning-position))
            (t nil))))
      (when sep-start
        (let* ((fold-start (save-excursion
                             (goto-char sep-start)
                             (forward-line 1)
                             (point)))
               (next-boundary (save-excursion
                                (goto-char sep-start)
                                (end-of-line)
                                (if (re-search-forward config-todo-separator-rx nil t)
                                    (match-beginning 0)
                                  (point-max)))))
          (when (< fold-start next-boundary)
            (cons fold-start next-boundary)))))))

(cl-defun config-todo--fold-overlay-at (start end)
  "Return the fold overlay exactly covering [START, END), or nil."
  (cl-find-if (lambda (ov)
                (and (= (overlay-start ov) start)
                     (= (overlay-end ov) end)))
              config-todo--fold-overlays))

(cl-defun config-todo--make-fold-overlay (start end)
  "Create a fold overlay for the region [START, END) and return it.
Hides the region and places an after-string indicator at the end
of the preceding line."
  (let* ((n (count-lines start end))
         (indicator (propertize (format " ...[%d line%s]" n (if (= n 1) "" "s"))
                                'face 'config-todo-fold-indicator-face))
         (ov (make-overlay start end))
         (hpos (max (point-min) (1- start)))
         (header-ov (make-overlay hpos hpos)))
    (overlay-put ov 'display "")
    (overlay-put header-ov 'after-string indicator)
    (overlay-put ov 'config-todo-header-ov header-ov)
    ov))

(cl-defun config-todo--delete-fold-overlay (ov)
  "Delete fold overlay OV and its associated header overlay, if any."
  (let ((header-ov (overlay-get ov 'config-todo-header-ov)))
    (when header-ov (delete-overlay header-ov)))
  (delete-overlay ov))

(cl-defun config-todo--remove-folds-in-region (beg end)
  "Remove fold overlays overlapping [BEG, END)."
  (let (keep)
    (dolist (ov config-todo--fold-overlays)
      (if (and (< (overlay-start ov) end)
               (> (overlay-end ov) beg))
          (config-todo--delete-fold-overlay ov)
        (push ov keep)))
    (setq config-todo--fold-overlays keep)))

(cl-defun config-todo--toggle-fold-region (bounds)
  "Toggle the fold overlay for BOUNDS, a (START . END) cons.
Returns non-nil when BOUNDS is non-nil."
  (when bounds
    (let* ((start (car bounds))
           (end   (cdr bounds))
           (existing (config-todo--fold-overlay-at start end)))
      (if existing
          (progn
            (config-todo--delete-fold-overlay existing)
            (setq config-todo--fold-overlays
                  (delq existing config-todo--fold-overlays)))
        (push (config-todo--make-fold-overlay start end)
              config-todo--fold-overlays))
      t)))

(cl-defun config-todo--group-fold-bounds ()
  "Return (START . END) for the foldable content of the group at point.
START is the beginning of the second line of the group (first line stays
visible as a header).  END is the exclusive end of the group.
Returns nil when point is not on a todo line, the line has no group prefix,
or the group has only one line."
  (let ((bounds (and (config-todo--group-prefix-at-point)
                     (config-todo--group-bounds-at-point))))
    (when bounds
      (let ((fold-start (save-excursion
                          (goto-char (car bounds))
                          (forward-line 1)
                          (point)))
            (fold-end (cdr bounds)))
        (when (< fold-start fold-end)
          (cons fold-start fold-end))))))

(cl-defun config-todo-dwim ()
  "Do-what-I-mean for TAB in `config-todo-mode'.
On a separator line, toggle the section fold.
On a grouped line, toggle the group fold.
Otherwise, run `completion-at-point'."
  (interactive)
  (cond
   ((save-excursion
      (beginning-of-line)
      (looking-at config-todo-separator-rx))
    (config-todo-toggle-fold))
   ((config-todo--group-prefix-at-point)
    (or (config-todo--toggle-fold-region (config-todo--group-fold-bounds))
        (message "Group has only one line")))
   (t (completion-at-point))))

(cl-defun config-todo-toggle-fold ()
  "Toggle folding of the section at point."
  (interactive)
  (or (config-todo--toggle-fold-region (config-todo--section-fold-bounds))
      (message "No foldable section at point")))

(cl-defun config-todo-fold-all ()
  "Fold all separator-headed sections in the buffer."
  (interactive)
  (save-excursion
    (goto-char (point-min))
    (while (re-search-forward config-todo-separator-rx nil t)
      (let ((bounds (config-todo--section-fold-bounds)))
        (when (and bounds
                   (not (config-todo--fold-overlay-at
                         (car bounds) (cdr bounds))))
          (push (config-todo--make-fold-overlay (car bounds) (cdr bounds))
                config-todo--fold-overlays))))))

(cl-defun config-todo-unfold-all ()
  "Remove all section folds in the buffer."
  (interactive)
  (mapc #'config-todo--delete-fold-overlay config-todo--fold-overlays)
  (setq config-todo--fold-overlays nil))

(with-eval-after-load 'evil
  (evil-define-motion config-todo-forward-section (count)
    "Move to the line before the next separator, or end of buffer."
    :type line
    (dotimes (_ (or count 1))
      (end-of-line)
      (if (re-search-forward config-todo-separator-rx nil t)
          (forward-line -1)
        (goto-char (point-max)))))

  (evil-define-motion config-todo-backward-section (count)
    "Move to the line after the previous separator, or beginning of buffer."
    :type line
    (dotimes (_ (or count 1))
      (beginning-of-line)
      (if (re-search-backward config-todo-separator-rx nil t)
          (forward-line 1)
        (goto-char (point-min)))))

  (evil-define-text-object config-todo-around-section (count &optional _beg _end _type)
    "Select from the top separator (inclusive) to just before the bottom separator."
    :type line
    (let* ((rx config-todo-separator-rx)
           (start (save-excursion
                    (beginning-of-line)
                    (if (looking-at rx)
                        (line-beginning-position)
                      (if (re-search-backward rx nil t)
                          (line-beginning-position)
                        (point-min)))))
           (end-pos (save-excursion
                      (end-of-line)
                      (if (re-search-forward rx nil t)
                          (progn (goto-char (match-beginning 0))
                                 (forward-line -1)
                                 (line-end-position))
                        (point-max)))))
      (evil-range start end-pos 'line)))

  (general-define-key
   :keymaps 'config-todo-mode-map
   :states '(visual operator)
   "ap" #'config-todo-around-section)

  (general-define-key
   :keymaps 'config-todo-mode-map
   :states 'normal
   "C-c C-c" #'config-todo-do
   "C-c C-a" #'config-todo-archive-refile
   "C-c C-g" #'config-todo-toggle-group
   "C-c C-t" #'config-todo-tag-word
   "C-c C-s" #'config-todo-timestamp-gradient-mode
   "C-c C-h" #'config-todo-toggle-fold
   "M-l" #'config-todo-add-subnumber
   "M-h" #'config-todo-remove-subnumber
   "M-j" #'config-todo-move-line-down
   "M-k" #'config-todo-move-line-up
   "M-J" #'config-todo-move-group-down
   "M-K" #'config-todo-move-group-up
   "]]" #'config-todo-forward-section
   "[[" #'config-todo-backward-section
   "za" #'config-todo-toggle-fold
   "zM" #'config-todo-fold-all
   "zR" #'config-todo-unfold-all
   "TAB" #'config-todo-dwim)
  (general-define-key
   :keymaps 'config-todo-mode-map
   :states 'insert
   "C-c C-g" #'config-todo-toggle-group
   "M-l" #'config-todo-add-subnumber
   "M-h" #'config-todo-remove-subnumber
   "M-j" #'config-todo-move-line-down
   "M-k" #'config-todo-move-line-up
   "M-J" #'config-todo-move-group-down
   "M-K" #'config-todo-move-group-up))

(add-to-list 'auto-mode-alist
             `(,(concat "\\`" (regexp-quote (expand-file-name config-todo-file)) "\\'")
               . config-todo-mode))
(add-to-list 'auto-mode-alist
             `(,(concat "\\`" (regexp-quote (expand-file-name config-todo-done-file)) "\\'")
               . config-todo-mode))

;; (with-eval-after-load 'config-evil-helpers
;;   (--evil-define-splits "todo"
;;                         #'(lambda () (interactive)
;;                             (find-file (expand-file-name config-todo-file))))
;;   (evil-ex-define-cmd "nt[odo]" #'config-todo-add-todo)
;;   (evil-ex-define-cmd "ndone" #'config-todo-add-done))

(provide 'config-todo)
