;; -*- lexical-binding: t; -*-

;; config-todo -- line-based TODO file mode
;;
;; Schema: [PREFIX] KIND DATE [DATE] [NUMBER] [PRIORITY] DESCRIPTION [#tag ...] [-- ANNOTATION]
;;
;; GROUP      - optional non-whitespace grouping prefix (e.g. "foobar", "rust-1.94")
;; KIND       - TODO or DONE
;; DATE       - ISO 8601 creation date (YYYY-MM-DD)
;; [DATE]     - ISO 8601 completion date, inserted when marking DONE
;; [ORDERING] - hierarchical number like 1 or 1.2 or 1.2.1 (digits separated by .)
;; [PRIORITY] - one or more + characters (e.g. "+", "+++")
;; [#tag]     - space-delimited #tag or @tag labels
;; [-- ANNOTATION] - free-form trailing note after " -- ". There can be more than one
;;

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

(defface config-todo-ordering-face
  `((t . (:inherit sol-strong-foreground)))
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

(defconst config-todo-ordering-rx
  (rx (one-or-more digit) "."
      (optional (one-or-more digit) (zero-or-more "." (one-or-more digit))))
  "Regexp matching a hierarchical ordering like 1. or 1.2 or 1.2.1.
Single-level orderings require a trailing dot (1.) to disambiguate from
plain description text.")

(defconst config-todo-priority-rx
  (rx (one-or-more "+"))
  "Regexp matching a priority marker like + or +++.")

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
    (,(rx (group (regexp config-todo-priority-rx)))
     (1 'config-todo-priority-face))
    ;; KIND keywords at start of line (with optional group prefix)
    (,(rx line-start (regexp config-todo--prefix-rx) (group "TODO") word-boundary)
     (1 'config-todo-todo-face))
    (,(rx line-start (regexp config-todo--prefix-rx) (group "DONE") word-boundary)
     (1 'config-todo-done-face))
    ;; ISO dates
    (,(rx word-boundary
          (group (= 4 (any digit)) "-" (any "0-1") (any digit) "-" (any "0-3") (any digit))
          word-boundary)
     (1 'config-todo-date-face))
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
    (,(rx (group " -- ") (group (one-or-more any)) line-end)
     (1 'config-todo-annotation-marker-face)
     (2 'config-todo-annotation-face)))
  "Font-lock keywords for `config-todo-mode'.")

;;; Struct

(cl-defstruct config-todo-item
  "Maps to a single line of the TODO file"
  prefix kind date done-date ordering priority item)

(cl-defun config-todo--parse-line (&optional line)
  "Parse LINE (or the current buffer line) into a `config-todo-item', or nil.
Returns nil for non-todo lines and for dangling lines (no item text)."
  (let ((str (or line
                 (buffer-substring-no-properties
                  (line-beginning-position) (line-end-position)))))
    (when (string-match
           (rx line-start
               (optional (group (regexp config-todo-word-rx)) " ")   ; 1: prefix
               (group (or "TODO" "DONE")) " "                        ; 2: kind
               (group (regexp config-todo-timestamp-rx))             ; 3: date
               (optional " " (group (regexp config-todo-timestamp-rx))) ; 4: done-date
               " "
               (optional (group (regexp config-todo-ordering-rx)) " ") ; 5: ordering
               (optional (group (regexp config-todo-priority-rx)) " ") ; 6: priority
               (group (one-or-more any)))                            ; 7: item
           str)
      ;; Capture all groups before any call that resets match-data
      ;; (config-todo--parse-ordering uses split-string internally).
      (let ((prefix    (match-string 1 str))
            (kind      (match-string 2 str))
            (date      (match-string 3 str))
            (done-date (match-string 4 str))
            (ordering  (match-string 5 str))
            (priority  (match-string 6 str))
            (item      (match-string 7 str)))
        ;; A dangling line has only an ordering as its item (no space after
        ;; the ordering meant it couldn't match group 5).
        (unless (and (null ordering)
                     (string-match-p
                      (rx bos (regexp config-todo-ordering-rx) eos) item))
          (make-config-todo-item
           :prefix    prefix
           :kind      kind
           :date      date
           :done-date done-date
           :ordering  (when ordering (config-todo--parse-ordering ordering))
           :priority  priority
           :item      item))))))

(cl-defun config-todo--serialize-item (it)
  "Serialize a `config-todo-item' back to a line string."
  (concat
   (when (config-todo-item-prefix it)
     (concat (config-todo-item-prefix it) " "))
   (config-todo-item-kind it) " "
   (config-todo-item-date it)
   (when (config-todo-item-done-date it)
     (concat " " (config-todo-item-done-date it)))
   " "
   (when (config-todo-item-ordering it)
     (concat (config-todo--format-ordering (config-todo-item-ordering it)) " "))
   (when (config-todo-item-priority it)
     (concat (config-todo-item-priority it) " "))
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

When the item already has an ordering, this is a no-op if the new depth
would exceed the preceding same-group item's depth by more than 1 (an
invalid depth gap per `config-todo--assign-orderings').

When inserting an initial ordering on an unordered item, the whole merged
group is renumbered in case the new item bridges adjacent ordered groups."
  (interactive)
  (let ((it (config-todo--parse-line)))
    (when it
      (let ((o (config-todo-item-ordering it)))
        (if o
            ;; Item already has ordering: check depth validity before modifying.
            (let ((prev-o
                   (when (> (line-number-at-pos) 1)
                     (save-excursion
                       (forward-line -1)
                       (let ((prev-it (config-todo--parse-line)))
                         ;; Only use predecessor when it is in the same group
                         ;; (same text prefix and has an ordering).
                         (when (and prev-it
                                    (config-todo-item-ordering prev-it)
                                    (equal (config-todo-item-prefix prev-it)
                                           (config-todo-item-prefix it)))
                           (config-todo-item-ordering prev-it)))))))
              ;; No-op when current depth already exceeds preceding item's:
              ;; appending one more level creates a gap assign-orderings
              ;; cannot bridge.
              (unless (and prev-o (> (length o) (length prev-o)))
                (setf (config-todo-item-ordering it) (append o '(1)))
                (config-todo--replace-line it)
                (let* ((pos        (point))
                       (new-o      (config-todo-item-ordering it))
                       (next-start (save-excursion (forward-line 1) (point)))
                       (grp-end    (config-todo--ordering-group-end pos)))
                  (when (< next-start grp-end)
                    (config-todo--renumber-region next-start grp-end new-o)))))
          ;; Item has no ordering: insert 1. and renumber the combined group
          ;; in case this joins previously separate groups above and below.
          (setf (config-todo-item-ordering it) '(1))
          (config-todo--replace-line it)
          (config-todo--renumber-group-at-point)))))
  (end-of-line))

(cl-defun config-todo-remove-subnumber ()
  "Remove the last sublevel; strip ordering entirely when single-level.
When removing a level, if the line above has an ordering whose prefix
matches the new (shallower) ordering, the last element is set to the line
above's element at that depth + 1, keeping sibling ordering consistent.

When the ordering is stripped entirely, the original group is split in two.
Both halves are renumbered independently (each starting from 1) since they
are now separate groups."
  (interactive)
  (let ((it (config-todo--parse-line)))
    (when (and it (config-todo-item-ordering it))
      (let* ((o     (config-todo-item-ordering it))
             (new-o (when (> (length o) 1) (butlast o))))
        (setf (config-todo-item-ordering it)
              (when new-o
                (let* ((depth        (length new-o))
                       (prefix       (butlast new-o))
                       (anchor       (when (> (line-number-at-pos) 1)
                                       (save-excursion
                                         (forward-line -1)
                                         (config-todo--ordering-at-point))))
                       ;; Only use anchor when its prefix at this depth matches.
                       (anchor-prefix (when (and anchor (>= (length anchor) depth))
                                        (cl-subseq anchor 0 (1- depth)))))
                  ;; At depth-1 both anchor-prefix and prefix are nil; (equal nil nil)=t
                  ;; is intentional: any depth-1 anchor is in the same top-level group.
                  (if (and anchor (>= (length anchor) depth)
                           (equal anchor-prefix prefix))
                      ;; Delegate sibling numbering to assign-orderings.
                      (car (config-todo--assign-orderings
                            (list (make-config-todo-item
                                   :kind "TODO" :date "" :item ""
                                   :ordering (make-list depth 0)))
                            anchor))
                    ;; Prefix doesn't match: use plain butlast result.
                    new-o))))
        (config-todo--replace-line it)
        (if (null (config-todo-item-ordering it))
            ;; Ordering was stripped entirely: the original group is now split.
            ;; Renumber both halves independently with nil anchor (from 1 each).
            ;; Both group boundaries are found fresh after replace-line to avoid
            ;; stale positions; group-end computed after replace-line as well.
            (let ((cur-start (line-beginning-position)))
              (save-excursion
                (forward-line -1)
                (when (config-todo--ordering-at-point)
                  (config-todo--renumber-region
                   (config-todo--ordering-group-start (point))
                   cur-start nil)))
              (save-excursion
                (forward-line 1)
                (when (config-todo--ordering-at-point)
                  (config-todo--renumber-region
                   (point)
                   (config-todo--ordering-group-end (point))
                   nil))))
          ;; Ordering was reduced (not stripped): renumber subsequent items
          ;; with the new shallower ordering as anchor.
          ;; group-end must be computed after replace-line (line length changed).
          (let* ((current-o  (config-todo-item-ordering it))
                 (next-start (save-excursion (forward-line 1) (point)))
                 (grp-end    (config-todo--ordering-group-end next-start)))
            (when (< next-start grp-end)
              (config-todo--renumber-region next-start grp-end current-o)))))))
  (end-of-line))

;;; Commands


(cl-defun config-todo--normalize-line (line)
  "Trim LINE. Return nil if dangling (no item text).
A line is dangling when the only remaining text after KIND and dates
is an ordering number or another bare date (parser backtracking artifact)."
  (let* ((line (string-trim line))
         (it   (config-todo--parse-line line))
         (item (and it (config-todo-item-item it))))
    (when (and item
               (not (string-match (rx bos (regexp config-todo-timestamp-rx) eos) item))
               (not (string-match (rx bos (regexp config-todo-ordering-rx) eos) item)))
      line)))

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
  "Marker at the BOL of the line point occupied at the end of the last command.

Updated by `config-todo--remove-dangling-line-on-leave', which runs as a
`post-command-hook' after every command.  The update happens at the end of
that hook function, after the dangling-line check, so the marker always
reflects where point was when the previous command finished — not where it
is now.  This makes it valid as a source line for `config-todo--prefix-date-on-newline':
when evil opens a new line (o or O), the marker still points to the line
the cursor just left.

Uses insertion type t so that a newline inserted at the marker position
(as evil-open-above does at the current line's BOL) advances the marker
past the insertion, keeping it on the original source line rather than on
the newly created empty line.")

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
    ;; NOTE: set-marker's third arg is a buffer, not an insertion type.
    ;; Insertion type t is set once via copy-marker and persists on the marker object.
    (let ((new-bol (save-excursion (beginning-of-line) (point))))
      (if config-todo--prev-line-marker
          (set-marker config-todo--prev-line-marker new-bol)
        (setq config-todo--prev-line-marker (copy-marker new-bol t))))))

(cl-defun config-todo--toggle-done ()
  "Toggle the current line between TODO and DONE.
When toggling to DONE, insert a completion date. Preserves all other fields."
  (let ((it (config-todo--parse-line)))
    (when it
      (if (string= (config-todo-item-kind it) "TODO")
          (setf (config-todo-item-kind it) "DONE"
                (config-todo-item-done-date it) (format-time-string "%F"))
        (setf (config-todo-item-kind it) "TODO"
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

(cl-defun config-todo--assign-orderings (items &optional anchor)
  "Given a list of `config-todo-item' structs and an optional ANCHOR ordering,
return a parallel list of new ordering lists (nil for items that have no ordering).

ANCHOR is the ordering of the line immediately above the first item; it seeds
PREV so the first ordered item becomes the natural successor of the anchor.

Algorithm: carry PREV (last emitted ordering) as state.  For each item at
depth D:
  - D <= length(prev): same or shallower -- slice prefix, increment element at D.
  - D =  length(prev)+1: one level deeper -- append 1 to prev (first child).
Items may not grow by more than one level at a time."
  (let ((prev anchor))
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

(cl-defun config-todo--renumber-region (start end &optional (anchor :auto))
  "Renumber all ordered TODO lines between START and END.
The ordering of the line immediately above START (if any) is used as the
anchor so that the region's first ordered item continues sequentially from
its predecessor.

ANCHOR controls the starting offset:
- If omitted (or :auto), detect from the line above START.
- If supplied explicitly (including nil), use that value directly.
  Passing nil forces numbering from 1 regardless of what is above the region."
  (let* (;; Collect (bol . item) pairs for each parseable line in region.
         (entries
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
         ;; Anchor: if :auto, detect from the line above START (the default).
         ;; Callers may pass an explicit anchor — including nil to force
         ;; numbering from 1 regardless of what is above the region.
         (anchor
          (if (eq anchor :auto)
              (when (> (save-excursion (goto-char start) (line-beginning-position))
                       (point-min))
                (save-excursion
                  (goto-char start)
                  (forward-line -1)
                  (config-todo--ordering-at-point)))
            anchor))
         ;; Compute new orderings in one pure call.
         (new-orderings
          (config-todo--assign-orderings (mapcar #'cdr entries) anchor)))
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

POS should be the position of the first line that follows the deleted
line — or any position within the tail of the group that still needs
renumbering.

If POS is not on a valid ordered TODO line, do nothing.

Finds the full extent of the ordering group via
`config-todo--ordering-group-start' and `config-todo--ordering-group-end',
then determines the anchor:
- If POS is the first line of its group: anchor is nil (renumber from 1).
- Otherwise: anchor is the ordering of the line immediately above POS.

The anchor guard uses `line-beginning-position' rather than a bare
comparison against POS, because POS may fall mid-way through a line.
Only lines from POS to the end of the group are renumbered; lines
before POS are assumed to already be correctly numbered."
  (save-excursion
    (goto-char pos)
    (let ((it (config-todo--parse-line)))
      (when (and it (config-todo-item-ordering it))
        (let* ((group-start (config-todo--ordering-group-start pos))
               (group-end   (config-todo--ordering-group-end   pos))
               (anchor
                (when (> (save-excursion (goto-char pos)
                                         (line-beginning-position))
                         group-start)
                  (save-excursion
                    (goto-char pos)
                    (forward-line -1)
                    (config-todo--ordering-at-point)))))
          (config-todo--renumber-region pos group-end anchor))))))

(cl-defun config-todo--prefix-date-on-newline ()
  "Insert `TODO YYYY-MM-DD ' on empty new lines.
Copies the grouping prefix from the source line (tracked via
`config-todo--prev-line-marker'). The marker must be on the immediately
adjacent line; if it's further away a warning is shown and insertion is skipped.
Ordering is always read from the line directly above, with the last element
incremented to form a sibling."
  (when (and (bolp) (eolp) (not (use-region-p))
             config-todo--prev-line-marker)
    (let* ((m     (marker-position config-todo--prev-line-marker))
           (above (save-excursion (forward-line -1) (line-beginning-position)))
           (below (save-excursion (forward-line  1) (line-beginning-position))))
      (when m
        (if (or (= m above) (= m below))
            (let* ((group-prefix (save-excursion
                                   (goto-char m)
                                   (config-todo--group-prefix-at-point)))
                   (anchor       (save-excursion
                                   (forward-line -1)
                                   (config-todo--ordering-at-point)))
                   ;; Placeholder has the same depth as anchor so assign-orderings
                   ;; produces a same-depth sibling (not a forced depth-1 item).
                   (new-ordering (when anchor
                                   (car (config-todo--assign-orderings
                                         (list (make-config-todo-item
                                                :kind "TODO" :date "" :item ""
                                                :ordering (make-list (length anchor) 0)))
                                         anchor))))
                   (number-part  (when new-ordering
                                   (concat (config-todo--format-ordering new-ordering) " "))))
              (beginning-of-line)
              (insert (if group-prefix
                          (format-time-string (concat group-prefix " TODO %F " (or number-part "")))
                        (format-time-string (concat "TODO %F " (or number-part "")))))
              (end-of-line)
              ;; Renumber items below the new line so the group stays consistent.
              ;; Only needed when an ordering was inserted; use new-ordering as anchor
              ;; so items before this line are not disturbed.
              (when new-ordering
                (let* ((pos        (point))
                       (next-start (save-excursion (forward-line 1) (point)))
                       (grp-end    (config-todo--ordering-group-end pos)))
                  (when (< next-start grp-end)
                    (config-todo--renumber-region next-start grp-end new-ordering)))))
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

(cl-defun config-todo--collect-prefixes (&optional kind)
  "Return a list of unique group prefixes from the buffer.
When KIND is non-nil, only collect prefixes from lines with that kind."
  (let (prefixes)
    (save-excursion
      (goto-char (point-min))
      (while (not (eobp))
        (let ((it (config-todo--parse-line)))
          (when (and it
                     (or (null kind) (string= kind (config-todo-item-kind it)))
                     (config-todo-item-prefix it))
            (cl-pushnew (config-todo-item-prefix it) prefixes :test #'string=)))
        (forward-line)))
    prefixes))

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

(cl-defun config-todo-move-line-down ()
  "Move the current line down one line, adjusting ordering."
  (interactive)
  (unless (save-excursion (forward-line 1) (eobp))
    (let ((col (current-column)))
      (beginning-of-line)
      (forward-line 1)
      (transpose-lines 1)
      (forward-line -1)
      ;; Increment moved line (now lower), decrement displaced line (now higher).
      ;; adjust-last-segment handles cross-group cases; renumber-region corrects
      ;; within-group sequential numbering afterward.
      (config-todo--adjust-last-segment 1)
      (save-excursion
        (forward-line -1)
        (config-todo--adjust-last-segment -1))
      (config-todo--renumber-group-at-point)
      (move-to-column col))))

(cl-defun config-todo-move-line-up ()
  "Move the current line up one line, adjusting ordering."
  (interactive)
  (unless (= (line-beginning-position) (point-min))
    (let ((col (current-column)))
      (beginning-of-line)
      (transpose-lines 1)
      (forward-line -2)
      ;; Decrement moved line (now higher), increment displaced line (now lower).
      ;; adjust-last-segment handles cross-group cases; renumber-region corrects
      ;; within-group sequential numbering afterward.
      (config-todo--adjust-last-segment -1)
      (save-excursion
        (forward-line 1)
        (config-todo--adjust-last-segment 1))
      (config-todo--renumber-group-at-point)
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
        (let ((it (config-todo--parse-line)))
          (if (and it (string= (config-todo-item-kind it) "DONE"))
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

(cl-defun config-todo-append (kind description prefix)
  "Append a new KIND entry to `config-todo-file'.
Prompts for KIND, DESCRIPTION, then an optional group PREFIX (empty means none)."
  (let* ((today (format-time-string "%F"))
         (line (config-todo--serialize-item
                (make-config-todo-item
                 :prefix    (unless (string-empty-p prefix) prefix)
                 :kind      kind
                 :date      today
                 :done-date (when (string= kind "DONE") today)
                 :item      description))))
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
   "M-h" #'config-todo-remove-subnumber)
  (general-define-key
   :keymaps 'config-todo-mode-map
   :states 'insert
   "C-c C-g" #'config-todo-toggle-group
   "M-l" #'config-todo-add-subnumber
   "M-h" #'config-todo-remove-subnumber))

(add-to-list 'auto-mode-alist
             `(,(concat "\\`" (regexp-quote (expand-file-name config-todo-file)) "\\'")
               . config-todo-mode))
(add-to-list 'auto-mode-alist
             `(,(concat "\\`" (regexp-quote (expand-file-name config-todo-done-file)) "\\'")
               . config-todo-mode))

(provide 'config-todo)
