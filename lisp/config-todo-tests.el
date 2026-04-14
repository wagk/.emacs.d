;;; config-todo-tests.el --- config-todo test cases  -*- lexical-binding: t; -*-

;; Stub solarized color variables used by config-todo face definitions,
;; so tests can run in batch mode without loading the full theme.
(dolist (var '(sol-red sol-cyan sol-yellow sol-blue))
  (unless (boundp var) (set var "#000000")))

(require 'cl-lib)
(require 'config-todo)


;;; config-todo--parse-line / config-todo--serialize-item

(ert-deftest config-todo-parse-line-basic ()
  (let ((it (config-todo--parse-line "TODO 2026-03-06 task")))
    (should (config-todo-item-p it))
    (should-not (config-todo-item-prefix it))
    (should (equal "TODO" (config-todo-item-state it)))
    (should (equal "2026-03-06" (config-todo-item-date it)))
    (should-not (config-todo-item-done-date it))
    (should-not (config-todo-item-ordering it))
    (should (equal "task" (config-todo-item-item it)))))

(ert-deftest config-todo-parse-line-full ()
  (let ((it (config-todo--parse-line "foo DONE 2026-01-01 2026-03-06 1.2 task #tag -- note")))
    (should (equal "foo" (config-todo-item-prefix it)))
    (should (equal "DONE" (config-todo-item-state it)))
    (should (equal "2026-01-01" (config-todo-item-date it)))
    (should (equal "2026-03-06" (config-todo-item-done-date it)))
    (should (equal '(1 2) (config-todo-item-ordering it)))
    (should (equal "task #tag -- note" (config-todo-item-item it)))))

(ert-deftest config-todo-parse-line-nil-for-dangling ()
  (should-not (config-todo--parse-line "TODO 2026-03-06"))
  (should-not (config-todo--parse-line "TODO 2026-03-06 1."))
  (should-not (config-todo--parse-line "random text"))
  (should-not (config-todo--parse-line "")))

(ert-deftest config-todo-parse-line-bare-number-is-item ()
  "A bare number without trailing dot is description text, not an ordering."
  (let ((it (config-todo--parse-line "TODO 2026-03-06 1")))
    (should (config-todo-item-p it))
    (should-not (config-todo-item-ordering it))
    (should (equal "1" (config-todo-item-item it)))))

(ert-deftest config-todo-serialize-roundtrip ()
  (dolist (line '("TODO 2026-03-06 task"
                  "foo TODO 2026-03-06 task"
                  "DONE 2026-01-01 2026-03-06 task"
                  "foo DONE 2026-01-01 2026-03-06 1.2 task"
                  "TODO 2026-03-06 1. task #foo -- note"))
    (should (equal line (config-todo--serialize-item (config-todo--parse-line line))))))


;;; config-todo--toggle-done

(ert-deftest config-todo-toggle-done-todo-to-done ()
  (with-temp-buffer
    (insert "TODO 2026-03-06 task")
    (config-todo--toggle-done)
    (should (string-match-p "^DONE 2026-03-06 [0-9-]+ task$"
                            (buffer-string)))))

(ert-deftest config-todo-toggle-done-preserves-prefix ()
  (with-temp-buffer
    (insert "foo TODO 2026-03-06 task")
    (config-todo--toggle-done)
    (should (string-match-p "^foo DONE 2026-03-06 [0-9-]+ task$"
                            (buffer-string)))))

(ert-deftest config-todo-toggle-done-done-to-todo ()
  (with-temp-buffer
    (insert "DONE 2026-01-01 2026-03-06 task")
    (config-todo--toggle-done)
    (should (equal "TODO 2026-01-01 task" (buffer-string)))))

(ert-deftest config-todo-toggle-done-done-to-todo-preserves-prefix ()
  (with-temp-buffer
    (insert "foo DONE 2026-01-01 2026-03-06 task")
    (config-todo--toggle-done)
    (should (equal "foo TODO 2026-01-01 task" (buffer-string)))))

(ert-deftest config-todo-toggle-done-done-to-todo-no-second-date ()
  (with-temp-buffer
    (insert "DONE 2026-01-01 task")
    (config-todo--toggle-done)
    (should (equal "TODO 2026-01-01 task" (buffer-string)))))

(ert-deftest config-todo-toggle-done-done-to-todo-no-second-date-with-prefix ()
  (with-temp-buffer
    (insert "foo DONE 2026-01-01 task")
    (config-todo--toggle-done)
    (should (equal "foo TODO 2026-01-01 task" (buffer-string)))))

;;; config-todo--group-prefix-at-point

(ert-deftest config-todo-group-prefix-at-point-present ()
  (with-temp-buffer
    (insert "foo TODO 2026-03-06 task")
    (goto-char (point-min))
    (should (equal "foo" (config-todo--group-prefix-at-point)))))

(ert-deftest config-todo-group-prefix-at-point-hyphen-underscore ()
  (with-temp-buffer
    (insert "my-proj_1 TODO 2026-03-06 task")
    (goto-char (point-min))
    (should (equal "my-proj_1" (config-todo--group-prefix-at-point)))))

(ert-deftest config-todo-group-prefix-at-point-absent ()
  (with-temp-buffer
    (insert "TODO 2026-03-06 task")
    (goto-char (point-min))
    (should-not (config-todo--group-prefix-at-point))))


;;; config-todo--collect-tags

(ert-deftest config-todo-collect-tags ()
  (with-temp-buffer
    (insert "TODO 2026-03-06 #foo #bar @baz task\n")
    (let ((tags (config-todo--collect-tags)))
      (should (member "foo" tags))
      (should (member "bar" tags))
      (should (member "baz" tags)))))

;;; config-todo--collect-prefixes

(ert-deftest config-todo-collect-prefixes-all ()
  (with-temp-buffer
    (insert "foo TODO 2026-03-06 a\nbar DONE 2026-03-06 2026-03-06 b\n")
    (let ((prefixes (config-todo--collect-prefixes)))
      (should (member "foo" prefixes))
      (should (member "bar" prefixes)))))

(ert-deftest config-todo-collect-prefixes-filtered ()
  (with-temp-buffer
    (insert "foo TODO 2026-03-06 a\nbar DONE 2026-03-06 2026-03-06 b\n")
    (let ((prefixes (config-todo--collect-prefixes "TODO")))
      (should (member "foo" prefixes))
      (should-not (member "bar" prefixes)))))

;;; config-todo--prefix-date-on-newline

(ert-deftest config-todo-prefix-date-copies-prefix-from-above ()
  (with-temp-buffer
    (insert "foo TODO 2026-03-06 task\n")
    (goto-char (point-max))
    (setq config-todo--prev-line-marker
          (copy-marker (save-excursion (forward-line -1) (point)) t)
          config-todo--newline-inserted t)
    (config-todo--prefix-date-on-newline)
    (should (string-match-p "foo TODO [0-9-]+ $"
                            (buffer-substring (line-beginning-position)
                                              (line-end-position))))))

(ert-deftest config-todo-prefix-date-no-prefix-from-above ()
  (with-temp-buffer
    (insert "TODO 2026-03-06 task\n")
    (goto-char (point-max))
    (setq config-todo--prev-line-marker
          (copy-marker (save-excursion (forward-line -1) (point)) t)
          config-todo--newline-inserted t)
    (config-todo--prefix-date-on-newline)
    (should (string-match-p "^TODO [0-9-]+ $"
                            (buffer-substring (line-beginning-position)
                                              (line-end-position))))))

(ert-deftest config-todo-prefix-date-open-above-copies-from-below ()
  (with-temp-buffer
    (insert "\nfoo TODO 2026-03-06 task")
    (goto-char (point-min))
    (setq config-todo--prev-line-marker
          (copy-marker (save-excursion (forward-line 1) (point)) t)
          config-todo--newline-inserted t)
    (config-todo--prefix-date-on-newline)
    (should (string-match-p "foo TODO [0-9-]+ $"
                            (buffer-substring (line-beginning-position)
                                              (line-end-position))))))

(ert-deftest config-todo-prefix-date-marker-survives-open-above-insertion ()
  "Marker with insertion type t stays on source line when evil-open-above
inserts a newline at the marker's position."
  (with-temp-buffer
    (insert "foo TODO 2026-03-06 task")
    (goto-char (point-min))
    ;; Set marker on the source line's BOL — exactly what would happen after
    ;; the previous command's remove-dangling hook run.
    (setq config-todo--prev-line-marker (copy-marker (point-min) t)
          config-todo--newline-inserted t)
    ;; Simulate evil-open-above: insert newline at BOL, move point to new line.
    (goto-char (line-beginning-position))
    (insert "\n")
    (forward-line -1)
    ;; Now point is on the empty new line; source is on the line below.
    (config-todo--prefix-date-on-newline)
    (should (string-match-p "foo TODO [0-9-]+ $"
                            (buffer-substring (line-beginning-position)
                                              (line-end-position))))))

(ert-deftest config-todo-prefix-date-open-above-no-bleed ()
  "When origin line has no prefix, don't copy from the adjacent line."
  (with-temp-buffer
    (insert "bar TODO 2026-03-06 task\n\nTODO 2026-03-06 task")
    (goto-char (1+ (length "bar TODO 2026-03-06 task\n")))
    (setq config-todo--prev-line-marker
          (copy-marker (save-excursion (forward-line 1) (point)) t)
          config-todo--newline-inserted t)
    (config-todo--prefix-date-on-newline)
    (should (string-match-p "^TODO [0-9-]+ $"
                            (buffer-substring (line-beginning-position)
                                              (line-end-position))))))

;;; config-todo-tag-word

(ert-deftest config-todo-tag-word-adds-hash ()
  (with-temp-buffer
    (insert "word")
    (goto-char 3)
    (config-todo-tag-word)
    (should (equal "#word" (buffer-string)))))

(ert-deftest config-todo-tag-word-removes-hash-before ()
  (with-temp-buffer
    (insert "#word")
    (goto-char 2) ; right after #
    (config-todo-tag-word)
    (should (equal "word" (buffer-string)))))

(ert-deftest config-todo-tag-word-removes-hash-on ()
  (with-temp-buffer
    (insert "#word")
    (goto-char 1) ; on #
    (config-todo-tag-word)
    (should (equal "word" (buffer-string)))))

;;; config-todo-archive-refile

(ert-deftest config-todo-archive-refile-moves-done-lines ()
  "Refile removes DONE lines from the buffer and appends them to the done file."
  (let* ((done-file (make-temp-file "config-todo-done-"))
         (config-todo-done-file done-file))
    (unwind-protect
        (with-temp-buffer
          (insert "TODO 2026-03-06 keep\nDONE 2026-01-01 2026-03-06 finished\nTODO 2026-03-07 also keep\n")
          (config-todo-archive-refile)
          ;; DONE line removed from the buffer
          (should (equal "TODO 2026-03-06 keep\nTODO 2026-03-07 also keep\n"
                         (buffer-string)))
          ;; DONE line appears in the done file
          (let ((content (with-temp-buffer
                           (insert-file-contents done-file)
                           (buffer-string))))
            (should (string-match-p "DONE 2026-01-01 2026-03-06 finished" content))))
      (delete-file done-file))))

(ert-deftest config-todo-archive-refile-preserves-prefix ()
  "Refile handles DONE lines with grouping prefixes."
  (let* ((done-file (make-temp-file "config-todo-done-"))
         (config-todo-done-file done-file))
    (unwind-protect
        (with-temp-buffer
          (insert "foo DONE 2026-01-01 2026-03-06 task\nTODO 2026-03-06 keep\n")
          (config-todo-archive-refile)
          (should (equal "TODO 2026-03-06 keep\n" (buffer-string)))
          (let ((content (with-temp-buffer
                           (insert-file-contents done-file)
                           (buffer-string))))
            (should (string-match-p "foo DONE 2026-01-01 2026-03-06 task" content))))
      (delete-file done-file))))

(ert-deftest config-todo-archive-refile-multiple-done ()
  "Refile moves all DONE lines and preserves their order."
  (let* ((done-file (make-temp-file "config-todo-done-"))
         (config-todo-done-file done-file))
    (unwind-protect
        (with-temp-buffer
          (insert "DONE 2026-01-01 2026-03-01 first\nTODO 2026-03-06 keep\nDONE 2026-02-01 2026-03-02 second\n")
          (config-todo-archive-refile)
          (should (equal "TODO 2026-03-06 keep\n" (buffer-string)))
          (let ((lines (with-temp-buffer
                         (insert-file-contents done-file)
                         (split-string (string-trim (buffer-string)) "\n"))))
            (should (= 2 (length lines)))
            (should (string-match-p "first" (nth 0 lines)))
            (should (string-match-p "second" (nth 1 lines)))))
      (delete-file done-file))))

(ert-deftest config-todo-archive-refile-via-public-command ()
  "Public command refiles DONE lines."
  (let* ((done-file (make-temp-file "config-todo-done-"))
         (config-todo-done-file done-file))
    (unwind-protect
        (with-temp-buffer
          (insert "TODO 2026-03-06 keep\nDONE 2026-01-01 2026-03-06 finished\n")
          (config-todo-archive-refile)
          (should-not (string-match-p "DONE" (buffer-string)))
          (let ((content (with-temp-buffer
                           (insert-file-contents done-file)
                           (buffer-string))))
            (should (string-match-p "DONE 2026-01-01 2026-03-06 finished" content))))
      (delete-file done-file))))

(ert-deftest config-todo-archive-refile-skips-active-prefix ()
  "DONE lines with a prefix that still has TODO items are kept."
  (let* ((done-file (make-temp-file "config-todo-done-"))
         (config-todo-done-file done-file))
    (unwind-protect
        (with-temp-buffer
          (insert "foo TODO 2026-03-06 task\nfoo DONE 2026-01-01 2026-03-06 old\nDONE 2026-02-01 2026-03-06 unprefixed\n")
          (config-todo-archive-refile)
          ;; foo DONE stays because foo still has a TODO
          (should (string-match-p "foo DONE" (buffer-string)))
          ;; unprefixed DONE is refiled
          (should-not (string-match-p "^DONE" (buffer-string)))
          (let ((content (with-temp-buffer
                           (insert-file-contents done-file)
                           (buffer-string))))
            (should (string-match-p "unprefixed" content))))
      (delete-file done-file))))

(ert-deftest config-todo-archive-refile-archives-prefix-when-no-todos ()
  "DONE lines with a prefix are refiled when no TODO items share that prefix."
  (let* ((done-file (make-temp-file "config-todo-done-"))
         (config-todo-done-file done-file))
    (unwind-protect
        (with-temp-buffer
          (insert "foo DONE 2026-01-01 2026-03-06 old\nbar TODO 2026-03-06 other\n")
          (config-todo-archive-refile)
          ;; foo DONE is refiled (no foo TODO exists)
          (should-not (string-match-p "foo DONE" (buffer-string)))
          (should (string-match-p "bar TODO" (buffer-string))))
      (delete-file done-file))))

;;; config-todo-toggle-group

(ert-deftest config-todo-toggle-group-removes-prefix ()
  (with-temp-buffer
    (insert "foo TODO 2026-03-06 task")
    (goto-char (point-min))
    (cl-letf (((symbol-function 'completing-read) #'ignore))
      (config-todo-toggle-group))
    (should (equal "TODO 2026-03-06 task" (buffer-string)))))

(ert-deftest config-todo-toggle-group-adds-prefix ()
  (with-temp-buffer
    (insert "TODO 2026-03-06 task")
    (goto-char (point-min))
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest _) "bar")))
      (config-todo-toggle-group))
    (should (equal "bar TODO 2026-03-06 task" (buffer-string)))))

(ert-deftest config-todo-toggle-group-empty-input-no-change ()
  (with-temp-buffer
    (insert "TODO 2026-03-06 task")
    (goto-char (point-min))
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest _) "")))
      (config-todo-toggle-group))
    (should (equal "TODO 2026-03-06 task" (buffer-string)))))

(ert-deftest config-todo-toggle-group-ignores-non-todo-line ()
  (with-temp-buffer
    (insert "random text")
    (goto-char (point-min))
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest _) "foo")))
      (config-todo-toggle-group))
    (should (equal "random text" (buffer-string)))))

;;; config-todo--parse-ordering / config-todo--format-ordering

(ert-deftest config-todo-parse-number-single ()
  (should (equal '(1) (config-todo--parse-ordering "1."))))

(ert-deftest config-todo-parse-number-multi ()
  (should (equal '(1 2 1) (config-todo--parse-ordering "1.2.1"))))

(ert-deftest config-todo-format-number-single ()
  (should (equal "1." (config-todo--format-ordering '(1)))))

(ert-deftest config-todo-format-number-multi ()
  (should (equal "1.2.1" (config-todo--format-ordering '(1 2 1)))))

(ert-deftest config-todo-parse-format-roundtrip ()
  (dolist (str '("1." "1.2" "1.2.1" "10.20.30"))
    (should (equal str (config-todo--format-ordering
                        (config-todo--parse-ordering str))))))

;;; config-todo--ordering-at-point

(ert-deftest config-todo-ordering-at-point-present ()
  (with-temp-buffer
    (insert "TODO 2026-03-06 1.2 task")
    (goto-char (point-min))
    (should (equal '(1 2) (config-todo--ordering-at-point)))))

(ert-deftest config-todo-ordering-at-point-single ()
  (with-temp-buffer
    (insert "TODO 2026-03-06 1. task")
    (goto-char (point-min))
    (should (equal '(1) (config-todo--ordering-at-point)))))

(ert-deftest config-todo-ordering-at-point-absent ()
  (with-temp-buffer
    (insert "TODO 2026-03-06 task")
    (goto-char (point-min))
    (should-not (config-todo--ordering-at-point))))

(ert-deftest config-todo-ordering-at-point-with-prefix ()
  (with-temp-buffer
    (insert "foo TODO 2026-03-06 1.2.1 task")
    (goto-char (point-min))
    (should (equal '(1 2 1) (config-todo--ordering-at-point)))))

(ert-deftest config-todo-ordering-at-point-with-done-date ()
  (with-temp-buffer
    (insert "DONE 2026-01-01 2026-03-06 1. task")
    (goto-char (point-min))
    (should (equal '(1) (config-todo--ordering-at-point)))))

(ert-deftest config-todo-ordering-at-point-non-todo ()
  (with-temp-buffer
    (insert "not a todo line")
    (goto-char (point-min))
    (should-not (config-todo--ordering-at-point))))

;;; config-todo-add-subnumber / config-todo-remove-subnumber

(ert-deftest config-todo-add-subnumber-inserts-initial ()
  (with-temp-buffer
    (insert "TODO 2026-03-06 task")
    (goto-char (point-min))
    (config-todo-add-subnumber)
    (should (equal "TODO 2026-03-06 1. task" (buffer-string)))))

(ert-deftest config-todo-add-subnumber-appends-sublevel ()
  "Add subnumber to an item that has a preceding sibling in the group."
  (with-temp-buffer
    (insert "TODO 2026-03-06 1. A\nTODO 2026-03-06 2. B")
    (goto-char (point-max))
    (config-todo-add-subnumber)
    (should (equal "TODO 2026-03-06 1. A\nTODO 2026-03-06 1.1 B" (buffer-string)))))

(ert-deftest config-todo-add-subnumber-no-op-when-first-in-group ()
  "Add subnumber is a no-op on the first item in a group (no valid parent)."
  (with-temp-buffer
    (insert "TODO 2026-03-06 1. task")
    (goto-char (point-min))
    (config-todo-add-subnumber)
    (should (equal "TODO 2026-03-06 1. task" (buffer-string)))))

(ert-deftest config-todo-add-subnumber-with-prefix ()
  (with-temp-buffer
    (insert "foo TODO 2026-03-06 task")
    (goto-char (point-min))
    (config-todo-add-subnumber)
    (should (equal "foo TODO 2026-03-06 1. task" (buffer-string)))))

(ert-deftest config-todo-remove-subnumber-strips-single ()
  (with-temp-buffer
    (insert "TODO 2026-03-06 1. task")
    (goto-char (point-min))
    (config-todo-remove-subnumber)
    (should (equal "TODO 2026-03-06 task" (buffer-string)))))

(ert-deftest config-todo-remove-subnumber-pops-sublevel ()
  "Popping a level on a solo item reduces to depth 1 (groups always start from 1.)."
  (with-temp-buffer
    (insert "TODO 2026-03-06 1.2.1 task")
    (goto-char (point-min))
    (config-todo-remove-subnumber)
    (should (equal "TODO 2026-03-06 1. task" (buffer-string)))))

(ert-deftest config-todo-remove-subnumber-no-op-without-number ()
  (with-temp-buffer
    (insert "TODO 2026-03-06 task")
    (goto-char (point-min))
    (config-todo-remove-subnumber)
    (should (equal "TODO 2026-03-06 task" (buffer-string)))))

(ert-deftest config-todo-remove-subnumber-to-single-level ()
  "Popping from two levels yields 1. (trailing dot), not 1."
  (with-temp-buffer
    (insert "TODO 2026-03-06 1.2 task")
    (goto-char (point-min))
    (config-todo-remove-subnumber)
    (should (equal "TODO 2026-03-06 1. task" (buffer-string)))))

(ert-deftest config-todo-remove-subnumber-in-group-deep ()
  "Popping a level within a valid group moves the item to become a sibling."
  (with-temp-buffer
    (insert "TODO 2026-03-06 1. root\nTODO 2026-03-06 1.1 task A\nTODO 2026-03-06 1.1.1 task B")
    (goto-char (point-max))
    (config-todo-remove-subnumber)
    (should (equal "TODO 2026-03-06 1. root\nTODO 2026-03-06 1.1 task A\nTODO 2026-03-06 1.2 task B"
                   (buffer-string)))))

(ert-deftest config-todo-remove-subnumber-to-top-level-in-group ()
  "Popping to depth 1 within a group makes the item a top-level sibling."
  (with-temp-buffer
    (insert "TODO 2026-03-06 1. root\nTODO 2026-03-06 1.1 task A\nTODO 2026-03-06 1.2 task B")
    (goto-char (point-max))
    (config-todo-remove-subnumber)
    (should (equal "TODO 2026-03-06 1. root\nTODO 2026-03-06 1.1 task A\nTODO 2026-03-06 2. task B"
                   (buffer-string)))))

(ert-deftest config-todo-remove-subnumber-solo-reduces-to-depth-1 ()
  "A solo item at any depth reduces toward 1. on each call; renumber collapses it."
  (with-temp-buffer
    (insert "TODO 2026-03-06 1.2.3 task")
    (goto-char (point-min))
    (config-todo-remove-subnumber)
    (should (equal "TODO 2026-03-06 1. task" (buffer-string)))))

(ert-deftest config-todo-ordering-full-cycle ()
  "none → 1. → none cycle for a single item."
  (with-temp-buffer
    (insert "TODO 2026-03-06 task")
    (goto-char (point-min))
    (config-todo-add-subnumber)
    (should (equal "TODO 2026-03-06 1. task" (buffer-string)))
    (goto-char (point-min))
    (config-todo-remove-subnumber)
    (should (equal "TODO 2026-03-06 task" (buffer-string)))))

(ert-deftest config-todo-add-remove-roundtrip ()
  "Add subnumber then remove returns to original ordering in a two-item group."
  (with-temp-buffer
    (insert "TODO 2026-03-06 1. A\nTODO 2026-03-06 2. B")
    (goto-char (point-max))
    (config-todo-add-subnumber)
    (should (equal "TODO 2026-03-06 1. A\nTODO 2026-03-06 1.1 B" (buffer-string)))
    (goto-char (point-max))
    (config-todo-remove-subnumber)
    (should (equal "TODO 2026-03-06 1. A\nTODO 2026-03-06 2. B" (buffer-string)))))

;;; config-todo--assign-orderings

(ert-deftest config-todo-assign-orderings-empty ()
  "No rows → empty result."
  (should (null (config-todo--assign-orderings nil))))

(ert-deftest config-todo-assign-orderings-no-anchor ()
  "Numbering always starts at 1 regardless of input ordering values."
  (let* ((items (list (config-todo--parse-line "TODO 2026-03-06 99. task A")
                      (config-todo--parse-line "TODO 2026-03-06 88. task B")))
         (result (config-todo--assign-orderings items)))
    (should (equal '(1) (nth 0 result)))
    (should (equal '(2) (nth 1 result)))))

(ert-deftest config-todo-assign-orderings-children-reset ()
  "Going shallower by any amount uses prev prefix and increments at target depth."
  (let* ((items (list (config-todo--parse-line "TODO 2026-03-06 1. A")
                      (config-todo--parse-line "TODO 2026-03-06 1.1 B")
                      (config-todo--parse-line "TODO 2026-03-06 1.1.1 C")
                      (config-todo--parse-line "TODO 2026-03-06 2. D")
                      (config-todo--parse-line "TODO 2026-03-06 2.1 E")))
         (result (config-todo--assign-orderings items)))
    (should (equal '(1)     (nth 0 result)))
    (should (equal '(1 1)   (nth 1 result)))
    (should (equal '(1 1 1) (nth 2 result)))
    (should (equal '(2)     (nth 3 result)))
    (should (equal '(2 1)   (nth 4 result)))))

(ert-deftest config-todo-assign-orderings-skips-unordered ()
  "Items without orderings get nil in the result; ordered items are unaffected."
  (let* ((items (list (config-todo--parse-line "TODO 2026-03-06 1. A")
                      (config-todo--parse-line "TODO 2026-03-06 task B")
                      (config-todo--parse-line "TODO 2026-03-06 2. C")))
         (result (config-todo--assign-orderings items)))
    (should (equal '(1) (nth 0 result)))
    (should (null        (nth 1 result)))
    (should (equal '(2) (nth 2 result)))))

(ert-deftest config-todo-assign-orderings-depth-gt-1-first-item ()
  "Documents accepted behavior: depth > 1 as the first item collapses to depth 1.
Groups must start at depth 1; this documents the constraint, not a desired feature."
  (let* ((items (list (config-todo--parse-line "TODO 2026-03-06 1.1 A")))
         (result (config-todo--assign-orderings items)))
    ;; Depth-2 item with no preceding item produces (1), not (1 1).
    (should (equal '(1) (nth 0 result)))))

;;; config-todo--renumber-region

(ert-deftest config-todo-renumber-region-siblings ()
  "Renumber two siblings so they are sequential from 1."
  (with-temp-buffer
    (insert "TODO 2026-03-06 5. task A\nTODO 2026-03-06 99. task B\n")
    (config-todo--renumber-region (point-min) (point-max))
    (should (equal "TODO 2026-03-06 1. task A\nTODO 2026-03-06 2. task B\n"
                   (buffer-string)))))

(ert-deftest config-todo-renumber-region-always-from-1 ()
  "Renumbering always starts from 1, ignoring any ordering on the line above."
  (with-temp-buffer
    (insert "TODO 2026-03-06 5. anchor\nTODO 2026-03-06 99. task A\nTODO 2026-03-06 99. task B\n")
    ;; Renumber only lines 2 and 3; they start from 1 regardless of the 5. above.
    (let ((start (save-excursion (goto-char (point-min)) (forward-line 1) (point))))
      (config-todo--renumber-region start (point-max)))
    (should (equal "TODO 2026-03-06 5. anchor\nTODO 2026-03-06 1. task A\nTODO 2026-03-06 2. task B\n"
                   (buffer-string)))))

(ert-deftest config-todo-renumber-region-children-preserved ()
  "Parent-child depth relationships are preserved during renumbering."
  (with-temp-buffer
    (insert "TODO 2026-03-06 99. A\nTODO 2026-03-06 99.99 B\nTODO 2026-03-06 99.99 C\nTODO 2026-03-06 99. D\n")
    (config-todo--renumber-region (point-min) (point-max))
    (should (equal "TODO 2026-03-06 1. A\nTODO 2026-03-06 1.1 B\nTODO 2026-03-06 1.2 C\nTODO 2026-03-06 2. D\n"
                   (buffer-string)))))

(ert-deftest config-todo-renumber-region-skips-unordered ()
  "Lines without orderings are left untouched."
  (with-temp-buffer
    (insert "TODO 2026-03-06 1. A\nTODO 2026-03-06 task B\nTODO 2026-03-06 99. C\n")
    (config-todo--renumber-region (point-min) (point-max))
    (should (equal "TODO 2026-03-06 1. A\nTODO 2026-03-06 task B\nTODO 2026-03-06 2. C\n"
                   (buffer-string)))))

;;; config-todo--ordering-group-start

(ert-deftest config-todo-ordering-group-start-single-line ()
  "A single ordered line at point-min is its own group start."
  (with-temp-buffer
    (insert "TODO 2026-03-06 1. task A\n")
    (should (= (config-todo--ordering-group-start (point-min)) (point-min)))))

(ert-deftest config-todo-ordering-group-start-multi-line ()
  "Walking back from the third sibling reaches the first line."
  (with-temp-buffer
    (insert "TODO 2026-03-06 1. A\nTODO 2026-03-06 2. B\nTODO 2026-03-06 3. C\n")
    (let ((line3 (save-excursion (goto-char (point-min)) (forward-line 2) (point))))
      (should (= (config-todo--ordering-group-start line3) (point-min))))))

(ert-deftest config-todo-ordering-group-start-stops-at-prefix-boundary ()
  "A line with a different prefix terminates the backward walk."
  (with-temp-buffer
    ;; Line 1 has prefix "foo"; line 2 has no prefix.  They are separate groups.
    (insert "foo TODO 2026-03-06 1. A\nTODO 2026-03-06 2. B\n")
    (let ((line2 (save-excursion (goto-char (point-min)) (forward-line 1) (point))))
      (should (= (config-todo--ordering-group-start line2) line2)))))

(ert-deftest config-todo-ordering-group-start-stops-at-unordered-line ()
  "An unordered line terminates the backward walk."
  (with-temp-buffer
    ;; Line 1 is unordered; lines 2-3 form a group.
    (insert "TODO 2026-03-06 task X\nTODO 2026-03-06 2. B\nTODO 2026-03-06 3. C\n")
    (let ((line3 (save-excursion (goto-char (point-min)) (forward-line 2) (point))))
      ;; Walking back from line 3: line 2 is ordered+same prefix → move there.
      ;; From line 2: line 1 is unordered → stop.  Result = line 2.
      (let ((line2 (save-excursion (goto-char (point-min)) (forward-line 1) (point))))
        (should (= (config-todo--ordering-group-start line3) line2))))))

;;; config-todo--ordering-group-end

(ert-deftest config-todo-ordering-group-end-single-line ()
  "A single ordered line's group ends at the start of the next line."
  (with-temp-buffer
    (insert "TODO 2026-03-06 1. A\nTODO 2026-03-06 task B\n")
    (let ((line2 (save-excursion (goto-char (point-min)) (forward-line 1) (point))))
      (should (= (config-todo--ordering-group-end (point-min)) line2)))))

(ert-deftest config-todo-ordering-group-end-multi-line ()
  "Walking forward from the first sibling reaches point-max."
  (with-temp-buffer
    (insert "TODO 2026-03-06 1. A\nTODO 2026-03-06 2. B\nTODO 2026-03-06 3. C\n")
    (should (= (config-todo--ordering-group-end (point-min)) (point-max)))))

(ert-deftest config-todo-ordering-group-end-stops-at-prefix-boundary ()
  "A line with a different prefix terminates the forward walk."
  (with-temp-buffer
    (insert "TODO 2026-03-06 1. A\nfoo TODO 2026-03-06 2. B\n")
    (let ((line2 (save-excursion (goto-char (point-min)) (forward-line 1) (point))))
      (should (= (config-todo--ordering-group-end (point-min)) line2)))))

(ert-deftest config-todo-ordering-group-end-stops-at-unordered-line ()
  "An unordered line terminates the forward walk."
  (with-temp-buffer
    (insert "TODO 2026-03-06 1. A\nTODO 2026-03-06 2. B\nTODO 2026-03-06 task C\n")
    ;; Group is lines 1-2; line 3 is unordered.  End = start of line 3.
    (let ((line3 (save-excursion (goto-char (point-min)) (forward-line 2) (point))))
      (should (= (config-todo--ordering-group-end (point-min)) line3)))))

;;; config-todo--renumber-after-deletion

(ert-deftest config-todo-renumber-after-deletion-middle-child ()
  "Deleting a middle child renumbers the remaining child."
  ;; Before: 1. A / 1.1 B / 1.2 C / 2. D   (delete 1.1 B)
  ;; After deletion the buffer is: 1. A / 1.2 C / 2. D
  ;; renumber-after-deletion at "1.2 C" should produce: 1. A / 1.1 C / 2. D
  (with-temp-buffer
    (insert "TODO 2026-03-06 1. A\nTODO 2026-03-06 1.2 C\nTODO 2026-03-06 2. D\n")
    (let ((pos (save-excursion (goto-char (point-min)) (forward-line 1) (point))))
      (config-todo--renumber-after-deletion pos))
    (should (equal "TODO 2026-03-06 1. A\nTODO 2026-03-06 1.1 C\nTODO 2026-03-06 2. D\n"
                   (buffer-string)))))

(ert-deftest config-todo-renumber-after-deletion-first-sibling ()
  "Deleting the first sibling renumbers the group from 1."
  ;; Before: 1. A / 2. B / 3. C   (delete 1. A)
  ;; After deletion: 2. B / 3. C
  ;; renumber-after-deletion at "2. B" (now first in group, no anchor) → 1. B / 2. C
  (with-temp-buffer
    (insert "TODO 2026-03-06 2. B\nTODO 2026-03-06 3. C\n")
    (config-todo--renumber-after-deletion (point-min))
    (should (equal "TODO 2026-03-06 1. B\nTODO 2026-03-06 2. C\n"
                   (buffer-string)))))

(ert-deftest config-todo-renumber-after-deletion-prefix-boundary ()
  "Renumbering stops at a prefix boundary and does not cross into another group."
  ;; Buffer: 1. A / 2. B / foo 3. C   (foo group is separate)
  ;; After deleting the original first sibling, pos is at "2. B".
  ;; group-end stops before "foo 3. C", so only 2. B is renumbered.
  (with-temp-buffer
    (insert "TODO 2026-03-06 2. B\nfoo TODO 2026-03-06 3. C\n")
    (config-todo--renumber-after-deletion (point-min))
    (should (equal "TODO 2026-03-06 1. B\nfoo TODO 2026-03-06 3. C\n"
                   (buffer-string)))))

(ert-deftest config-todo-renumber-after-deletion-no-op-on-unordered ()
  "If pos falls on an unordered line, do nothing."
  (with-temp-buffer
    (insert "TODO 2026-03-06 task A\nTODO 2026-03-06 2. B\n")
    (config-todo--renumber-after-deletion (point-min))
    (should (equal "TODO 2026-03-06 task A\nTODO 2026-03-06 2. B\n"
                   (buffer-string)))))

;;; config-todo--prefix-date-on-newline with ordering

(ert-deftest config-todo-prefix-date-copies-ordering-as-sibling ()
  (with-temp-buffer
    (insert "TODO 2026-03-06 1.2 task\n")
    (setq config-todo--prev-line-marker (copy-marker (point-min) t)
          config-todo--newline-inserted t)
    (goto-char (point-max))
    (config-todo--prefix-date-on-newline)
    (should (string-match-p "^TODO [0-9-]+ 1\\.1 $"
                            (buffer-substring (line-beginning-position)
                                              (line-end-position))))))

(ert-deftest config-todo-prefix-date-no-number-no-sibling ()
  (with-temp-buffer
    (insert "TODO 2026-03-06 task\n")
    (setq config-todo--prev-line-marker (copy-marker (point-min) t)
          config-todo--newline-inserted t)
    (goto-char (point-max))
    (config-todo--prefix-date-on-newline)
    (should (string-match-p "^TODO [0-9-]+ $"
                            (buffer-substring (line-beginning-position)
                                              (line-end-position))))))


;;; config-todo-group-prefix-rx

(ert-deftest config-todo-group-prefix-rx-matches ()
  (should (string-match config-todo-group-prefix-rx "foo TODO rest"))
  (should (equal "foo" (match-string 1 "foo TODO rest")))
  (should (equal "TODO" (match-string 2 "foo TODO rest"))))

(ert-deftest config-todo-group-prefix-rx-hyphens ()
  (should (string-match config-todo-group-prefix-rx "my-proj DONE rest"))
  (should (equal "my-proj" (match-string 1 "my-proj DONE rest"))))

(ert-deftest config-todo-group-prefix-rx-no-prefix ()
  (should-not (string-match config-todo-group-prefix-rx "TODO rest")))

;;; config-todo--collect-separators

(ert-deftest config-todo-collect-separators-basic ()
  "Collect separator labels in file order."
  (with-temp-buffer
    (insert "--- QUEUED ---\nTODO 2026-03-06 a\n--- ADMIN ---\nTODO 2026-03-06 b\n")
    (should (equal '("QUEUED" "ADMIN") (config-todo--collect-separators)))))

(ert-deftest config-todo-collect-separators-empty ()
  "No separators yields nil."
  (with-temp-buffer
    (insert "TODO 2026-03-06 task\n")
    (should-not (config-todo--collect-separators))))

(ert-deftest config-todo-collect-separators-long-dashes ()
  "Separators with extended trailing dashes are recognized."
  (with-temp-buffer
    (insert "--- FOO --------------------------------------------------------\n")
    (should (equal '("FOO") (config-todo--collect-separators)))))

;;; config-todo--format-separator

(ert-deftest config-todo-format-separator-structure ()
  "Formatted separator starts with --- LABEL and ends with dashes."
  (let ((sep (config-todo--format-separator "TEST")))
    (should (string-match-p "^--- TEST -\\{3,\\}$" sep))))

(ert-deftest config-todo-format-separator-roundtrip ()
  "A formatted separator is recognized by the separator regexp."
  (let ((sep (config-todo--format-separator "NEW SECTION")))
    (should (string-match-p config-todo-separator-rx sep))))

;;; config-todo--separator-insert-pos

(ert-deftest config-todo-separator-insert-pos-middle ()
  "Insert position for a middle section is at the start of the next separator."
  (with-temp-buffer
    (insert "--- FIRST ---\nTODO 2026-03-06 a\n--- SECOND ---\nTODO 2026-03-06 b\n")
    (let ((pos (config-todo--separator-insert-pos "FIRST"))
          (second-start (save-excursion
                          (goto-char (point-min))
                          (forward-line 2)
                          (point))))
      (should (= pos second-start)))))

(ert-deftest config-todo-separator-insert-pos-last ()
  "Insert position for the last section is point-max."
  (with-temp-buffer
    (insert "--- FIRST ---\nTODO 2026-03-06 a\n--- LAST ---\nTODO 2026-03-06 b\n")
    (should (= (config-todo--separator-insert-pos "LAST") (point-max)))))

(ert-deftest config-todo-separator-insert-pos-not-found ()
  "Returns nil for a non-existent separator."
  (with-temp-buffer
    (insert "--- FIRST ---\nTODO 2026-03-06 a\n")
    (should-not (config-todo--separator-insert-pos "NOPE"))))

;;; config-todo-add-todo (separator-aware)

(ert-deftest config-todo-add-todo-inserts-under-separator ()
  "New TODO is inserted at the end of the named section."
  (let* ((todo-file (make-temp-file "config-todo-"))
         (config-todo-file todo-file))
    (unwind-protect
        (progn
          (with-current-buffer (find-file-noselect todo-file)
            (erase-buffer)
            (insert "--- QUEUED ---\nTODO 2026-03-06 existing\n--- OTHER ---\nTODO 2026-03-06 other\n")
            (save-buffer))
          (config-todo-add-todo "new task" "" "QUEUED")
          (with-current-buffer (find-file-noselect todo-file)
            (revert-buffer t t)
            (should (string-match-p
                     "existing\nTODO [0-9-]+ new task\n--- OTHER"
                     (buffer-string)))))
      (let ((buf (find-buffer-visiting todo-file)))
        (when buf (kill-buffer buf)))
      (delete-file todo-file))))

(ert-deftest config-todo-add-todo-inserts-under-last-separator ()
  "New TODO appended at end when targeting the last section."
  (let* ((todo-file (make-temp-file "config-todo-"))
         (config-todo-file todo-file))
    (unwind-protect
        (progn
          (with-current-buffer (find-file-noselect todo-file)
            (erase-buffer)
            (insert "--- QUEUED ---\nTODO 2026-03-06 first\n--- LAST ---\nTODO 2026-03-06 existing\n")
            (save-buffer))
          (config-todo-add-todo "new task" "" "LAST")
          (with-current-buffer (find-file-noselect todo-file)
            (revert-buffer t t)
            (should (string-match-p
                     "existing\nTODO [0-9-]+ new task\n"
                     (buffer-string)))))
      (let ((buf (find-buffer-visiting todo-file)))
        (when buf (kill-buffer buf)))
      (delete-file todo-file))))

(ert-deftest config-todo-add-todo-creates-new-separator ()
  "A non-existent separator is created at the end of the file."
  (let* ((todo-file (make-temp-file "config-todo-"))
         (config-todo-file todo-file))
    (unwind-protect
        (progn
          (with-current-buffer (find-file-noselect todo-file)
            (erase-buffer)
            (insert "--- QUEUED ---\nTODO 2026-03-06 existing\n")
            (save-buffer))
          (config-todo-add-todo "new task" "" "BRAND NEW")
          (with-current-buffer (find-file-noselect todo-file)
            (revert-buffer t t)
            (let ((content (buffer-string)))
              (should (string-match-p "--- BRAND NEW -\\{3,\\}" content))
              (should (string-match-p "BRAND NEW.*\nTODO [0-9-]+ new task" content)))))
      (let ((buf (find-buffer-visiting todo-file)))
        (when buf (kill-buffer buf)))
      (delete-file todo-file))))

(ert-deftest config-todo-add-todo-with-prefix-under-separator ()
  "Group prefix is preserved when inserting under a separator."
  (let* ((todo-file (make-temp-file "config-todo-"))
         (config-todo-file todo-file))
    (unwind-protect
        (progn
          (with-current-buffer (find-file-noselect todo-file)
            (erase-buffer)
            (insert "--- TICKETS ---\nfoo TODO 2026-03-06 existing\n")
            (save-buffer))
          (config-todo-add-todo "new task" "bar" "TICKETS")
          (with-current-buffer (find-file-noselect todo-file)
            (revert-buffer t t)
            (should (string-match-p "bar TODO [0-9-]+ new task"
                                    (buffer-string)))))
      (let ((buf (find-buffer-visiting todo-file)))
        (when buf (kill-buffer buf)))
      (delete-file todo-file))))

;;; config-todo--section-fold-bounds

(ert-deftest config-todo-section-fold-bounds-on-separator ()
  "Returns bounds from line after separator to next separator."
  (with-temp-buffer
    (insert "--- QUEUED ---\nTODO 2026-03-06 a\nTODO 2026-03-06 b\n--- OTHER ---\n")
    (goto-char (point-min))
    (let ((bounds (config-todo--section-fold-bounds)))
      (should bounds)
      (should (equal (buffer-substring (car bounds) (cdr bounds))
                     "TODO 2026-03-06 a\nTODO 2026-03-06 b\n")))))

(ert-deftest config-todo-section-fold-bounds-on-content-line ()
  "Returns bounds when point is inside a section, not on the separator."
  (with-temp-buffer
    (insert "--- QUEUED ---\nTODO 2026-03-06 a\nTODO 2026-03-06 b\n--- OTHER ---\n")
    (goto-char (point-min))
    (forward-line 1)
    (let ((bounds (config-todo--section-fold-bounds)))
      (should bounds)
      (should (equal (buffer-substring (car bounds) (cdr bounds))
                     "TODO 2026-03-06 a\nTODO 2026-03-06 b\n")))))

(ert-deftest config-todo-section-fold-bounds-last-section ()
  "Last section extends to point-max."
  (with-temp-buffer
    (insert "--- QUEUED ---\nTODO 2026-03-06 a\n")
    (goto-char (point-min))
    (let ((bounds (config-todo--section-fold-bounds)))
      (should bounds)
      (should (= (cdr bounds) (point-max))))))

(ert-deftest config-todo-section-fold-bounds-empty-section ()
  "Empty section (adjacent separators) returns nil."
  (with-temp-buffer
    (insert "--- QUEUED ---\n--- OTHER ---\n")
    (goto-char (point-min))
    (should-not (config-todo--section-fold-bounds))))

(ert-deftest config-todo-section-fold-bounds-no-separator ()
  "No separator in buffer returns nil."
  (with-temp-buffer
    (insert "TODO 2026-03-06 task\n")
    (goto-char (point-min))
    (should-not (config-todo--section-fold-bounds))))

;;; config-todo--group-fold-bounds

(ert-deftest config-todo-group-fold-bounds-multi-line ()
  "Returns bounds from second line to end of group."
  (with-temp-buffer
    (insert "foo TODO 2026-03-06 a\nfoo TODO 2026-03-06 b\nfoo TODO 2026-03-06 c\n")
    (goto-char (point-min))
    (let ((bounds (config-todo--group-fold-bounds)))
      (should bounds)
      (should (equal (buffer-substring (car bounds) (cdr bounds))
                     "foo TODO 2026-03-06 b\nfoo TODO 2026-03-06 c\n")))))

(ert-deftest config-todo-group-fold-bounds-single-line ()
  "Single-line group returns nil."
  (with-temp-buffer
    (insert "foo TODO 2026-03-06 a\n")
    (goto-char (point-min))
    (should-not (config-todo--group-fold-bounds))))

(ert-deftest config-todo-group-fold-bounds-no-prefix ()
  "Ungrouped line returns nil."
  (with-temp-buffer
    (insert "TODO 2026-03-06 a\nTODO 2026-03-06 b\n")
    (goto-char (point-min))
    (should-not (config-todo--group-fold-bounds))))

(ert-deftest config-todo-group-fold-bounds-stops-at-different-prefix ()
  "Group bounds stop at a line with a different prefix."
  (with-temp-buffer
    (insert "foo TODO 2026-03-06 a\nfoo TODO 2026-03-06 b\nbar TODO 2026-03-06 c\n")
    (goto-char (point-min))
    (let ((bounds (config-todo--group-fold-bounds)))
      (should bounds)
      (should (equal (buffer-substring (car bounds) (cdr bounds))
                     "foo TODO 2026-03-06 b\n")))))

;;; config-todo--make-fold-overlay / config-todo--delete-fold-overlay

(ert-deftest config-todo-make-fold-overlay-hides-region ()
  "Fold overlay sets display to empty string."
  (with-temp-buffer
    (insert "header\nline 1\nline 2\n")
    (let* ((start (save-excursion (goto-char (point-min)) (forward-line 1) (point)))
           (end (point-max))
           (ov (config-todo--make-fold-overlay start end)))
      (should (equal "" (overlay-get ov 'display)))
      (delete-overlay ov)
      (let ((hov (overlay-get ov 'config-todo-header-ov)))
        (when hov (delete-overlay hov))))))

(ert-deftest config-todo-make-fold-overlay-has-header-indicator ()
  "Fold overlay creates a header overlay with after-string."
  (with-temp-buffer
    (insert "header\nline 1\nline 2\n")
    (let* ((start (save-excursion (goto-char (point-min)) (forward-line 1) (point)))
           (end (point-max))
           (ov (config-todo--make-fold-overlay start end))
           (header-ov (overlay-get ov 'config-todo-header-ov)))
      (should header-ov)
      (should (string-match-p "2 lines" (overlay-get header-ov 'after-string)))
      (config-todo--delete-fold-overlay ov))))

(ert-deftest config-todo-make-fold-overlay-singular-line ()
  "Single hidden line shows singular form."
  (with-temp-buffer
    (insert "header\nline 1\n")
    (let* ((start (save-excursion (goto-char (point-min)) (forward-line 1) (point)))
           (end (point-max))
           (ov (config-todo--make-fold-overlay start end))
           (header-ov (overlay-get ov 'config-todo-header-ov)))
      (should (string-match-p "1 line\\]" (overlay-get header-ov 'after-string)))
      (config-todo--delete-fold-overlay ov))))

(ert-deftest config-todo-delete-fold-overlay-cleans-header ()
  "Deleting a fold overlay also deletes its header overlay."
  (with-temp-buffer
    (insert "header\nline 1\nline 2\n")
    (let* ((start (save-excursion (goto-char (point-min)) (forward-line 1) (point)))
           (end (point-max))
           (ov (config-todo--make-fold-overlay start end))
           (header-ov (overlay-get ov 'config-todo-header-ov)))
      (config-todo--delete-fold-overlay ov)
      (should-not (overlay-buffer ov))
      (should-not (overlay-buffer header-ov)))))

;;; config-todo--toggle-fold-region

(ert-deftest config-todo-toggle-fold-region-creates-and-removes ()
  "First toggle creates overlay, second removes it."
  (with-temp-buffer
    (insert "--- QUEUED ---\nTODO 2026-03-06 a\nTODO 2026-03-06 b\n")
    (setq config-todo--fold-overlays nil)
    (let ((bounds (cons (save-excursion (goto-char (point-min)) (forward-line 1) (point))
                        (point-max))))
      (should (config-todo--toggle-fold-region bounds))
      (should (= 1 (length config-todo--fold-overlays)))
      (should (config-todo--toggle-fold-region bounds))
      (should (= 0 (length config-todo--fold-overlays))))))

(ert-deftest config-todo-toggle-fold-region-nil-bounds ()
  "Nil bounds returns nil and creates no overlays."
  (with-temp-buffer
    (setq config-todo--fold-overlays nil)
    (should-not (config-todo--toggle-fold-region nil))
    (should (= 0 (length config-todo--fold-overlays)))))

;;; config-todo-fold-all / config-todo-unfold-all

(ert-deftest config-todo-fold-all-folds-all-sections ()
  "fold-all creates an overlay for each separator section."
  (with-temp-buffer
    (insert "--- A ---\nTODO 2026-03-06 a\n--- B ---\nTODO 2026-03-06 b\n")
    (setq config-todo--fold-overlays nil)
    (config-todo-fold-all)
    (should (= 2 (length config-todo--fold-overlays)))))

(ert-deftest config-todo-fold-all-skips-empty-sections ()
  "fold-all skips sections with no content."
  (with-temp-buffer
    (insert "--- A ---\n--- B ---\nTODO 2026-03-06 b\n")
    (setq config-todo--fold-overlays nil)
    (config-todo-fold-all)
    (should (= 1 (length config-todo--fold-overlays)))))

(ert-deftest config-todo-unfold-all-removes-everything ()
  "unfold-all removes all fold overlays and their headers."
  (with-temp-buffer
    (insert "--- A ---\nTODO 2026-03-06 a\n--- B ---\nTODO 2026-03-06 b\n")
    (setq config-todo--fold-overlays nil)
    (config-todo-fold-all)
    (should (= 2 (length config-todo--fold-overlays)))
    (let ((headers (mapcar (lambda (ov) (overlay-get ov 'config-todo-header-ov))
                           config-todo--fold-overlays)))
      (config-todo-unfold-all)
      (should (= 0 (length config-todo--fold-overlays)))
      (dolist (h headers)
        (should-not (overlay-buffer h))))))

;;; config-todo-dwim

(ert-deftest config-todo-dwim-folds-on-separator ()
  "TAB on separator toggles section fold."
  (with-temp-buffer
    (insert "--- QUEUED ---\nTODO 2026-03-06 a\nTODO 2026-03-06 b\n")
    (setq config-todo--fold-overlays nil)
    (goto-char (point-min))
    (config-todo-dwim)
    (should (= 1 (length config-todo--fold-overlays)))))

(ert-deftest config-todo-dwim-folds-on-group ()
  "TAB on a grouped line toggles group fold."
  (with-temp-buffer
    (insert "--- SEC ---\nfoo TODO 2026-03-06 a\nfoo TODO 2026-03-06 b\nfoo TODO 2026-03-06 c\n")
    (setq config-todo--fold-overlays nil)
    (goto-char (point-min))
    (forward-line 1)
    (config-todo-dwim)
    (should (= 1 (length config-todo--fold-overlays)))
    ;; Only the last two lines are hidden, first line stays visible
    (let* ((ov (car config-todo--fold-overlays))
           (hidden (buffer-substring (overlay-start ov) (overlay-end ov))))
      (should (string-match-p "foo TODO 2026-03-06 b" hidden))
      (should (string-match-p "foo TODO 2026-03-06 c" hidden))
      (should-not (string-match-p "foo TODO 2026-03-06 a" hidden)))))

(ert-deftest config-todo-dwim-unfolds-on-second-call ()
  "TAB twice on same context toggles fold off."
  (with-temp-buffer
    (insert "--- SEC ---\nfoo TODO 2026-03-06 a\nfoo TODO 2026-03-06 b\n")
    (setq config-todo--fold-overlays nil)
    (goto-char (point-min))
    (forward-line 1)
    (config-todo-dwim)
    (should (= 1 (length config-todo--fold-overlays)))
    (config-todo-dwim)
    (should (= 0 (length config-todo--fold-overlays)))))

;;; config-todo--remove-folds-in-region

(ert-deftest config-todo-remove-folds-in-region-removes-overlapping ()
  "Overlays overlapping the region are removed; others are kept."
  (with-temp-buffer
    (insert "--- A ---\nTODO 2026-03-06 a\n--- B ---\nTODO 2026-03-06 b\n")
    (setq config-todo--fold-overlays nil)
    (config-todo-fold-all)
    (should (= 2 (length config-todo--fold-overlays)))
    ;; Remove folds only in section A (lines 1-2)
    (config-todo--remove-folds-in-region (point-min)
                                         (save-excursion (goto-char (point-min))
                                                         (forward-line 2) (point)))
    (should (= 1 (length config-todo--fold-overlays)))))

(ert-deftest config-todo-remove-folds-in-region-no-overlap ()
  "Overlays outside the region are untouched."
  (with-temp-buffer
    (insert "--- A ---\nTODO 2026-03-06 a\n--- B ---\nTODO 2026-03-06 b\n")
    (setq config-todo--fold-overlays nil)
    (config-todo-fold-all)
    (should (= 2 (length config-todo--fold-overlays)))
    ;; Region covering nothing (just the first separator line itself)
    (config-todo--remove-folds-in-region (point-min)
                                         (save-excursion (goto-char (point-min))
                                                         (forward-line 1) (point)))
    (should (= 2 (length config-todo--fold-overlays)))))

;;; Move commands clear affected folds

(ert-deftest config-todo-move-line-down-clears-fold ()
  "Moving a line down removes folds that overlap the affected lines."
  (with-temp-buffer
    (insert "foo TODO 2026-03-06 a\nfoo TODO 2026-03-06 b\nfoo TODO 2026-03-06 c\n")
    (setq config-todo--fold-overlays nil)
    (goto-char (point-min))
    ;; Fold the group (hides lines b and c)
    (config-todo--toggle-fold-region (config-todo--group-fold-bounds))
    (should (= 1 (length config-todo--fold-overlays)))
    ;; Move line a down -- overlaps the fold
    (config-todo-move-line-down)
    (should (= 0 (length config-todo--fold-overlays)))))

(ert-deftest config-todo-move-group-down-clears-fold ()
  "Moving a group down removes folds that overlap the moved region."
  (with-temp-buffer
    (insert "foo TODO 2026-03-06 a\nfoo TODO 2026-03-06 b\nbar TODO 2026-03-06 c\n")
    (setq config-todo--fold-overlays nil)
    (goto-char (point-min))
    (config-todo--toggle-fold-region (config-todo--group-fold-bounds))
    (should (= 1 (length config-todo--fold-overlays)))
    (config-todo-move-group-down)
    (should (= 0 (length config-todo--fold-overlays)))))

(ert-deftest config-todo-move-group-down-preserves-unrelated-fold ()
  "Moving a group preserves folds in unrelated sections."
  (with-temp-buffer
    (insert "--- SEC ---\nfoo TODO 2026-03-06 a\nbar TODO 2026-03-06 b\n--- OTHER ---\nTODO 2026-03-06 c\n")
    (setq config-todo--fold-overlays nil)
    ;; Fold the OTHER section
    (save-excursion
      (goto-char (point-min))
      (forward-line 3)
      (config-todo--toggle-fold-region (config-todo--section-fold-bounds)))
    (should (= 1 (length config-todo--fold-overlays)))
    ;; Move foo group down past bar -- should not touch the OTHER fold
    (goto-char (point-min))
    (forward-line 1)
    (config-todo-move-group-down)
    (should (= 1 (length config-todo--fold-overlays)))))

(provide 'config-todo-tests)
