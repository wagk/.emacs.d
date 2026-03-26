;;; config-todo-tests.el --- config-todo test cases  -*- lexical-binding: t; -*-

;; Stub solarized color variables used by config-todo face definitions,
;; so tests can run in batch mode without loading the full theme.
(dolist (var '(sol-red sol-cyan sol-yellow))
  (unless (boundp var) (set var "#000000")))

(require 'cl-lib)
(require 'config-todo)


;;; config-todo--parse-line / config-todo--serialize-item

(ert-deftest config-todo-parse-line-basic ()
  (let ((it (config-todo--parse-line "TODO 2026-03-06 task")))
    (should (config-todo-item-p it))
    (should-not (config-todo-item-prefix it))
    (should (equal "TODO" (config-todo-item-kind it)))
    (should (equal "2026-03-06" (config-todo-item-date it)))
    (should-not (config-todo-item-done-date it))
    (should-not (config-todo-item-ordering it))
    (should-not (config-todo-item-priority it))
    (should (equal "task" (config-todo-item-item it)))))

(ert-deftest config-todo-parse-line-full ()
  (let ((it (config-todo--parse-line "foo DONE 2026-01-01 2026-03-06 1.2 +++ task #tag -- note")))
    (should (equal "foo" (config-todo-item-prefix it)))
    (should (equal "DONE" (config-todo-item-kind it)))
    (should (equal "2026-01-01" (config-todo-item-date it)))
    (should (equal "2026-03-06" (config-todo-item-done-date it)))
    (should (equal '(1 2) (config-todo-item-ordering it)))
    (should (equal "+++" (config-todo-item-priority it)))
    (should (equal "task #tag -- note" (config-todo-item-item it)))))

(ert-deftest config-todo-parse-line-priority-no-ordering ()
  (let ((it (config-todo--parse-line "TODO 2026-03-06 +++ task")))
    (should-not (config-todo-item-ordering it))
    (should (equal "+++" (config-todo-item-priority it)))
    (should (equal "task" (config-todo-item-item it)))))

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
                  "TODO 2026-03-06 1. +++ task #foo -- note"
                  "TODO 2026-03-06 +++ task"))
    (should (equal line (config-todo--serialize-item (config-todo--parse-line line))))))

;;; config-todo--normalize-line

(ert-deftest config-todo-normalize-line-keeps-content ()
  (should (equal "TODO 2026-03-06 task"
                 (config-todo--normalize-line "TODO 2026-03-06 task")))
  (should (equal "foo TODO 2026-03-06 task"
                 (config-todo--normalize-line "foo TODO 2026-03-06 task"))))

(ert-deftest config-todo-normalize-line-removes-dangling ()
  (should-not (config-todo--normalize-line "TODO 2026-03-06"))
  (should-not (config-todo--normalize-line "DONE 2026-03-06"))
  (should-not (config-todo--normalize-line "DONE 2026-01-01 2026-03-06"))
  (should-not (config-todo--normalize-line "2026-03-06")))

(ert-deftest config-todo-normalize-line-removes-dangling-with-number ()
  (should-not (config-todo--normalize-line "TODO 2026-03-06 1."))
  (should-not (config-todo--normalize-line "TODO 2026-03-06 1.2"))
  (should-not (config-todo--normalize-line "foo TODO 2026-03-06 1.2.1")))

(ert-deftest config-todo-normalize-line-removes-dangling-with-prefix ()
  (should-not (config-todo--normalize-line "foo TODO 2026-03-06"))
  (should-not (config-todo--normalize-line "my-proj DONE 2026-03-06"))
  (should-not (config-todo--normalize-line "foo DONE 2026-01-01 2026-03-06")))

(ert-deftest config-todo-normalize-line-trims ()
  (should (equal "TODO 2026-03-06 task"
                 (config-todo--normalize-line "  TODO 2026-03-06 task  "))))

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


;;; config-todo--remove-dangling-lines

(ert-deftest config-todo-remove-dangling-lines-keeps-content ()
  (with-temp-buffer
    (insert "TODO 2026-03-06 task\n")
    (config-todo--remove-dangling-lines)
    (should (equal "TODO 2026-03-06 task\n" (buffer-string)))))

(ert-deftest config-todo-remove-dangling-lines-removes-empty ()
  (with-temp-buffer
    (insert "TODO 2026-03-06\nTODO 2026-03-06 task\n")
    (config-todo--remove-dangling-lines)
    (should (equal "TODO 2026-03-06 task\n" (buffer-string)))))

(ert-deftest config-todo-remove-dangling-lines-removes-prefixed-dangling ()
  (with-temp-buffer
    (insert "foo TODO 2026-03-06\nfoo TODO 2026-03-06 task\n")
    (config-todo--remove-dangling-lines)
    (should (equal "foo TODO 2026-03-06 task\n" (buffer-string)))))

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
          (copy-marker (save-excursion (forward-line -1) (point)) t))
    (config-todo--prefix-date-on-newline)
    (should (string-match-p "foo TODO [0-9-]+ $"
                            (buffer-substring (line-beginning-position)
                                              (line-end-position))))))

(ert-deftest config-todo-prefix-date-no-prefix-from-above ()
  (with-temp-buffer
    (insert "TODO 2026-03-06 task\n")
    (goto-char (point-max))
    (setq config-todo--prev-line-marker
          (copy-marker (save-excursion (forward-line -1) (point)) t))
    (config-todo--prefix-date-on-newline)
    (should (string-match-p "^TODO [0-9-]+ $"
                            (buffer-substring (line-beginning-position)
                                              (line-end-position))))))

(ert-deftest config-todo-prefix-date-open-above-copies-from-below ()
  (with-temp-buffer
    (insert "\nfoo TODO 2026-03-06 task")
    (goto-char (point-min))
    (setq config-todo--prev-line-marker
          (copy-marker (save-excursion (forward-line 1) (point)) t))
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
    (setq config-todo--prev-line-marker (copy-marker (point-min) t))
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
          (copy-marker (save-excursion (forward-line 1) (point)) t))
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
  (with-temp-buffer
    (insert "TODO 2026-03-06 1.2 task")
    (goto-char (point-min))
    (config-todo-add-subnumber)
    (should (equal "TODO 2026-03-06 1.2.1 task" (buffer-string)))))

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
  (with-temp-buffer
    (insert "TODO 2026-03-06 1.2.1 task")
    (goto-char (point-min))
    (config-todo-remove-subnumber)
    (should (equal "TODO 2026-03-06 1.2 task" (buffer-string)))))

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

(ert-deftest config-todo-remove-subnumber-increments-from-above-deep ()
  "Popping a level uses the line above's element at that depth + 1."
  (with-temp-buffer
    (insert "TODO 2026-03-06 1.2.1 task A\nTODO 2026-03-06 1.2.2 task B")
    (goto-char (point-max))
    (config-todo-remove-subnumber)
    (should (equal "TODO 2026-03-06 1.2.1 task A\nTODO 2026-03-06 1.3 task B"
                   (buffer-string)))))

(ert-deftest config-todo-remove-subnumber-increments-from-above-single ()
  "Popping to depth 1 uses the line above's first element + 1."
  (with-temp-buffer
    (insert "TODO 2026-03-06 1.1 task A\nTODO 2026-03-06 1.2 task B")
    (goto-char (point-max))
    (config-todo-remove-subnumber)
    (should (equal "TODO 2026-03-06 1.1 task A\nTODO 2026-03-06 2. task B"
                   (buffer-string)))))

(ert-deftest config-todo-remove-subnumber-no-above-falls-back ()
  "Without a line above, falls back to plain butlast."
  (with-temp-buffer
    (insert "TODO 2026-03-06 1.2.3 task")
    (goto-char (point-min))
    (config-todo-remove-subnumber)
    (should (equal "TODO 2026-03-06 1.2 task" (buffer-string)))))

(ert-deftest config-todo-ordering-full-cycle ()
  "Full M-l / M-h cycle: none -> 1. -> 1.1 -> 1.1 -> 1. -> none."
  (with-temp-buffer
    (insert "TODO 2026-03-06 task")
    (goto-char (point-min))
    (config-todo-add-subnumber)
    (should (equal "TODO 2026-03-06 1. task" (buffer-string)))
    (goto-char (point-min))
    (config-todo-add-subnumber)
    (should (equal "TODO 2026-03-06 1.1 task" (buffer-string)))
    (goto-char (point-min))
    (config-todo-remove-subnumber)
    (should (equal "TODO 2026-03-06 1. task" (buffer-string)))
    (goto-char (point-min))
    (config-todo-remove-subnumber)
    (should (equal "TODO 2026-03-06 task" (buffer-string)))))

(ert-deftest config-todo-add-remove-roundtrip ()
  (with-temp-buffer
    (insert "TODO 2026-03-06 1.2 task")
    (goto-char (point-min))
    (config-todo-add-subnumber)
    (config-todo-remove-subnumber)
    (should (equal "TODO 2026-03-06 1.2 task" (buffer-string)))))

;;; config-todo--assign-orderings

(ert-deftest config-todo-assign-orderings-empty ()
  "No rows → empty result."
  (should (null (config-todo--assign-orderings nil nil))))

(ert-deftest config-todo-assign-orderings-no-anchor ()
  "Without anchor, numbering starts at 1 regardless of input ordering values."
  (let* ((items (list (config-todo--parse-line "TODO 2026-03-06 99. task A")
                      (config-todo--parse-line "TODO 2026-03-06 88. task B")))
         (result (config-todo--assign-orderings items nil)))
    (should (equal '(1) (nth 0 result)))
    (should (equal '(2) (nth 1 result)))))

(ert-deftest config-todo-assign-orderings-with-anchor ()
  "Anchor (1) means sibling starts at 2."
  (let* ((items (list (config-todo--parse-line "TODO 2026-03-06 99. task A")))
         (result (config-todo--assign-orderings items '(1))))
    (should (equal '(2) (nth 0 result)))))

(ert-deftest config-todo-assign-orderings-children-reset ()
  "Going shallower by any amount uses prev prefix and increments at target depth."
  (let* ((items (list (config-todo--parse-line "TODO 2026-03-06 1. A")
                      (config-todo--parse-line "TODO 2026-03-06 1.1 B")
                      (config-todo--parse-line "TODO 2026-03-06 1.1.1 C")
                      (config-todo--parse-line "TODO 2026-03-06 2. D")
                      (config-todo--parse-line "TODO 2026-03-06 2.1 E")))
         (result (config-todo--assign-orderings items nil)))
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
         (result (config-todo--assign-orderings items nil)))
    (should (equal '(1) (nth 0 result)))
    (should (null        (nth 1 result)))
    (should (equal '(2) (nth 2 result)))))

(ert-deftest config-todo-assign-orderings-anchor-depth-2-same-depth-sibling ()
  "Depth-2 anchor seeds both counters; depth-2 item becomes sibling."
  (let* ((items (list (config-todo--parse-line "TODO 2026-03-06 1.3 A")
                      (config-todo--parse-line "TODO 2026-03-06 1.4 B")))
         (result (config-todo--assign-orderings items '(1 2))))
    (should (equal '(1 3) (nth 0 result)))
    (should (equal '(1 4) (nth 1 result)))))

(ert-deftest config-todo-assign-orderings-anchor-depth-2-shallower-item ()
  "Depth-1 item following a depth-2 anchor increments depth-1 counter."
  (let* ((items (list (config-todo--parse-line "TODO 2026-03-06 2. A")))
         (result (config-todo--assign-orderings items '(1 2))))
    ;; prev=(1 2), D=1 <= 2: prefix=[], increment prev[0]=1 -> 2.
    (should (equal '(2) (nth 0 result)))))

(ert-deftest config-todo-assign-orderings-nil-prev-depth-gt-1 ()
  "Documents accepted behavior: nil prev + depth > 1 violates the constraint.
The deeper branch fires and returns depth-1 (1), not depth-2 (1 1).
Callers must ensure the first item does not exceed depth 1 without an anchor."
  (let* ((items (list (config-todo--parse-line "TODO 2026-03-06 1.1 A")))
         (result (config-todo--assign-orderings items nil)))
    ;; Precondition violation: depth-2 item with no anchor produces (1), not (1 1).
    (should (equal '(1) (nth 0 result)))))

;;; config-todo--renumber-region

(ert-deftest config-todo-renumber-region-siblings ()
  "Renumber two siblings so they are sequential from 1."
  (with-temp-buffer
    (insert "TODO 2026-03-06 5. task A\nTODO 2026-03-06 99. task B\n")
    (config-todo--renumber-region (point-min) (point-max))
    (should (equal "TODO 2026-03-06 1. task A\nTODO 2026-03-06 2. task B\n"
                   (buffer-string)))))

(ert-deftest config-todo-renumber-region-with-anchor ()
  "With anchor above the region, numbering continues from anchor."
  (with-temp-buffer
    (insert "TODO 2026-03-06 1. anchor\nTODO 2026-03-06 99. task A\nTODO 2026-03-06 99. task B\n")
    ;; Renumber only lines 2 and 3 (the region after the anchor line).
    (let ((start (save-excursion (goto-char (point-min)) (forward-line 1) (point))))
      (config-todo--renumber-region start (point-max)))
    (should (equal "TODO 2026-03-06 1. anchor\nTODO 2026-03-06 2. task A\nTODO 2026-03-06 3. task B\n"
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

;;; config-todo--renumber-region with explicit anchor

(ert-deftest config-todo-renumber-region-explicit-nil-anchor ()
  "Passing nil anchor explicitly forces numbering from 1, ignoring the line above."
  (with-temp-buffer
    (insert "TODO 2026-03-06 5. anchor-above\nTODO 2026-03-06 99. task A\nTODO 2026-03-06 99. task B\n")
    (let ((start (save-excursion (goto-char (point-min)) (forward-line 1) (point))))
      ;; Explicit nil: do not use line 1 as anchor even though it exists.
      (config-todo--renumber-region start (point-max) nil))
    (should (equal "TODO 2026-03-06 5. anchor-above\nTODO 2026-03-06 1. task A\nTODO 2026-03-06 2. task B\n"
                   (buffer-string)))))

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
    (setq config-todo--prev-line-marker (copy-marker (point-min) t))
    (goto-char (point-max))
    (config-todo--prefix-date-on-newline)
    (should (string-match-p "^TODO [0-9-]+ 1\\.3 $"
                            (buffer-substring (line-beginning-position)
                                              (line-end-position))))))

(ert-deftest config-todo-prefix-date-no-number-no-sibling ()
  (with-temp-buffer
    (insert "TODO 2026-03-06 task\n")
    (setq config-todo--prev-line-marker (copy-marker (point-min) t))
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

(provide 'config-todo-tests)
