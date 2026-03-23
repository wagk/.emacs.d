;;; config-todo-tests.el --- config-todo test cases  -*- lexical-binding: t; -*-

;; Stub solarized color variables used by config-todo face definitions,
;; so tests can run in batch mode without loading the full theme.
(dolist (var '(sol-red sol-cyan sol-yellow))
  (unless (boundp var) (set var "#000000")))

(require 'cl-lib)
(require 'config-todo)

;;; config-todo--line-keyword

(ert-deftest config-todo-line-keyword-plain ()
  (should (equal "TODO" (config-todo--line-keyword "TODO 2026-03-06 task")))
  (should (equal "DONE" (config-todo--line-keyword "DONE 2026-03-06 task"))))

(ert-deftest config-todo-line-keyword-with-prefix ()
  (should (equal "TODO" (config-todo--line-keyword "foo TODO 2026-03-06 task")))
  (should (equal "DONE" (config-todo--line-keyword "my-project DONE 2026-03-06 task"))))

(ert-deftest config-todo-line-keyword-no-keyword ()
  (should (equal "" (config-todo--line-keyword "")))
  (should (equal "" (config-todo--line-keyword "123 456"))))

;;; config-todo--keyword-rank

(ert-deftest config-todo-keyword-rank-known ()
  (should (< (config-todo--keyword-rank "TODO")
             (config-todo--keyword-rank "DONE"))))

(ert-deftest config-todo-keyword-rank-unknown ()
  (should (= most-positive-fixnum (config-todo--keyword-rank "BOGUS"))))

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
  (should-not (config-todo--normalize-line "TODO 2026-03-06 1.2."))
  (should-not (config-todo--normalize-line "foo TODO 2026-03-06 1.2.1.")))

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

;;; config-todo--sort-todos

(ert-deftest config-todo-sort-groups-by-kind ()
  (with-temp-buffer
    (insert "TODO 2026-03-06 b\nDONE 2026-01-01 2026-03-06 a\n")
    (config-todo--sort-todos)
    ;; Higher rank (DONE=3) sorts before lower rank (TODO=0)
    (should (string-match-p "\\`DONE.*\nTODO.*\n\\'" (buffer-string)))))

(ert-deftest config-todo-sort-preserves-prefix-ordering ()
  (with-temp-buffer
    (insert "bar TODO 2026-03-06 x\nfoo TODO 2026-03-06 y\n")
    (config-todo--sort-todos)
    ;; Descending content: "foo" > "bar"
    (let ((lines (split-string (string-trim (buffer-string)) "\n")))
      (should (string-prefix-p "foo " (nth 0 lines)))
      (should (string-prefix-p "bar " (nth 1 lines))))))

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
    (let ((this-command 'evil-open-below))
      (config-todo--prefix-date-on-newline))
    (should (string-match-p "foo TODO [0-9-]+ $"
                            (buffer-substring (line-beginning-position)
                                              (line-end-position))))))

(ert-deftest config-todo-prefix-date-no-prefix-from-above ()
  (with-temp-buffer
    (insert "TODO 2026-03-06 task\n")
    (goto-char (point-max))
    (let ((this-command 'evil-open-below))
      (config-todo--prefix-date-on-newline))
    (should (string-match-p "^TODO [0-9-]+ $"
                            (buffer-substring (line-beginning-position)
                                              (line-end-position))))))

(ert-deftest config-todo-prefix-date-open-above-copies-from-below ()
  (with-temp-buffer
    (insert "\nfoo TODO 2026-03-06 task")
    (goto-char (point-min))
    (let ((this-command 'evil-open-above))
      (config-todo--prefix-date-on-newline))
    (should (string-match-p "foo TODO [0-9-]+ $"
                            (buffer-substring (line-beginning-position)
                                              (line-end-position))))))

(ert-deftest config-todo-prefix-date-open-above-no-bleed ()
  "When origin line has no prefix, don't copy from the adjacent line."
  (with-temp-buffer
    (insert "bar TODO 2026-03-06 task\n\nTODO 2026-03-06 task")
    (goto-char (1+ (length "bar TODO 2026-03-06 task\n")))
    (let ((this-command 'evil-open-above))
      (config-todo--prefix-date-on-newline))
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

;;; config-todo--parse-number / config-todo--format-number

(ert-deftest config-todo-parse-number-single ()
  (should (equal '(1) (config-todo--parse-number "1."))))

(ert-deftest config-todo-parse-number-multi ()
  (should (equal '(1 2 1) (config-todo--parse-number "1.2.1."))))

(ert-deftest config-todo-format-number-single ()
  (should (equal "1." (config-todo--format-number '(1)))))

(ert-deftest config-todo-format-number-multi ()
  (should (equal "1.2.1." (config-todo--format-number '(1 2 1)))))

(ert-deftest config-todo-parse-format-roundtrip ()
  (dolist (str '("1." "1.2." "1.2.1." "10.20.30."))
    (should (equal str (config-todo--format-number
                        (config-todo--parse-number str))))))

;;; config-todo--number-at-point

(ert-deftest config-todo-number-at-point-present ()
  (with-temp-buffer
    (insert "TODO 2026-03-06 1.2. task")
    (goto-char (point-min))
    (should (equal "1.2." (config-todo--number-at-point)))))

(ert-deftest config-todo-number-at-point-single ()
  (with-temp-buffer
    (insert "TODO 2026-03-06 1. task")
    (goto-char (point-min))
    (should (equal "1." (config-todo--number-at-point)))))

(ert-deftest config-todo-number-at-point-absent ()
  (with-temp-buffer
    (insert "TODO 2026-03-06 task")
    (goto-char (point-min))
    (should-not (config-todo--number-at-point))))

(ert-deftest config-todo-number-at-point-with-prefix ()
  (with-temp-buffer
    (insert "foo TODO 2026-03-06 1.2.1. task")
    (goto-char (point-min))
    (should (equal "1.2.1." (config-todo--number-at-point)))))

(ert-deftest config-todo-number-at-point-with-done-date ()
  (with-temp-buffer
    (insert "DONE 2026-01-01 2026-03-06 1. task")
    (goto-char (point-min))
    (should (equal "1." (config-todo--number-at-point)))))

(ert-deftest config-todo-number-at-point-non-todo ()
  (with-temp-buffer
    (insert "not a todo line")
    (goto-char (point-min))
    (should-not (config-todo--number-at-point))))

;;; config-todo-add-subnumber / config-todo-remove-subnumber

(ert-deftest config-todo-add-subnumber-inserts-initial ()
  (with-temp-buffer
    (insert "TODO 2026-03-06 task")
    (goto-char (point-min))
    (config-todo-add-subnumber)
    (should (equal "TODO 2026-03-06 1. task" (buffer-string)))))

(ert-deftest config-todo-add-subnumber-appends-sublevel ()
  (with-temp-buffer
    (insert "TODO 2026-03-06 1.2. task")
    (goto-char (point-min))
    (config-todo-add-subnumber)
    (should (equal "TODO 2026-03-06 1.2.1. task" (buffer-string)))))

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
    (insert "TODO 2026-03-06 1.2.1. task")
    (goto-char (point-min))
    (config-todo-remove-subnumber)
    (should (equal "TODO 2026-03-06 1.2. task" (buffer-string)))))

(ert-deftest config-todo-remove-subnumber-no-op-without-number ()
  (with-temp-buffer
    (insert "TODO 2026-03-06 task")
    (goto-char (point-min))
    (config-todo-remove-subnumber)
    (should (equal "TODO 2026-03-06 task" (buffer-string)))))

(ert-deftest config-todo-add-remove-roundtrip ()
  (with-temp-buffer
    (insert "TODO 2026-03-06 1.2. task")
    (goto-char (point-min))
    (config-todo-add-subnumber)
    (config-todo-remove-subnumber)
    (should (equal "TODO 2026-03-06 1.2. task" (buffer-string)))))

;;; config-todo--prefix-date-on-newline with numbers

(ert-deftest config-todo-prefix-date-copies-number-as-sibling ()
  (with-temp-buffer
    (insert "TODO 2026-03-06 1.2. task\n")
    (goto-char (point-max))
    (let ((this-command 'evil-open-below))
      (config-todo--prefix-date-on-newline))
    (should (string-match-p "^TODO [0-9-]+ 1\\.3\\. $"
                            (buffer-substring (line-beginning-position)
                                              (line-end-position))))))

(ert-deftest config-todo-prefix-date-no-number-no-sibling ()
  (with-temp-buffer
    (insert "TODO 2026-03-06 task\n")
    (goto-char (point-max))
    (let ((this-command 'evil-open-below))
      (config-todo--prefix-date-on-newline))
    (should (string-match-p "^TODO [0-9-]+ $"
                            (buffer-substring (line-beginning-position)
                                              (line-end-position))))))

;;; config-todo--sort-todos with numbers

(ert-deftest config-todo-sort-numbered-items ()
  (with-temp-buffer
    (insert "TODO 2026-03-06 2. second\nTODO 2026-03-06 1.1. child\nTODO 2026-03-06 1. first\n")
    (config-todo--sort-todos)
    (let ((lines (split-string (string-trim (buffer-string)) "\n")))
      (should (string-match-p "1\\. first" (nth 0 lines)))
      (should (string-match-p "1\\.1\\. child" (nth 1 lines)))
      (should (string-match-p "2\\. second" (nth 2 lines))))))

(ert-deftest config-todo-sort-numbered-before-unnumbered ()
  (with-temp-buffer
    (insert "TODO 2026-03-06 unnumbered\nTODO 2026-03-06 1. numbered\n")
    (config-todo--sort-todos)
    (let ((lines (split-string (string-trim (buffer-string)) "\n")))
      (should (string-match-p "1\\. numbered" (nth 0 lines)))
      (should (string-match-p "unnumbered" (nth 1 lines))))))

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
