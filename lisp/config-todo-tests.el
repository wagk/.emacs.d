;;; config-todo-tests.el --- config-todo test cases  -*- lexical-binding: t; -*-

(require 'config-todo)

;;; config-todo--line-keyword

(ert-deftest config-todo-line-keyword-plain ()
  (should (equal "TODO" (config-todo--line-keyword "TODO 2026-03-06 task")))
  (should (equal "DONE" (config-todo--line-keyword "DONE 2026-03-06 task")))
  (should (equal "SKIP" (config-todo--line-keyword "SKIP 2026-03-06 task")))
  (should (equal "SIDE" (config-todo--line-keyword "SIDE 2026-03-06 task"))))

(ert-deftest config-todo-line-keyword-with-prefix ()
  (should (equal "TODO" (config-todo--line-keyword "foo TODO 2026-03-06 task")))
  (should (equal "DONE" (config-todo--line-keyword "my-project DONE 2026-03-06 task")))
  (should (equal "SKIP" (config-todo--line-keyword "a_b SKIP 2026-03-06 task"))))

(ert-deftest config-todo-line-keyword-no-keyword ()
  (should (equal "" (config-todo--line-keyword "")))
  (should (equal "" (config-todo--line-keyword "123 456"))))

;;; config-todo--keyword-rank

(ert-deftest config-todo-keyword-rank-known ()
  (should (< (config-todo--keyword-rank "TODO")
             (config-todo--keyword-rank "SIDE")))
  (should (< (config-todo--keyword-rank "SIDE")
             (config-todo--keyword-rank "SKIP")))
  (should (< (config-todo--keyword-rank "SKIP")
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
  (should-not (config-todo--normalize-line "2026-03-06")))

(ert-deftest config-todo-normalize-line-removes-dangling-with-prefix ()
  (should-not (config-todo--normalize-line "foo TODO 2026-03-06"))
  (should-not (config-todo--normalize-line "my-proj DONE 2026-03-06")))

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

(ert-deftest config-todo-toggle-done-skip-to-todo ()
  (with-temp-buffer
    (insert "SKIP 2026-01-01 2026-03-06 task")
    (config-todo--toggle-done)
    (should (equal "TODO 2026-01-01 task" (buffer-string)))))

(ert-deftest config-todo-toggle-done-skip-to-todo-preserves-prefix ()
  (with-temp-buffer
    (insert "foo SKIP 2026-01-01 2026-03-06 task")
    (config-todo--toggle-done)
    (should (equal "foo TODO 2026-01-01 task" (buffer-string)))))

;;; config-todo--toggle-skip

(ert-deftest config-todo-toggle-skip-todo-to-skip ()
  (with-temp-buffer
    (insert "TODO 2026-03-06 task")
    (config-todo--toggle-skip)
    (should (string-match-p "^SKIP 2026-03-06 [0-9-]+ task$"
                            (buffer-string)))))

(ert-deftest config-todo-toggle-skip-preserves-prefix ()
  (with-temp-buffer
    (insert "foo TODO 2026-03-06 task")
    (config-todo--toggle-skip)
    (should (string-match-p "^foo SKIP 2026-03-06 [0-9-]+ task$"
                            (buffer-string)))))

(ert-deftest config-todo-toggle-skip-skip-to-todo ()
  (with-temp-buffer
    (insert "SKIP 2026-01-01 2026-03-06 task")
    (config-todo--toggle-skip)
    (should (equal "TODO 2026-01-01 task" (buffer-string)))))

(ert-deftest config-todo-toggle-skip-skip-to-todo-preserves-prefix ()
  (with-temp-buffer
    (insert "foo SKIP 2026-01-01 2026-03-06 task")
    (config-todo--toggle-skip)
    (should (equal "foo TODO 2026-01-01 task" (buffer-string)))))

(ert-deftest config-todo-toggle-skip-skip-to-todo-no-second-date ()
  (with-temp-buffer
    (insert "SKIP 2026-01-01 task")
    (config-todo--toggle-skip)
    (should (equal "TODO 2026-01-01 task" (buffer-string)))))

(ert-deftest config-todo-toggle-skip-skip-to-todo-no-second-date-with-prefix ()
  (with-temp-buffer
    (insert "foo SKIP 2026-01-01 task")
    (config-todo--toggle-skip)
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
