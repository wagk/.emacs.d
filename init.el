;;; init.el --- Bootstrap further configurations -*- lexical-binding: nil; -*-

;; Add lisp/ and, recursively, its subdirectories. Subdirectories
;; starting with a non-alphanumeric character, or containing a
;; `.nosearch' file, are skipped. lisp/ itself must be added first so
;; the subdirectories are spliced in right after it.
(add-to-list 'load-path (directory-file-name (locate-user-emacs-file "lisp")))
(let ((default-directory (locate-user-emacs-file "lisp/"))
      ;; Without a fresh list, re-evaluating this in a live session adds
      ;; nothing: lisp/'s inode is already recorded as seen.
      (normal-top-level-add-subdirs-inode-list nil))
  (normal-top-level-add-subdirs-to-load-path))

(require 'config)
