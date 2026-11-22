;; -*- lexical-binding: t; -*-

;; ERT tests for `config-rust-test'.
;;
;;   emacsclient --eval '
;;   (progn
;;     (load "~/.emacs.d/lisp/rust/config-rust-test-tests.el" nil t)
;;     (ert-run-tests-batch "config-rust-test"))'

(require 'ert)
(require 'config-rust-test)

;;; Fixtures ───────────────────────────────────────────────────────────────────

(defconst config-rust-test-tests--source
  "mod outer {
    pub mod inner {
        #[cfg(test)]
        mod tests {
            #[test]
            fn basic() { assert!(true); }

            #[test]
            fn basic_extended() {}

            #[tokio::test]
            async fn async_case() {}

            #[rstest]
            #[case(1)]
            fn param(#[case] x: u32) {}

            fn helper() {}
        }
    }
}
"
  "Rust source exercising nesting, attribute forms and a non-test fn.")

(defmacro config-rust-test-tests--with-source (search &rest body)
  "Run BODY with point at the start of the first match for SEARCH.
The buffer holds `config-rust-test-tests--source' with a Rust
tree-sitter parser attached."
  (declare (indent 1) (debug (form body)))
  `(with-temp-buffer
     (insert config-rust-test-tests--source)
     (treesit-parser-create 'rust)
     (goto-char (point-min))
     (re-search-forward ,search)
     (goto-char (match-beginning 0))
     ,@body))

(defmacro config-rust-test-tests--with-file (name &rest body)
  "Run BODY in a buffer visiting NAME inside a throwaway crate.
The buffer holds `config-rust-test-tests--source' with a Rust parser
attached, so file-derived and tree-derived paths can be checked
together."
  (declare (indent 1) (debug (form body)))
  `(let ((root (file-name-as-directory (make-temp-file "crate" t))))
     (unwind-protect
         (with-temp-buffer
           (unwind-protect
               (progn
                 (write-region "" nil (expand-file-name "Cargo.toml" root)
                               nil 'silent)
                 (insert config-rust-test-tests--source)
                 (treesit-parser-create 'rust)
                 (setq buffer-file-name (expand-file-name ,name root))
                 (make-directory (file-name-directory buffer-file-name) t)
                 (goto-char (point-min))
                 ,@body)
             ;; Detach before `with-temp-buffer' kills the buffer.  A
             ;; modified buffer visiting a file makes `kill-buffer'
             ;; prompt, and answering no leaks it -- pointing at a
             ;; directory this form is about to delete, so the next
             ;; `compile' anywhere in the session prompts again.
             (setq buffer-file-name nil)
             (set-buffer-modified-p nil)))
       (delete-directory root t))))

;;; Extraction ─────────────────────────────────────────────────────────────────

(ert-deftest config-rust-test/path-includes-every-enclosing-mod ()
  (config-rust-test-tests--with-source "assert!"
                                       (should (equal (config-rust-test--node-path
                                                       (config-rust-test--function-node))
                                                      "outer::inner::tests::basic"))))

(ert-deftest config-rust-test/point-positions-agree ()
  "Body, signature and attribute must all resolve to the same test."
  (dolist (search '("assert!" "fn basic()" "#\\[test\\]"))
    (config-rust-test-tests--with-source search
                                         (should (equal (config-rust-test--node-path
                                                         (config-rust-test--function-node))
                                                        "outer::inner::tests::basic")))))

(ert-deftest config-rust-test/qualified-attribute-recognised ()
  (config-rust-test-tests--with-source "#\\[tokio::test\\]"
                                       (let ((node (config-rust-test--function-node)))
                                         (should (equal (config-rust-test--node-name node) "async_case"))
                                         (should (config-rust-test--test-function-p node)))))

(ert-deftest config-rust-test/stacked-attributes-recognised ()
  "`#[rstest]' sits two attributes above the fn; both directions must work."
  (dolist (search '("#\\[rstest\\]" "#\\[case(1)\\]" "fn param"))
    (config-rust-test-tests--with-source search
                                         (let ((node (config-rust-test--function-node)))
                                           (should (equal (config-rust-test--node-name node) "param"))
                                           (should (config-rust-test--test-function-p node))))))

(ert-deftest config-rust-test/parameter-attribute-does-not-confuse-scan ()
  "`#[case] x: u32' is a descendant, not a sibling, so `param' is unaffected."
  (config-rust-test-tests--with-source "#\\[case\\] x"
                                       (should (equal (config-rust-test--node-name
                                                       (config-rust-test--function-node))
                                                      "param"))))

(ert-deftest config-rust-test/plain-fn-is-not-a-test ()
  (config-rust-test-tests--with-source "fn helper"
                                       (let ((node (config-rust-test--function-node)))
                                         (should (equal (config-rust-test--node-name node) "helper"))
                                         (should-not (config-rust-test--test-function-p node)))))

(ert-deftest config-rust-test/cfg-test-is-not-a-test-attribute ()
  (should-not (string-match-p config-rust-test-attribute-regexp
                              "#[cfg(test)]"))
  (should-not (string-match-p config-rust-test-attribute-regexp
                              "#[should_panic]")))

(ert-deftest config-rust-test/scope-at-point-rejects-non-test ()
  (config-rust-test-tests--with-source "fn helper"
                                       (should-error (config-rust-test--scope-at-point) :type 'user-error)))

(ert-deftest config-rust-test/scope-at-point-shape ()
  (config-rust-test-tests--with-source "assert!"
                                       (let ((scope (config-rust-test--scope-at-point)))
                                         (should (equal (plist-get scope :path) "outer::inner::tests::basic"))
                                         (should (eq (plist-get scope :anchor) 'both)))))

;;; Buffer scope ───────────────────────────────────────────────────────────────

(ert-deftest config-rust-test/buffer-collects-every-test ()
  "Every test, in source order, and `helper' excluded."
  (config-rust-test-tests--with-source "assert!"
                                       (should (equal (mapcar #'config-rust-test--node-path
                                                              (config-rust-test--buffer-test-nodes))
                                                      '("outer::inner::tests::basic"
                                                        "outer::inner::tests::basic_extended"
                                                        "outer::inner::tests::async_case"
                                                        "outer::inner::tests::param")))))

(ert-deftest config-rust-test/buffer-scope-is-point-independent ()
  "Unlike `cargo-mode-test-current-buffer', the result must not track point."
  (let ((scopes
         (mapcar (lambda (search)
                   (config-rust-test-tests--with-source search
                                                        (config-rust-test--scope-buffer)))
                 '("mod outer" "fn helper" "assert!"))))
    (should (equal (car scopes) (nth 1 scopes)))
    (should (equal (car scopes) (nth 2 scopes)))
    (should (eq (plist-get (car scopes) :anchor) 'both))))

(ert-deftest config-rust-test/buffer-scope-errors-when-no-tests ()
  (with-temp-buffer
    (insert "pub fn add(a: u32) -> u32 { a }\n")
    (treesit-parser-create 'rust)
    (should-error (config-rust-test--scope-buffer) :type 'user-error)))

;;; Crate-wide selection ───────────────────────────────────────────────────────

(defun config-rust-test-tests--suites (spec)
  "Build a `rust-suites' hash table from SPEC.
SPEC is ((BINARY-ID KIND BINARY-NAME CWD TEST...) ...), where each
TEST is a name, or (NAME . IGNORED)."
  (let ((suites (make-hash-table :test #'equal)))
    (pcase-dolist (`(,binary-id ,kind ,binary-name ,cwd . ,tests) spec)
      (let ((suite (make-hash-table :test #'equal))
            (cases (make-hash-table :test #'equal)))
        (dolist (test tests)
          (let ((case (make-hash-table :test #'equal)))
            (puthash "ignored" (eq (cdr-safe test) t) case)
            (puthash (if (consp test) (car test) test) case cases)))
        (puthash "kind" kind suite)
        (puthash "binary-name" binary-name suite)
        (puthash "cwd" cwd suite)
        (puthash "testcases" cases suite)
        (puthash binary-id suite suites)))
    (let ((root (make-hash-table :test #'equal)))
      (puthash "rust-suites" suites root)
      root)))

(defconst config-rust-test-tests--workspace "/ws/"
  "Stand-in workspace root; nothing on disk needs to exist.")

(defmacro config-rust-test-tests--with-suites (spec &rest body)
  "Run BODY with the two cargo-invoking functions stubbed from SPEC."
  (declare (indent 1) (debug (form body)))
  `(cl-letf (((symbol-function 'config-rust-test--nextest-list)
              (lambda () (config-rust-test-tests--suites ,spec)))
             ((symbol-function 'config-rust-test--workspace-directory)
              (lambda () config-rust-test-tests--workspace)))
     ,@body))

(ert-deftest config-rust-test/filterset-quoting ()
  "Only \\n \\r \\t \\\\ \\/ \\) \\, and \\u{...} are legal in an equality matcher."
  (should (equal (config-rust-test--quote-filterset "a::b") "a::b"))
  (should (equal (config-rust-test--quote-filterset "krate::bin/tool")
                 "krate::bin\\/tool"))
  (should (equal (config-rust-test--quote-filterset "a,b)c")
                 "a\\,b\\)c")))

(ert-deftest config-rust-test/crate-scopes-are-sorted-and-unambiguous ()
  "A name in one suite shows bare; a name in two carries its binary id."
  (config-rust-test-tests--with-suites
   '(("dupe"        "lib"  "dupe"  "/ws/dupe"  "smoke" "only_in_lib")
     ("dupe::extra" "test" "extra" "/ws/dupe"  "smoke"))
   (let ((scopes (config-rust-test--crate-test-scopes)))
     ;; `:' sorts before `]', so the qualified id comes first.
     (should (equal (mapcar #'car scopes)
                    '("only_in_lib" "smoke  [dupe::extra]" "smoke  [dupe]")))
     ;; Same test name in both; the binary id is what separates them.
     (should (equal (plist-get (cdr (assoc "smoke  [dupe]" scopes)) :binary)
                    "dupe"))
     (should (equal (plist-get (cdr (assoc "smoke  [dupe::extra]" scopes))
                               :binary)
                    "dupe::extra"))
     (should (string-match-p
              (regexp-quote "binary_id(=dupe::extra) and test(=smoke)")
              (config-rust-test-nextest-command
               (cdr (assoc "smoke  [dupe::extra]" scopes))))))))

(ert-deftest config-rust-test/scopes-span-workspace-members ()
  "Candidates come from every member, each carrying its own directory."
  (config-rust-test-tests--with-suites
   '(("alpha" "lib" "alpha" "/ws/alpha" "alpha_one")
     ("beta"  "lib" "beta"  "/ws/beta"  "beta_one"))
   (let ((scopes (config-rust-test--crate-test-scopes)))
     (should (equal (mapcar #'car scopes) '("alpha_one" "beta_one")))
     ;; Every pick runs at the workspace root with --workspace, so the
     ;; feature unification that made it compile is still in force.
     (dolist (name '("alpha_one" "beta_one"))
       (let ((scope (cdr (assoc name scopes))))
         (should (equal (plist-get scope :target) '("--workspace")))
         (should (equal (plist-get scope :directory)
                        (config-rust-test--workspace-directory))))))))

(ert-deftest config-rust-test/ignored-tests-are-offered-and-run ()
  "Listing an ignored test is useless unless the run un-ignores it."
  (config-rust-test-tests--with-suites
   '(("alpha" "lib" "alpha" "/ws/alpha" ("skipped" . t) "plain"))
   (let* ((scopes (config-rust-test--crate-test-scopes))
          (ignored (cdr (assoc "skipped" scopes)))
          (plain (cdr (assoc "plain" scopes))))
     (should (plist-get ignored :ignored))
     (should-not (plist-get plain :ignored))
     (should (string-match-p (regexp-quote "--run-ignored all")
                             (config-rust-test-nextest-command ignored)))
     (should-not (string-match-p (regexp-quote "--run-ignored")
                                 (config-rust-test-nextest-command plain)))
     (should (string-match-p (regexp-quote "--include-ignored")
                             (config-rust-test-cargo-command ignored)))
     (should-not (string-match-p (regexp-quote "--include-ignored")
                                 (config-rust-test-cargo-command plain))))))

(ert-deftest config-rust-test/crate-scopes-error-when-empty ()
  (config-rust-test-tests--with-suites '()
                                       (should-error (config-rust-test--crate-test-scopes) :type 'user-error)))

(defun config-rust-test-tests--complaint (text)
  "Return `config-rust-test--complaint' for TEXT."
  (with-temp-buffer
    (insert text)
    (config-rust-test--complaint)))

(ert-deftest config-rust-test/complaint-prefers-first-error ()
  "The trailing nextest line names no cause; the first `error' does."
  (should (equal (config-rust-test-tests--complaint
                  (concat "   Compiling broken v0.1.0 (/tmp/broken)\n"
                          "error: expected one of `!`, found `is`\n"
                          " --> src/lib.rs:1:18\n"
                          "error: could not compile `broken` (lib)\n"
                          "error: command `cargo test` exited with code 101\n"))
                 "error: expected one of `!`, found `is`"))
  (should (equal (config-rust-test-tests--complaint
                  "error[E0308]: mismatched types\n")
                 "error[E0308]: mismatched types"))
  ;; With no `error' line at all, fall back to whatever there is.
  (should (equal (config-rust-test-tests--complaint "something unexpected\n")
                 "something unexpected")))

;;; File-derived module prefix ─────────────────────────────────────────────────

(ert-deftest config-rust-test/file-module-prefix-by-path ()
  (pcase-dolist (`(,file . ,prefix)
                 '(("src/lib.rs"            . nil)
                   ("src/main.rs"           . nil)
                   ("src/foo.rs"            . "foo")
                   ("src/foo/mod.rs"        . "foo")
                   ("src/foo/bar.rs"        . "foo::bar")
                   ("src/a/b/c.rs"          . "a::b::c")
                   ;; Each of these is its own binary, rooted at the file.
                   ("tests/integration.rs"  . nil)
                   ("benches/bench.rs"      . nil)
                   ("src/bin/tool.rs"       . nil)))
    (config-rust-test-tests--with-file file
                                       (should (equal (config-rust-test--file-module-prefix) prefix)))))

(ert-deftest config-rust-test/paths-are-fully-qualified ()
  "Without the file prefix, `beta.rs' tests would match `alpha.rs' ones."
  (config-rust-test-tests--with-file "src/deep/nested.rs"
                                     (re-search-forward "assert!")
                                     (goto-char (match-beginning 0))
                                     (should (equal (config-rust-test--node-path
                                                     (config-rust-test--function-node))
                                                    "deep::nested::outer::inner::tests::basic")))
  (config-rust-test-tests--with-file "src/lib.rs"
                                     (re-search-forward "assert!")
                                     (goto-char (match-beginning 0))
                                     (should (equal (config-rust-test--node-path
                                                     (config-rust-test--function-node))
                                                    "outer::inner::tests::basic"))))

;;; Target flags ───────────────────────────────────────────────────────────────

(ert-deftest config-rust-test/target-flags-by-path ()
  (pcase-dolist (`(,file . ,flags)
                 '(("tests/integration.rs" . ("--test" "integration"))
                   ("benches/bench.rs"     . ("--bench" "bench"))
                   ("src/bin/tool.rs"      . ("--bin" "tool"))
                   ("src/lib.rs"           . ("--lib"))
                   ("src/main.rs"          . ("--bins"))
                   ("src/foo/bar.rs"       . nil)
                   ("tests/helpers/mod.rs" . nil)))
    (config-rust-test-tests--with-file file
                                       (should (equal (config-rust-test--target-flags) flags)))))

;;; Command builders ───────────────────────────────────────────────────────────

(ert-deftest config-rust-test/nextest-command ()
  (should (equal (config-rust-test-nextest-command
                  '(:path "a::tests::basic" :anchor both :target nil))
                 "cargo nextest run -E 'test(/^a::tests::basic$/)'"))
  (should (equal (config-rust-test-nextest-command
                  '(:path nil :anchor both :target ("--lib")))
                 "cargo nextest run --lib")))

(ert-deftest config-rust-test/nextest-command-alternation ()
  "Several paths become one grouped alternation; a single path stays bare."
  (should (equal (config-rust-test-nextest-command
                  '(:path ("a::one" "a::two") :anchor both
                    :target ("--test" "integration")))
                 (concat "cargo nextest run --test integration "
                         "-E 'test(/^(a::one|a::two)$/)'")))
  (should (equal (config-rust-test-nextest-command
                  '(:path ("only") :anchor both :target nil))
                 "cargo nextest run -E 'test(/^only$/)'")))

(ert-deftest config-rust-test/nextest-anchor-excludes-sibling-module ()
  "A tail-anchored filter would also match `beta::tests::works'."
  (let ((command (config-rust-test-nextest-command
                  '(:path "alpha::tests::works" :anchor both :target nil))))
    (should (string-match-p (regexp-quote "/^alpha::tests::works$/") command))
    (should-not (string-match-p (regexp-quote "(^|::)") command))))

(ert-deftest config-rust-test/cargo-command ()
  (should (equal (config-rust-test-cargo-command
                  '(:path "tests::basic" :anchor both :target nil))
                 "cargo test -- --nocapture 'tests::basic'"))
  (should (equal (config-rust-test-cargo-command
                  '(:path ("a" "b") :anchor both :target ("--lib")))
                 "cargo test --lib -- --nocapture 'a' 'b'"))
  (should (equal (config-rust-test-cargo-command
                  '(:path nil :anchor both :target ("--lib")))
                 "cargo test --lib -- --nocapture")))

(ert-deftest config-rust-test/regexp-quoting ()
  (should (equal (config-rust-test--quote-regexp "a::b") "a::b"))
  (should (equal (config-rust-test--quote-regexp "a.b*c")
                 "a\\.b\\*c")))

(ert-deftest config-rust-test/shell-quoting-escapes-single-quote ()
  (should (equal (config-rust-test--shell-quote "a::b") "'a::b'"))
  (should (equal (config-rust-test--shell-quote "a'b") "'a'\\''b'")))

(provide 'config-rust-test-tests)
