;; -*- lexical-binding: t; -*-

;; Run Rust tests straight from the buffer.
;;
;; `cargo-mode' and `cargo.el' both ship a "current test" command, but
;; both locate the test by regexp: a single backward search for `mod'
;; (so only one nesting level, and a sibling `mod' above point wins) and
;; no exact matching (so `foo' also runs `foo_extended').  Here the test
;; is located through tree-sitter instead.
;;
;; Limitations:
;;   - `cargo nextest' cannot run doctests.
;;   - The `cargo test' builder matches by substring; see its docstring.
;;
;; TODO: a completing-read scope, to pick tests rather than infer them.
;; `config-rust-test--buffer-test-nodes' already yields exactly the
;; candidate list, and `:path' already takes a list, so this is a third
;; scope constructor plus a `--completing-read' call -- see
;; `--compile-command-completing-read' in config-project.el for the
;; house pattern.  Worth deciding first whether the candidates come from
;; the buffer or the whole crate (`cargo nextest list' can enumerate the
;; latter, at the cost of a subprocess).

(require 'cl-lib)
(require 'compile)
(require 'subr-x)
(require 'treesit nil t)

(declare-function cargo-mode--current-test-fullname "cargo-mode")

;;; Customization ──────────────────────────────────────────────────────────────

(defgroup config-rust-test nil
  "Run Rust tests from the buffer."
  :group 'tools
  :prefix "config-rust-test-")

(defcustom config-rust-test-command-function
  #'config-rust-test-nextest-command
  "Function building the shell command from a scope plist.
Called with one argument, the plist described in
`config-rust-test--scope-at-point', and must return a string.
`config-rust-test-cargo-command' is the plain-cargo alternative."
  :type 'function
  :group 'config-rust-test)

(defcustom config-rust-test-attribute-regexp
  (rx "#[" (* space)
      ;; Optional path qualifiers, e.g. the `tokio::' of `#[tokio::test]'.
      (* (: (+ (any alnum "_")) (* space) "::" (* space)))
      (or "test" "rstest" "test_case" "proptest" "quickcheck")
      symbol-end)
  "Regexp marking an attribute as a test attribute.
Matched against the source text of each `attribute_item' preceding
a function.  Deliberately does not match `#[cfg(test)]', which
marks a module rather than a test."
  :type 'regexp
  :group 'config-rust-test)

;;; Tree-sitter extraction ─────────────────────────────────────────────────────

(defun config-rust-test--treesit-ready-p ()
  "Non-nil when this buffer has a Rust tree-sitter parser.
Gates on the parser rather than on `major-mode' so that `rust-mode'
and `rust-ts-mode' are both covered."
  (and (featurep 'treesit)
       (treesit-language-available-p 'rust)
       (treesit-parser-list nil 'rust)))

(defun config-rust-test--function-node ()
  "Return the `function_item' node at or just after point, or nil."
  (let* ((node (treesit-node-at (point)))
         (enclosing (treesit-parent-until
                     node
                     (lambda (n)
                       (equal (treesit-node-type n) "function_item"))
                     t)))
    (or enclosing
        ;; Attributes are preceding *siblings* of the function, not
        ;; ancestors, so point parked on `#[test]' has no enclosing
        ;; `function_item'.  Walk forward past any further attributes.
        (let ((node (treesit-parent-until
                     node
                     (lambda (n)
                       (equal (treesit-node-type n) "attribute_item"))
                     t)))
          (while (and node
                      (not (equal (treesit-node-type node) "function_item")))
            (setq node (treesit-node-next-sibling node t)))
          node))))

(defun config-rust-test--test-function-p (node)
  "Non-nil when the `function_item' NODE carries a test attribute."
  (let ((sibling (treesit-node-prev-sibling node t))
        (found nil))
    (while (and sibling
                (equal (treesit-node-type sibling) "attribute_item"))
      (when (string-match-p config-rust-test-attribute-regexp
                            (treesit-node-text sibling t))
        (setq found t))
      (setq sibling (treesit-node-prev-sibling sibling t)))
    found))

(defun config-rust-test--node-name (node)
  "Return the text of NODE's `name' field, or nil."
  (when-let* ((name (treesit-node-child-by-field-name node "name")))
    (treesit-node-text name t)))

(defun config-rust-test--node-path (node)
  "Return the fully-qualified test path of NODE.
The enclosing `mod_item's give the in-file part; the file name gives
the prefix Rust implies but does not spell out."
  (let ((parts (list (config-rust-test--node-name node)))
        (parent (treesit-node-parent node)))
    (while parent
      (when (equal (treesit-node-type parent) "mod_item")
        (push (config-rust-test--node-name parent) parts))
      (setq parent (treesit-node-parent parent)))
    (string-join
     (delq nil (cons (config-rust-test--file-module-prefix) parts))
     "::")))

(defun config-rust-test--buffer-test-nodes ()
  "Return every test `function_item' in the buffer, in source order.
Walks explicitly rather than through `treesit-search-subtree', which
is a search that happens to traverse, and which caps out at a depth
of 1000.  Named children suffice: `function_item' is always named."
  (let ((nodes nil))
    (cl-labels ((walk (node)
                  (when (and (equal (treesit-node-type node) "function_item")
                             (config-rust-test--test-function-p node))
                    (push node nodes))
                  (mapc #'walk (treesit-node-children node t))))
      (walk (treesit-buffer-root-node 'rust)))
    (nreverse nodes)))

;;; Cargo target ───────────────────────────────────────────────────────────────

(defun config-rust-test--crate-directory ()
  "Return the directory of the nearest enclosing Cargo.toml.
Not `rust-buffer-project', which resolves to the *workspace* root
and so would not scope the run to this crate."
  (let ((start (or buffer-file-name default-directory)))
    (or (locate-dominating-file start "Cargo.toml")
        (user-error "No Cargo.toml above %s" start))))

(defun config-rust-test--relative-file ()
  "Return the buffer's path relative to the crate directory, or nil."
  (when-let* ((file buffer-file-name)
              (root (ignore-errors (config-rust-test--crate-directory))))
    (file-relative-name file root)))

(defun config-rust-test--file-module-prefix ()
  "Return the module path this file contributes, or nil for a crate root.
`src/a/b.rs' is reached as `a::b', so its tests are named
`a::b::...' even though nothing in the file says so.  Omitting this
is not harmless: two files that each hold a `mod tests' with a
same-named test collide, and the wrong one runs too.

Guesses, and `#[path = \"...\"]' or a non-standard layout will make it
guess wrong -- but wrong here means a filter that matches nothing,
and nextest exits 4 with `error: no tests to run' rather than
passing quietly."
  (when-let* ((rel (config-rust-test--relative-file)))
    (unless (string-match-p (rx bos (or "tests/" "benches/" "src/bin/")) rel)
      (when-let* ((body (and (string-prefix-p "src/" rel)
                             (substring rel (length "src/"))))
                  (parts (split-string (file-name-sans-extension body) "/")))
        ;; lib.rs and main.rs are the crate root; mod.rs names its directory.
        (when (member (car (last parts)) '("lib" "main" "mod"))
          (setq parts (butlast parts)))
        (when parts
          (string-join parts "::"))))))

(defun config-rust-test--target-flags ()
  "Return cargo target-selection flags for the current buffer, or nil.
Nil is the safe answer: cargo then searches every target."
  (when-let* ((file buffer-file-name)
              (root (ignore-errors (config-rust-test--crate-directory)))
              (rel (file-relative-name file root)))
    (let ((stem (file-name-base rel)))
      (cond
       ((string-match-p (rx bos "tests/" (+ (not (any "/"))) ".rs" eos) rel)
        (list "--test" stem))
       ((string-match-p (rx bos "benches/" (+ (not (any "/"))) ".rs" eos) rel)
        (list "--bench" stem))
       ((string-match-p (rx bos "src/bin/" (+ (not (any "/"))) ".rs" eos) rel)
        (list "--bin" stem))
       ((equal rel "src/lib.rs")  (list "--lib"))
       ((equal rel "src/main.rs") (list "--bins"))))))

;;; Scopes ─────────────────────────────────────────────────────────────────────
;;
;; A scope plist is the seam every other part of this file talks
;; through, so a new scope (a module, a workspace) only needs its own
;; constructor:
;;
;;   :path    a test path, a list of them, or nil to mean the whole target
;;   :anchor  `both'      - exactly these tests
;;            `substring' - untrusted path; match loosely
;;   :target  cargo target flags, or nil

(defun config-rust-test--scope-at-point ()
  "Return the scope plist for the test at point."
  (if (not (config-rust-test--treesit-ready-p))
      (config-rust-test--scope-at-point-fallback)
    (let ((node (config-rust-test--function-node)))
      (unless node
        (user-error "No Rust function at point"))
      (unless (config-rust-test--test-function-p node)
        (user-error "`%s' is not a test function"
                    (or (config-rust-test--node-name node) "?")))
      (list :path (config-rust-test--node-path node)
            :anchor 'both
            :target (config-rust-test--target-flags)))))

(defun config-rust-test--scope-at-point-fallback ()
  "Return a scope plist derived by `cargo-mode's regexp search.
Used only when no Rust tree-sitter parser is available.  The
resulting path cannot be trusted to be complete, hence `substring'."
  (unless (require 'cargo-mode nil t)
    (user-error "No Rust tree-sitter parser, and `cargo-mode' is unavailable"))
  (list :path (cargo-mode--current-test-fullname)
        :anchor 'substring
        :target (config-rust-test--target-flags)))

(defun config-rust-test--scope-buffer ()
  "Return the scope plist for every test in the current buffer.
Enumerates the tests rather than filtering on the enclosing test
`mod's.  Measured on a crate whose `alpha.rs' and `beta.rs' each hold
a `mod tests': filtering on the module ran 4 of the crate's tests
where 2 were wanted, and a file whose tests sit in no `mod' at all
degenerates to running everything.  Enumerating is also what a
completing-read over the buffer's tests would need."
  (unless (config-rust-test--treesit-ready-p)
    (user-error "Needs the Rust tree-sitter grammar; run %s"
                "M-x treesit-install-language-grammar"))
  (let ((paths (mapcar #'config-rust-test--node-path
                       (config-rust-test--buffer-test-nodes))))
    (unless paths
      (user-error "No tests in %s" (buffer-name)))
    (list :path paths
          :anchor 'both
          :target (config-rust-test--target-flags))))

;;; Command builders ───────────────────────────────────────────────────────────

(defun config-rust-test--quote-regexp (string)
  "Escape STRING for literal use inside a Rust `regex' pattern."
  (replace-regexp-in-string "[][(){}.*+?^$|\\/]" "\\\\\\&" string))

(defun config-rust-test--shell-quote (string)
  "Single-quote STRING for the shell.
Not `shell-quote-argument', which backslash-escapes every `:' and
turns the filterset into an unreadable smear in the compilation
buffer."
  (concat "'" (replace-regexp-in-string "'" "'\\''" string nil t) "'"))

(defun config-rust-test--alternation (paths)
  "Return PATHS as a Rust `regex' alternation, grouped only when needed."
  (let ((quoted (mapconcat #'config-rust-test--quote-regexp paths "|")))
    (if (cdr paths) (format "(%s)" quoted) quoted)))

(defun config-rust-test-nextest-command (scope)
  "Build a `cargo nextest run' command for SCOPE.
Fully anchored, because SCOPE's paths are fully qualified.  Anchoring
only the tail would let a same-named test in a sibling module through:
`tests::works' matches both `alpha::tests::works' and
`beta::tests::works', and `mod tests { fn works() }' is a common
enough shape for that to happen in ordinary crates."
  (let* ((paths (ensure-list (plist-get scope :path)))
         (filter
          (pcase (plist-get scope :anchor)
            ((guard (null paths)) nil)
            ('substring (format "test(/%s/)"
                                (config-rust-test--alternation paths)))
            (_ (format "test(/^%s$/)"
                       (config-rust-test--alternation paths))))))
    (string-join
     (append '("cargo" "nextest" "run")
             (plist-get scope :target)
             (when filter (list "-E" (config-rust-test--shell-quote filter))))
     " ")))

(defun config-rust-test-cargo-command (scope)
  "Build a `cargo test' command for SCOPE.
Less precise than `config-rust-test-nextest-command': libtest matches
by substring, so running `foo' also runs `foo_extended'.  `--exact'
is not used because it applies to every filter at once, which would
break the `substring' anchor the non-treesit fallback relies on.
Runs doctests, which nextest cannot.

Filters go after `--': libtest accepts several, but cargo rejects a
second one given before the separator."
  (string-join
   (append '("cargo" "test")
           (plist-get scope :target)
           '("--" "--nocapture")
           (mapcar #'config-rust-test--shell-quote
                   (ensure-list (plist-get scope :path))))
   " "))

;;; Runner ─────────────────────────────────────────────────────────────────────

(defun config-rust-test--run (scope)
  "Compile the command built for SCOPE, from the crate directory.
Pushes onto `compile-history' so `:pcc' and `:pcb' keep working."
  (let ((default-directory (config-rust-test--crate-directory))
        (command (funcall config-rust-test-command-function scope)))
    (add-to-history 'compile-history command)
    (compile command)))

(defun config-rust-test-at-point ()
  "Run the Rust test the cursor is in or over.
Point may sit inside the body, on the signature, or on the test's
own attribute."
  (interactive)
  (config-rust-test--run (config-rust-test--scope-at-point)))

(defun config-rust-test-buffer ()
  "Run every test in the current buffer, and nothing else.
Unlike `cargo-mode-test-current-buffer', which resolves whichever
`mod' happens to precede point, this enumerates the buffer's tests."
  (interactive)
  (config-rust-test--run (config-rust-test--scope-buffer)))

(with-eval-after-load 'evil
  (evil-ex-define-cmd "ptb" #'config-rust-test-buffer)
  (evil-ex-define-cmd "ptt" #'config-rust-test-at-point))

(provide 'config-rust-test)
