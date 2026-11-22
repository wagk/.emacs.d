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
;;   - `config-rust-test-select' enumerates through nextest even when
;;     the runner is set to plain cargo, so it cannot offer doctests.

(require 'cl-lib)
(require 'compile)
(require 'subr-x)
(require 'treesit nil t)

(declare-function cargo-mode--current-test-fullname "cargo-mode")
(declare-function --completing-read "config-helpers")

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

(defcustom config-rust-test-list-extra-arguments nil
  "Extra arguments for the `cargo nextest list' behind the test picker.
`--all-features' belongs here if this workspace hides tests behind
non-default features: without it they are never compiled, so cargo
cannot list them and the picker cannot offer them.  It is not the
default because enabling every feature at once fails to build in
workspaces with mutually exclusive ones."
  :type '(repeat string)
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

(defun config-rust-test--same-host (path)
  "Return PATH on the host `default-directory' names.
cargo reports paths as the machine it ran on sees them, which under
TRAMP is not this machine."
  (and path (concat (file-remote-p default-directory) path)))

(defun config-rust-test--workspace-directory ()
  "Return the workspace root, or the crate directory if cargo cannot say.
`config-rust-test--crate-directory' deliberately stops at the nearest
Cargo.toml, which is right for running one crate's tests and wrong for
offering a choice: in a workspace it hides every sibling crate."
  (let ((default-directory (config-rust-test--crate-directory)))
    (with-temp-buffer
      (if (and (eq 0 (process-file "cargo" nil (list t nil) nil
                                   "locate-project" "--workspace"
                                   "--message-format" "plain"))
               (> (buffer-size) 0))
          (config-rust-test--same-host
           (file-name-directory (string-trim (buffer-string))))
        default-directory))))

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
;;   :path      a test path, a list of them, or nil for the whole target
;;   :anchor    `both'      - exactly these tests
;;              `substring' - untrusted path; match loosely
;;   :target    cargo target flags, or nil
;;   :directory where to run; defaults to the crate holding the buffer
;;   :ignored   non-nil to also run tests marked `#[ignore]'
;;   :binary    a nextest binary id, when the suite is known exactly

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

;;; Workspace-wide selection ──────────────────────────────────────────────────
;;
;; Candidates come from cargo rather than tree-sitter.  `cargo nextest
;; list' reports the name cargo will actually match on, so this scope
;; needs none of the file-name guessing `--file-module-prefix' does, and
;; it reaches tests in files that are not open.  The cost is a build --
;; but it is the same build running the test needs, paid before the
;; prompt instead of after it.

(defun config-rust-test--complaint ()
  "Return the most informative line of the current buffer's diagnostics.
The first `error' line is the compiler's own complaint.  The last is
usually just nextest reporting that cargo exited nonzero, which says
nothing about the cause."
  (goto-char (point-min))
  (string-trim
   (if (re-search-forward (rx bol "error" (? "[" (+ (not (any "]"))) "]") ":")
                          nil t)
       (buffer-substring (line-beginning-position) (line-end-position))
     (buffer-string))))

(defun config-rust-test--nextest-list ()
  "Return `cargo nextest list' output for the crate, parsed from JSON.
Discards stderr on the happy path and re-runs to collect it on
failure, rather than capturing it to a temp file: `process-file'
resolves a stderr file through the remote handler while
`make-temp-file' is local, so under TRAMP the subprocess would write
to the remote host and leave the local file empty.  The retry is
cheap -- cargo has the failed build cached and re-reports it."
  (let* ((default-directory (config-rust-test--workspace-directory))
         (arguments (append '("nextest" "list"
                              ;; Every crate, not just the one the buffer
                              ;; is in, and ignored tests too -- they are
                              ;; still a legitimate thing to pick.
                              "--workspace" "--run-ignored" "all")
                            config-rust-test-list-extra-arguments)))
    (with-temp-buffer
      (let ((status (apply #'process-file "cargo" nil (list t nil) nil
                           (append arguments '("--message-format" "json")))))
        (unless (eq status 0)
          (erase-buffer)
          (apply #'process-file "cargo" nil t nil arguments)
          (user-error "cargo nextest list failed (%s): %s"
                      status (config-rust-test--complaint)))
        (goto-char (point-min))
        (condition-case nil
            (json-parse-buffer :object-type 'hash-table)
          (json-parse-error
           (user-error "cargo nextest list returned unparseable output: %s"
                       (truncate-string-to-width
                        (string-trim (buffer-string)) 200 nil nil t))))))))

(defun config-rust-test--quote-filterset (string)
  "Escape STRING for a nextest filterset equality matcher.
Per `cargo nextest help filterset', those accept only the escapes
\\n \\r \\t \\\\ \\/ \\) \\, and \\u{...}."
  (replace-regexp-in-string "[\\/,)]" "\\\\\\&" string))

(defun config-rust-test--crate-test-scopes ()
  "Return an alist of (DISPLAY . SCOPE) covering every test in the workspace.
Two suites may hold the same test name -- a lib and an integration
test both defining `smoke' -- so DISPLAY carries the binary id when,
and only when, the name alone is ambiguous."
  (let ((directory (config-rust-test--workspace-directory))
        (suites (gethash "rust-suites" (config-rust-test--nextest-list)))
        (counts (make-hash-table :test #'equal))
        (found nil))
    (maphash
     (lambda (binary-id suite)
       (maphash (lambda (test case)
                  (puthash test (1+ (gethash test counts 0)) counts)
                  (push (list test binary-id (eq t (gethash "ignored" case)))
                        found))
                (gethash "testcases" suite)))
     suites)
    (unless found
      (user-error "No tests in this workspace"))
    (sort
     (mapcar
      (pcase-lambda (`(,test ,binary-id ,ignored))
        (cons (if (> (gethash test counts) 1)
                  (format "%s  [%s]" test binary-id)
                test)
              ;; Run at the workspace root with --workspace, matching how
              ;; the listing was built.  Narrowing to the one package
              ;; instead would drop the feature unification that made the
              ;; test compile: gem-eat's `server' lib needs its own
              ;; `fixtures' feature, which only a sibling crate turns on.
              (list :path test :anchor 'both :binary binary-id
                    :target '("--workspace")
                    :directory directory :ignored ignored)))
      found)
     :key #'car :lessp #'string<)))

(defun config-rust-test--scope-completing-read ()
  "Return the scope plist for a test picked from the whole crate."
  (require 'config-helpers)
  (message "Listing tests in %s..." (config-rust-test--workspace-directory))
  (let* ((scopes (config-rust-test--crate-test-scopes))
         (candidates (mapcar #'car scopes))
         ;; Offer the test at point, but only once it is known to be a
         ;; real candidate -- a default cargo would not match is worse
         ;; than no default.
         (here (car (member (ignore-errors
                              (plist-get (config-rust-test--scope-at-point)
                                         :path))
                            candidates)))
         ;; Wrapping the candidates in a table suppresses the
         ;; single-candidate shortcut in `--completing-read', which
         ;; tests `seqp' and so never fires for a function table.  That
         ;; is wanted here: seeing which test is about to run beats
         ;; silently running the only one.
         (choice (--completing-read
                  "Run test: "
                  (completion-table-with-metadata
                   candidates '((category . config-rust-test)))
                  :require-match t
                  :default-value here)))
    (or (cdr (assoc choice scopes))
        (user-error "Unknown test: %s" choice))))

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
         (binary (plist-get scope :binary))
         (filter
          (pcase (plist-get scope :anchor)
            ((guard (null paths)) nil)
            ;; A known binary id makes regexes unnecessary: nextest can
            ;; match both the suite and the name exactly.
            ((guard binary)
             (format "binary_id(=%s) and test(=%s)"
                     (config-rust-test--quote-filterset binary)
                     (config-rust-test--quote-filterset (car paths))))
            ('substring (format "test(/%s/)"
                                (config-rust-test--alternation paths)))
            (_ (format "test(/^%s$/)"
                       (config-rust-test--alternation paths))))))
    (string-join
     (append '("cargo" "nextest" "run")
             (plist-get scope :target)
             ;; Without this an `#[ignore]'d pick is filtered in, then
             ;; skipped, and nextest reports running nothing.
             (when (plist-get scope :ignored) '("--run-ignored" "all"))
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
           ;; libtest spells this differently from nextest.
           (when (plist-get scope :ignored) '("--include-ignored"))
           (mapcar #'config-rust-test--shell-quote
                   (ensure-list (plist-get scope :path))))
   " "))

;;; Runner ─────────────────────────────────────────────────────────────────────

(defun config-rust-test--run (scope)
  "Compile the command built for SCOPE, from the crate directory.
Pushes onto `compile-history' so `:pcc' and `:pcb' keep working."
  (let ((default-directory (or (project-root (project-current))
                               (plist-get scope :directory)
                               (config-rust-test--crate-directory)))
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

(defun config-rust-test-select ()
  "Run a test picked from every test in the workspace.
Candidates come from `cargo nextest list', so they cover files that
are not open and carry the name cargo matches on rather than one
inferred from the buffer.  Defaults to the test at point when that
test is among them."
  (interactive)
  (config-rust-test--run (config-rust-test--scope-completing-read)))

(with-eval-after-load 'evil
  (evil-ex-define-cmd "ptb" #'config-rust-test-buffer)
  (evil-ex-define-cmd "ptt" #'config-rust-test-at-point)
  (evil-ex-define-cmd "ptf" #'config-rust-test-select))

(provide 'config-rust-test)
