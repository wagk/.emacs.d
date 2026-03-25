# Ordering Renumber Region Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** Extract all ordering-assignment logic into a single pure function `config-todo--assign-orderings` plus a buffer-level driver `config-todo--renumber-region`, then refactor the two existing callers to use them.

**Architecture:** The pure function `config-todo--assign-orderings` takes a list of `config-todo-item` structs and an optional anchor ordering, walks the list carrying the previous ordering as state, and returns a parallel list of new ordering values. The buffer function `config-todo--renumber-region` collects items, fetches the anchor from the line above the region start, calls the pure function, and writes results back. Existing callers (`config-todo--prefix-date-on-newline`, `config-todo-remove-subnumber`) are then simplified to delegate to these functions.

**Tech Stack:** Emacs Lisp, `cl-lib` (`cl-defun`, `cl-subseq`), ERT for tests. Tests run via `emacsclient --eval "(ert-run-tests-batch \"config-todo\")"`.

---

## Algorithm Reference

`config-todo--assign-orderings` carries `prev` (the last emitted ordering, or the anchor) as
state and computes each new ordering directly from `prev` and the item's depth `D`:

```
prev = anchor (or nil, treated as [])

For each item:
  if item has no ordering: emit nil, prev unchanged, continue
  D = (length ordering)
  if D <= (length prev):              ; same depth or shallower (any amount)
    new = prev[0..D-2] + [prev[D-1] + 1]
  else:                               ; D = (length prev) + 1, exactly one deeper
    new = prev + [1]
  emit new
  prev = new
```

Constraint: items may grow by at most one level at a time; they may shrink by any amount.
Edge case: if `prev` is nil (no anchor) and the first item has depth > 1, the "deeper"
branch fires and returns a depth-1 result — a precondition violation. This should not
occur in practice; callers must ensure well-formed input.

Example — anchor `(1)`, items with orderings `(2) (2 1) (2 2) (3)`:
- prev=`(1)`, `(2)` D=1 ≤ 1 → [] + [1+1] = `(2)` ✓
- prev=`(2)`, `(2 1)` D=2 = 1+1 → `(2)` + [1] = `(2 1)` ✓
- prev=`(2 1)`, `(2 2)` D=2 ≤ 2 → `(2)` + [1+1] = `(2 2)` ✓
- prev=`(2 2)`, `(3)` D=1 ≤ 2 → [] + [2+1] = `(3)` ✓

Example — anchor `(1 2)`, one depth-2 item (same-depth sibling):
- prev=`(1 2)`, D=2 ≤ 2 → `(1)` + [2+1] = `(1 3)` ✓

---

## File Map

| File | Change |
|------|--------|
| `lisp/config-todo.el` | Add `config-todo--assign-orderings` (pure), add `config-todo--renumber-region` (buffer), refactor `config-todo--prefix-date-on-newline`, refactor `config-todo-remove-subnumber` |
| `lisp/config-todo-tests.el` | Add tests for `config-todo--assign-orderings` and `config-todo--renumber-region`; add regression tests confirming refactored callers still pass |

Both new functions go in the `;;; Number helpers` section, after `config-todo--next-sibling-number`.

---

## Task 1: Pure function `config-todo--assign-orderings`

Ordering assignment is currently duplicated: `config-todo--prefix-date-on-newline` and
`config-todo-remove-subnumber` each have their own inline logic for computing what the
next sequential ordering should be. This task introduces a single pure function that
replaces both.

The function is pure — it takes a list of items and an optional anchor, and returns a
parallel list of new orderings. It never touches the buffer. This makes it trivially
testable in isolation and safe to call from any context, including the placeholder-item
trick used by the caller refactors in Tasks 3 and 4.

The algorithm uses `prev` (the last emitted ordering) as its only mutable state.  Each
item's new ordering is derived from `prev` and the item's depth: same/shallower depth
slices `prev` and increments at the target depth; one level deeper appends `1`.

**Files:**
- Modify: `lisp/config-todo-tests.el` (tests first)
- Modify: `lisp/config-todo.el` (implementation)

- [ ] **Step 1: Write failing tests**

Add after the `config-todo-add-remove-roundtrip` test in `lisp/config-todo-tests.el`:

```elisp
;;; config-todo--assign-orderings

(ert-deftest config-todo-assign-orderings-empty ()
  "No rows → empty result."
  (should (null (config-todo--assign-orderings nil nil))))

(ert-deftest config-todo-assign-orderings-no-anchor ()
  "Without anchor, numbering starts at 1."
  (let* ((items (list (config-todo--parse-line "TODO 2026-03-06 1. task A")
                      (config-todo--parse-line "TODO 2026-03-06 2. task B")))
         (result (config-todo--assign-orderings items nil)))
    (should (equal '(1) (nth 0 result)))
    (should (equal '(2) (nth 1 result)))))

(ert-deftest config-todo-assign-orderings-with-anchor ()
  "Anchor (1) means sibling starts at 2."
  (let* ((items (list (config-todo--parse-line "TODO 2026-03-06 99. task A")))
         (result (config-todo--assign-orderings items '(1))))
    (should (equal '(2) (nth 0 result)))))

(ert-deftest config-todo-assign-orderings-children-reset ()
  "Going shallower uses prev prefix and increments at the target depth."
  (let* ((items (list (config-todo--parse-line "TODO 2026-03-06 1. A")
                      (config-todo--parse-line "TODO 2026-03-06 1.1 B")
                      (config-todo--parse-line "TODO 2026-03-06 1.2 C")
                      (config-todo--parse-line "TODO 2026-03-06 2. D")
                      (config-todo--parse-line "TODO 2026-03-06 2.1 E")))
         (result (config-todo--assign-orderings items nil)))
    (should (equal '(1)   (nth 0 result)))
    (should (equal '(1 1) (nth 1 result)))
    (should (equal '(1 2) (nth 2 result)))
    (should (equal '(2)   (nth 3 result)))
    (should (equal '(2 1) (nth 4 result)))))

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
```

- [ ] **Step 2: Run tests to verify they fail**

```bash
emacsclient --eval "(progn (load-file \"/home/pangt/.emacs.d/lisp/config-todo-tests.el\") (ert-run-tests-batch \"config-todo-assign-orderings\"))" 2>&1 | tail -5
```

Expected: errors like `Symbol's function definition is void: config-todo--assign-orderings`.

- [ ] **Step 3: Implement `config-todo--assign-orderings`**

Add after `config-todo--next-sibling-number` in `lisp/config-todo.el`:

```elisp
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
                         ;; Exactly one level deeper: first child.
                         (append prev (list 1)))))
             (setq prev new)
             new))))
     items)))
```

- [ ] **Step 4: Run tests to verify they pass**

```bash
emacsclient --eval "(progn (load-file \"/home/pangt/.emacs.d/lisp/config-todo.el\") (load-file \"/home/pangt/.emacs.d/lisp/config-todo-tests.el\") (ert-run-tests-batch \"config-todo-assign-orderings\"))" 2>&1 | tail -5
```

Expected: all `config-todo-assign-orderings-*` tests pass.

- [ ] **Step 5: Run full test suite**

```bash
emacsclient --eval "(progn (load-file \"/home/pangt/.emacs.d/lisp/config-todo.el\") (load-file \"/home/pangt/.emacs.d/lisp/config-todo-tests.el\") (ert-run-tests-batch \"config-todo\"))" 2>&1 | tail -3
```

Expected: `N 0 0 0 0` (N tests, 0 failures, 0 errors).

- [ ] **Step 6: Commit**

```bash
git add lisp/config-todo.el lisp/config-todo-tests.el
git commit -m "feat(config-todo): add config-todo--assign-orderings pure function"
```

---

## Task 2: Buffer driver `config-todo--renumber-region`

`config-todo--assign-orderings` is pure and knows nothing about the buffer. This task
adds the buffer-side driver that bridges the gap: it reads a region of lines, calls the
pure function, and writes the results back.

The pattern is collect → compute → apply:
1. **Collect**: scan `start..end`, parse each line, record `(bol . item)` pairs.
2. **Compute**: extract the anchor from the line above `start`, pass items + anchor
   to `config-todo--assign-orderings`.
3. **Apply**: walk the `(bol . item)` pairs and new orderings together in reverse
   order (last line first) so that earlier buffer positions remain valid as lines
   are rewritten.

The anchor guard uses `(line-beginning-position)` rather than a bare position
comparison because `start` could land mid-line — see the inline comment.

**Files:**
- Modify: `lisp/config-todo-tests.el` (tests first)
- Modify: `lisp/config-todo.el` (implementation)

- [ ] **Step 1: Write failing tests**

Add after the `config-todo--assign-orderings` tests:

```elisp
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
```

- [ ] **Step 2: Run tests to verify they fail**

```bash
emacsclient --eval "(progn (load-file \"/home/pangt/.emacs.d/lisp/config-todo-tests.el\") (ert-run-tests-batch \"config-todo-renumber-region\"))" 2>&1 | tail -5
```

Expected: `Symbol's function definition is void: config-todo--renumber-region`.

- [ ] **Step 3: Implement `config-todo--renumber-region`**

Add immediately after `config-todo--assign-orderings` in `lisp/config-todo.el`:

```elisp
(cl-defun config-todo--renumber-region (start end)
  "Renumber all ordered TODO lines between START and END.
The ordering of the line immediately above START (if any) is used as the
anchor so that the region's first ordered item continues sequentially from
its predecessor."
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
         ;; Anchor: ordering of the line just above START.  The guard checks
         ;; whether START's line is not the first line of the buffer.  Using
         ;; `(> start (point-min))' would be wrong: if START falls mid-way
         ;; through line 1, it is > point-min yet there is still no line above.
         (anchor
          (when (> (save-excursion (goto-char start) (line-beginning-position))
                   (point-min))
            (save-excursion
              (goto-char start)
              (forward-line -1)
              (config-todo--ordering-at-point))))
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
```

- [ ] **Step 4: Run tests to verify they pass**

```bash
emacsclient --eval "(progn (load-file \"/home/pangt/.emacs.d/lisp/config-todo.el\") (load-file \"/home/pangt/.emacs.d/lisp/config-todo-tests.el\") (ert-run-tests-batch \"config-todo-renumber-region\"))" 2>&1 | tail -5
```

Expected: all `config-todo-renumber-region-*` tests pass.

- [ ] **Step 5: Run full test suite**

```bash
emacsclient --eval "(progn (load-file \"/home/pangt/.emacs.d/lisp/config-todo.el\") (load-file \"/home/pangt/.emacs.d/lisp/config-todo-tests.el\") (ert-run-tests-batch \"config-todo\"))" 2>&1 | tail -3
```

Expected: `N 0 0 0 0`.

- [ ] **Step 6: Commit**

```bash
git add lisp/config-todo.el lisp/config-todo-tests.el
git commit -m "feat(config-todo): add config-todo--renumber-region buffer driver"
```

---

## Task 3: Refactor `config-todo--prefix-date-on-newline`

When the user opens a new line in the buffer, `config-todo--prefix-date-on-newline`
auto-inserts a `TODO DATE` prefix and, if the line above has an ordering, assigns the
next sibling ordering. Currently it computes the sibling inline using
`config-todo--next-sibling-number`, which is a private one-off helper.

This task removes that inline calculation and replaces it with a call to
`config-todo--assign-orderings`. The trick: construct a single throw-away
`config-todo-item` with a depth matching the anchor's depth (so `assign-orderings`
produces a same-depth sibling rather than a depth-1 result), pass it with the anchor,
and take the first element of the result.

After this task, `config-todo--next-sibling-number` has one fewer caller; it may
be removed entirely in the Cleanup step.

**Files:**
- Modify: `lisp/config-todo.el`

- [ ] **Step 1: Replace the two `let*` bindings inside `config-todo--prefix-date-on-newline`**

Find the function by name. Inside its `let*`, replace the `source-num` and `number-part` bindings with:

```elisp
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
                                   (concat (config-todo--format-ordering new-ordering) " ")))
```

- [ ] **Step 2: Run full test suite**

```bash
emacsclient --eval "(progn (load-file \"/home/pangt/.emacs.d/lisp/config-todo.el\") (load-file \"/home/pangt/.emacs.d/lisp/config-todo-tests.el\") (ert-run-tests-batch \"config-todo\"))" 2>&1 | tail -3
```

Expected: `N 0 0 0 0` — the existing `config-todo-prefix-date-copies-ordering-as-sibling` test covers a `1.2` anchor and must still produce `1.3`.

- [ ] **Step 3: Commit**

```bash
git add lisp/config-todo.el
git commit -m "refactor(config-todo): prefix-date-on-newline uses assign-orderings"
```

---

## Task 4: Refactor `config-todo-remove-subnumber`

`config-todo-remove-subnumber` pops one depth level off the current line's ordering
(e.g. `1.2.3` → `1.2`). When the line above belongs to the same parent group, it also
increments the popped-to depth to maintain sibling consistency (e.g. if the line above
is `1.2.1`, popping gives `1.3` not `1.2`).

Currently this "look above and increment" logic is implemented inline with its own
`depth`/`prefix`/`above-at-lvl`/`above-prefix` block. This task replaces that block
with a call to `config-todo--assign-orderings` — but only when the line-above's
ordering prefix matches (same guard as before). When the prefix doesn't match, it
falls back to the plain `butlast` result unchanged.

The placeholder technique is the same as Task 3: construct a throw-away item at the
target depth, pass it with the line-above ordering as anchor, take the first result.

**Files:**
- Modify: `lisp/config-todo.el`

- [ ] **Step 1: Replace the `(when new-o ...)` expression in `config-todo-remove-subnumber`**

Find the function by name. Replace the entire `(when new-o ...)` expression (which currently contains the nested `let*` with `depth`, `prefix`, `above`, `above-at-lvl`, `above-prefix`) with:

```elisp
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
                  (if (and anchor-prefix (equal anchor-prefix prefix))
                      ;; Delegate sibling numbering to assign-orderings.
                      (car (config-todo--assign-orderings
                            (list (make-config-todo-item
                                   :kind "TODO" :date "" :item ""
                                   :ordering (make-list depth 0)))
                            anchor))
                    ;; Prefix doesn't match: use plain butlast result.
                    new-o)))
```

- [ ] **Step 2: Run full test suite**

```bash
emacsclient --eval "(progn (load-file \"/home/pangt/.emacs.d/lisp/config-todo.el\") (load-file \"/home/pangt/.emacs.d/lisp/config-todo-tests.el\") (ert-run-tests-batch \"config-todo\"))" 2>&1 | tail -3
```

Expected: `N 0 0 0 0` — the `config-todo-remove-subnumber-increments-from-above-*` and `config-todo-remove-subnumber-no-above-falls-back` tests must all pass.

- [ ] **Step 3: Commit**

```bash
git add lisp/config-todo.el
git commit -m "refactor(config-todo): remove-subnumber uses assign-orderings"
```

---

## Cleanup

After all tasks, `config-todo--next-sibling-number` should have no remaining callers.
Verify and remove it:

```bash
grep -n "config-todo--next-sibling-number" /home/pangt/.emacs.d/lisp/config-todo.el
```

If the only hit is the function definition itself, delete it. Run the full test suite to confirm nothing broke.
