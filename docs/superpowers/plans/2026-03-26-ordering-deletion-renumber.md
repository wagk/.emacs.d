# Ordering Deletion Renumber Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** After a row is deleted, renumber all subsequent rows in the same ordering group so that no gaps or duplicate orderings remain.

**Architecture:** Two group-boundary helpers (`config-todo--ordering-group-start`, `config-todo--ordering-group-end`) locate the extent of an ordering group in the buffer. A public entry point `config-todo--renumber-after-deletion` calls those helpers to identify what needs renumbering, derives the correct anchor, and delegates to the existing `config-todo--renumber-region`. Because the caller must be able to pass an explicit `nil` anchor (meaning "start from 1"), `config-todo--renumber-region` gains a `:auto` sentinel default so it can distinguish "auto-detect" from "caller explicitly said no anchor."

**Tech Stack:** Emacs Lisp, `cl-lib` (`cl-defun`, `cl-subseq`), ERT for tests. Tests run via `emacsclient --eval "(ert-run-tests-batch \"config-todo\")"`.

**Prerequisite:** Plan `2026-03-26-ordering-renumber-region.md` (Tasks 1–4) must be completed first. This plan depends on `config-todo--assign-orderings` and `config-todo--renumber-region` existing.

---

## Group Definition

An **ordering group** is a maximal contiguous sequence of lines where every
line is a valid `config-todo-item`, has an ordering, and shares the same
prefix.  The group terminates (on either side) the moment any of these
conditions fails:

- The next/previous line has no ordering (unordered TODO, non-TODO line, empty).
- The next/previous line has a different prefix.
- The buffer boundary is reached.

`config-todo--renumber-region` is prefix-agnostic; it is the **caller's**
responsibility to pass boundaries that respect prefix rules. The group helpers
enforce this automatically.

---

## Algorithm Reference — `renumber-after-deletion`

```
pos  = position of the first line after the deletion point
item = config-todo--parse-line at pos
if item is nil or has no ordering: return (nothing to renumber)

group-start = config-todo--ordering-group-start(pos)
group-end   = config-todo--ordering-group-end(pos)

if (line-beginning-position of pos) > group-start:
  anchor = ordering of the line immediately above pos
else:
  anchor = nil   ; pos is the first line of the group

config-todo--renumber-region(pos, group-end, anchor)
```

The anchor guard compares `(line-beginning-position of pos)` against
`group-start`, not the bare position `pos`, because `pos` could land
mid-way through a line.

---

## File Map

| File | Change |
|------|--------|
| `lisp/config-todo.el` | Add `config-todo--ordering-group-start` and `config-todo--ordering-group-end`; upgrade `config-todo--renumber-region` with `:auto` sentinel; add `config-todo--renumber-after-deletion` |
| `lisp/config-todo-tests.el` | Tests for group helpers and `renumber-after-deletion`; regression test for explicit-nil anchor in `renumber-region` |

All new functions go after `config-todo--renumber-region` in `lisp/config-todo.el`.

---

## Task 1: Group boundary helpers

The deletion renumbering needs to know where the ordering group that contains the deletion point begins and ends.  Rather than re-implementing group traversal inside `renumber-after-deletion`, two standalone helpers handle it so each has a clear single responsibility and can be tested in isolation.

`config-todo--ordering-group-start` walks **backward** from a position, line by line, collecting lines that share the same prefix and have an ordering.  It stops as soon as either condition fails and returns the `line-beginning-position` of the first line still in the group.

`config-todo--ordering-group-end` does the same **forward**, but returns the position of the start of the first line *after* the group (or `point-max` if the group runs to end of buffer).  This "one past the end" convention is consistent with how `config-todo--renumber-region` interprets its `end` argument.

Both helpers use a `save-excursion` peek for the boundary check so the loop body only advances when it is safe to do so.

**Files:**
- Modify: `lisp/config-todo-tests.el` (tests first)
- Modify: `lisp/config-todo.el` (implementation)

- [ ] **Step 1: Write failing tests**

Add after the `config-todo-renumber-region-*` tests in `lisp/config-todo-tests.el`:

```elisp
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
```

- [ ] **Step 2: Run tests to verify they fail**

```bash
emacsclient --eval "(progn (load-file \"/home/pangt/.emacs.d/lisp/config-todo-tests.el\") (ert-run-tests-batch \"config-todo-ordering-group\"))" 2>&1 | tail -5
```

Expected: `Symbol's function definition is void: config-todo--ordering-group-start`.

- [ ] **Step 3: Implement `config-todo--ordering-group-start` and `config-todo--ordering-group-end`**

Add after `config-todo--renumber-region` in `lisp/config-todo.el`:

```elisp
(cl-defun config-todo--ordering-group-start (pos)
  "Return the buffer position of the first line of the ordering group at POS.
An ordering group is a maximal contiguous sequence of lines where every
line is a valid `config-todo-item', has an ordering, and shares the same
prefix (including nil).  Walk backward from POS until either the buffer
start or a line that breaks one of those conditions is reached."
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
```

- [ ] **Step 4: Run tests to verify they pass**

```bash
emacsclient --eval "(progn (load-file \"/home/pangt/.emacs.d/lisp/config-todo.el\") (load-file \"/home/pangt/.emacs.d/lisp/config-todo-tests.el\") (ert-run-tests-batch \"config-todo-ordering-group\"))" 2>&1 | tail -5
```

Expected: all `config-todo-ordering-group-*` tests pass.

- [ ] **Step 5: Run full test suite**

```bash
emacsclient --eval "(progn (load-file \"/home/pangt/.emacs.d/lisp/config-todo.el\") (load-file \"/home/pangt/.emacs.d/lisp/config-todo-tests.el\") (ert-run-tests-batch \"config-todo\"))" 2>&1 | tail -3
```

Expected: `N 0 0 0 0`.

- [ ] **Step 6: Commit**

```bash
git add lisp/config-todo.el lisp/config-todo-tests.el
git commit -m "feat(config-todo): add ordering-group-start/end boundary helpers"
```

---

## Task 2: `:auto` sentinel upgrade and `config-todo--renumber-after-deletion`

This task wires the group helpers and `renumber-region` together into a public entry point callers can use when a line is deleted.

**Why the `:auto` sentinel is needed.**  `config-todo--renumber-region` currently always auto-detects its anchor by reading the line above `start`.  But `renumber-after-deletion` needs to pass an anchor it computed itself — and that anchor might legitimately be `nil` (when the deletion leaves the renumber-start as the very first line of its group).  Passing `nil` to the current signature is indistinguishable from "not passed"; both look the same inside the function.  The sentinel `(anchor :auto)` creates a three-way distinction: `:auto` means "auto-detect," `nil` means "caller says no anchor," and any other value is the explicit anchor.

**Why not renumber from `group-start`.**  Only the lines *after* the deletion point have stale orderings; the lines before it are still correct.  Renumbering from `group-start` would be unnecessary work and would require re-computing lines that have not changed.  Renumbering from `pos` is sufficient and lets the anchor carry the context from above.

**Files:**
- Modify: `lisp/config-todo-tests.el` (tests first)
- Modify: `lisp/config-todo.el` (implementation)

- [ ] **Step 1: Write failing tests**

Add after the `config-todo-ordering-group-*` tests:

```elisp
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
```

- [ ] **Step 2: Run tests to verify they fail**

```bash
emacsclient --eval "(progn (load-file \"/home/pangt/.emacs.d/lisp/config-todo-tests.el\") (ert-run-tests-batch \"config-todo-renumber-after-deletion\|config-todo-renumber-region-explicit\"))" 2>&1 | tail -5
```

Expected: errors for `config-todo--renumber-after-deletion` not defined; `renumber-region-explicit-nil-anchor` should fail because the current `renumber-region` ignores any explicit anchor.

- [ ] **Step 3: Upgrade `config-todo--renumber-region` with `:auto` sentinel**

Find the definition of `config-todo--renumber-region` and change its signature and anchor computation:

Change the opening `cl-defun` line from:
```elisp
(cl-defun config-todo--renumber-region (start end)
```
to:
```elisp
(cl-defun config-todo--renumber-region (start end &optional (anchor :auto))
```

Replace the `(anchor ...)` binding in the `let*`:
```elisp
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
```
with:
```elisp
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
```

- [ ] **Step 4: Implement `config-todo--renumber-after-deletion`**

Add immediately after `config-todo--ordering-group-end` in `lisp/config-todo.el`:

```elisp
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
comparison against POS, because POS may fall mid-way through a line."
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
```

- [ ] **Step 5: Run new tests to verify they pass**

```bash
emacsclient --eval "(progn (load-file \"/home/pangt/.emacs.d/lisp/config-todo.el\") (load-file \"/home/pangt/.emacs.d/lisp/config-todo-tests.el\") (ert-run-tests-batch \"config-todo-renumber-after-deletion\|config-todo-renumber-region-explicit\"))" 2>&1 | tail -5
```

Expected: all new tests pass.

- [ ] **Step 6: Run full test suite**

```bash
emacsclient --eval "(progn (load-file \"/home/pangt/.emacs.d/lisp/config-todo.el\") (load-file \"/home/pangt/.emacs.d/lisp/config-todo-tests.el\") (ert-run-tests-batch \"config-todo\"))" 2>&1 | tail -3
```

Expected: `N 0 0 0 0` — all prior tests must still pass.

- [ ] **Step 7: Commit**

```bash
git add lisp/config-todo.el lisp/config-todo-tests.el
git commit -m "feat(config-todo): add renumber-after-deletion with group helpers"
```
