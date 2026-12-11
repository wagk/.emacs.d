# Finer `lisp/` split and deferred startup: Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

Author: Claude (agent). `[SLOP]`.

**Goal:** Split `lisp/` into one-topic / one-package files loaded from a
flat, fault-tolerant `init.el`, and defer non-essential packages so
restarts are faster without first-use stalls.

**Architecture:** `init.el` puts `lisp/` and its subdirectories on
`load-path`, then requires each module on its own
`with-demoted-errors` line, essentials first. Modules keep the existing
`config-*` feature names. Deferral uses `use-package` keywords only.

**Tech Stack:** Emacs 32.0.50 (`/usr/local/share/emacs/32.0.50`),
Elpaca + `elpaca-use-package`, general, evil, jj.

**Spec:** `docs/superpowers/specs/2026-12-12-config-reorg-design.md`

## Global Constraints

- No new abstraction: no helper function/macro around `load`/`require`,
  no report buffer, no safe mode, no check-on-save hook.
- No packages or package machinery in `early-init.el`.
- No `user-lisp-directory`.
- Essentials, in order: Elpaca, no-littering (compat declared before
  the `elpaca-wait`), general, evil.
- Behaviour (bindings, settings) unchanged except deferral triggers.
- Feature names keep the `config-` prefix.
- Every change: its own jj change, description starts `[SLOP]`, ends
  with `Co-Authored-By: Claude Opus 5.5 <noreply@anthropic.com>`.
- Before Task 1: `jj new` on top of the plan change, so no task edits it.
- Throwaway scripts live in `~/tmp/agent-<session-id>/`, never in the
  repo. Never touch `~/.emacs.d/{var,etc,auto-save-list}` symlinks;
  test copies dereference them.
- Elisp evaluation and byte-compilation go through `emacsclient`
  (user rule), except isolated test daemons.
- Pass gate per change (from spec): no new `*Messages*` errors vs
  baseline (baseline: 3 `Cannot load lsp-ui-*`), `evil-mode` on, 10-run
  median not worse than the previous median by more than the previous
  spread (max - min), for both `emacs-init-time` and time to
  `elpaca-after-init-hook`.

## Review Focus

1. A missing/extra paren in a non-essential module: Emacs starts, evil
   on, `*Messages*` names the module. (Task 2, Step 1.)
2. A paren error in an essential module (`config-prelude`): user still
   gets a frame with `*Messages*` showing the error, even without evil.
   (Task 2, Step 1.)
3. First use of a deferred command right after restart (`:Git`, org
   agenda, consult) works without a manual `require`. (Task 5, Step 2.)
4. Stale `.elc` after an edit: the newer `.el` wins
   (`load-prefer-newer` stays `t`). (Task 3, Step 1.)
5. A `use-package` form moved to a new file before its `:after`
   dependency file: still configures once both load. (Task 4, Step 3.)

---

### Task 1: Benchmark harness and baseline

**Files:**
- Create (scratch): `~/tmp/agent-<session-id>/bench/bench.sh`,
  `~/tmp/agent-<session-id>/bench/probe.el`

**Interfaces:**
- Produces: `bench.sh SRC N` where `SRC` is a config directory
  (default `~/.emacs.d`). Copies `SRC` to a fresh scratch dir (rsync,
  excluding `.jj`, `.git`; `var`, `etc`, `auto-save-list` copied with
  `-L`), starts `emacs --init-directory=COPY --bg-daemon=bench-<pid>`
  N times, and prints one TSV row per run plus a summary:
  `run  init_s  elpaca_s  errors  evil`, then
  `median/min/max` for `init_s` and `elpaca_s`.
  `init_s` = `(float-time (time-subtract after-init-time before-init-time))`,
  `elpaca_s` = same with `elpaca-after-init-time`. `errors` = count of
  `*Messages*` lines matching `Error\|error:\|void-\|Cannot load`.
  Waits for `elpaca-after-init-time` (poll 1 s, max 300 s) and for
  `comp-files-queue` empty before probing; kills the daemon after.
  Exits non-zero if the daemon fails to start.

- [ ] **Step 1:** Write `bench.sh` and `probe.el` (prior art:
  `run.sh`/`probe.el` in this session's scratch dir).
- [ ] **Step 2:** Run `bench.sh ~/.emacs.d 10`. Expected: 10 rows,
  `errors` = 3 each, `evil` = t.
- [ ] **Step 3:** Record the summary rows in this change's description
  (`jj describe`), under `Baseline:`. No repo files change in this task
  besides the description; the change may be empty.

### Task 2: Load-path and flat, fault-tolerant module list

**Files:**
- Modify: `init.el:4-8`
- Modify: `lisp/config.el:64-83` (remove the `require` block; keep the
  rest, which becomes the first module)

**Interfaces:**
- Consumes: `bench.sh` (Task 1).
- Produces: `init.el` shape that later tasks append to:
  ```elisp
  (add-to-list 'load-path (locate-user-emacs-file "lisp"))
  (let ((default-directory (locate-user-emacs-file "lisp/")))
    (normal-top-level-add-subdirs-to-load-path))
  (require 'config)                     ; identity, coding, server, local.el
  (with-demoted-errors "config-prelude: %S" (require 'config-prelude))
  ...                                   ; one line per former require, same order
  ```
  `config` and `config-prelude` stay first. Format string is
  `"<feature>: %S"`.

- [ ] **Step 1: Write the fault test.** In a bench copy, append
  `(defun broken (` to `lisp/config-japanese.el`; run one daemon
  launch. Then do the same with `lisp/config-prelude.el` instead.
  Expected after the change: launch succeeds both times; first case
  `evil-mode` t and `*Messages*` contains `config-japanese: (end-of-file`;
  second case daemon still up and `*Messages*` contains
  `config-prelude:`.
- [ ] **Step 2:** Run the fault test on the current tree. Expected:
  fails (daemon `Error: server did not start correctly` or later
  modules missing).
- [ ] **Step 3:** Edit `init.el` and `lisp/config.el` to the shape
  above.
- [ ] **Step 4:** Run fault test. Expected: as in Step 1.
- [ ] **Step 5:** Run `bench.sh ~/.emacs.d 10`. Expected: pass gate.
- [ ] **Step 6:** `jj describe -m` (text below), then `jj new`:
  `[SLOP] init: Flat module list with with-demoted-errors`, include
  bench summary.

### Task 3: Compilation safety

**Files:**
- Modify: `early-init.el` (add deny-list entry near
  `native-comp-async-env-modifier-form`, line 35)
- Modify: `lisp/config-prelude.el:76-94` (`auto-compile`)
- Modify: every `lisp/**/*.el` with `(eval-when-compile (require 'X nil t))`
  (at least `config-helpers.el:14-16`, `config-evil-helpers.el:6-11`,
  `config-todo.el:11-15`, `jj/config-jj-show-mode.el:5`,
  `jj/config-jj-blame-mode.el:5`, `config-elpaca.el:12`)
- Modify: `markdown-datetree.el`, `jj/config-jj-git-link.el`,
  `jj/config-jj-todo.el`, `jj/config-jj-blame-mode.el` (add
  `(require 'cl-lib)`)

**Interfaces:**
- Produces: `native-comp-jit-compilation-deny-list` contains
  `(regexp-quote (expand-file-name "lisp/" user-emacs-directory))`;
  `auto-compile-native-compile` is `nil` (the deny list only applies to
  JIT `late` loads, `comp-run.el:177-181`; auto-compile's native pass
  would bypass it).

- [ ] **Step 1: Write the checks.** (a) After a bench launch, no file
  under the copy's `eln-cache/` has a name starting with `config-`,
  `markdown-datetree`, or `jam-mode`. (b) In-session
  `byte-compile-file` of each `lisp/**/*.el` (via `emacsclient`, live
  session) produces no `the function ‘X’ is not known` warning where
  `(macrop 'X)` is t (prior art: `classify.el` in scratch). (c) Touch
  `lisp/config-japanese.el` after its `.elc` exists; `(locate-library
  "config-japanese")` resolution at next launch loads the `.el`
  (`load-prefer-newer` t).
- [ ] **Step 2:** Run checks on current tree. Expected: (a) fails or is
  vacuous (record which), (b) lists `cl-defun` in 4 files.
- [ ] **Step 3:** Apply the changes listed under Files. `nil t` stays
  only where the package is genuinely optional at runtime; macro-only
  compile-time requires become hard.
- [ ] **Step 4:** Run checks. Expected: all pass.
- [ ] **Step 5:** Measure `.elc` deletion policy: bench 10 with the
  current every-start deletion, then 10 with `early-init.el:22-25`
  commented out (second launch onward loads `.elc`). Keep whichever has
  the lower `elpaca_s` median; if within spread, keep current
  behaviour. Record both summaries in the description.
- [ ] **Step 6:** Bench gate; `jj describe -m` (text below), then `jj new`:
  `[SLOP] compile: Hard compile-time requires, keep lisp/ out of async native-comp`.

### Task 4: Split files

One jj change per source file. Order: `config-emacs.el`,
`config-qol.el`, then the remaining files by size
(`config-git.el`, `config-markdown.el`, `config-org.el`,
`config-language.el`, `config-text.el`, `config-completions.el`,
`config-llm.el`, `config-evil.el`, `config-project.el`).

**Files (per source file):**
- Create: `lisp/<topic>/config-<name>.el` per new module. Topics from
  the spec: core, evil, completion, ui, editing, vc, project, org,
  markdown, todo, prog (one file per language under `lisp/prog/`),
  llm, term, misc.
- Own file (`lisp/<topic>/config-<package>.el`) for each package whose
  `use-package` form plus dedicated helpers exceeds ~60 lines. Current
  list (lines, location): see spec "Layout"; regenerate with
  `upsize.el` (scratch) before each split.
- Modify: `init.el` module list (insert new lines where the source
  file's line was; remove it when the source file is empty).
- Delete: the source file once empty.

**Interfaces:**
- Consumes: `init.el` shape (Task 2).
- Produces: each new file starts with
  `;;; config-<name>.el --- <one line> -*- lexical-binding: <same as source>; -*-`
  and ends with `(provide 'config-<name>)`. Every `require` of a removed
  feature elsewhere (`rg -n "require 'config-<old>"`) is updated.

- [ ] **Step 1:** Regenerate the >60-line list; write the mapping
  (form -> new file) into the change description before moving code.
- [ ] **Step 2:** Move forms verbatim, preserving their relative order
  within each new file and comments attached to them. No edits to form
  bodies.
- [ ] **Step 3:** Check: run `check-parens` on each new file
  (emacsclient). Also
  verify every `:after (... config-X ...)` still names an existing
  feature: `rg -n ':after' lisp | rg config-` against `rg -n "provide 'config-" lisp`.
- [ ] **Step 4:** Bench gate. Expected: same error count, timing within
  spread (pure move).
- [ ] **Step 5:** `jj describe -m` (text below), then `jj new`:
  `[SLOP] split: config-<source> into <list>`.

### Task 5: Deferral

One jj change per topic file touched.

**Files:**
- Modify: `lisp/**/config-*.el` `use-package` forms.
- Modify: `lisp/config-elpaca.el:101` only if switching
  `use-package-always-defer` is chosen (Step 1 decides).

**Interfaces:**
- Produces: essentials load with `:demand t`; every other form has an
  explicit trigger (`:commands`, `:hook`, `:mode`, `:general` with
  autoloaded commands, `:after`, or `:defer N` for idle preload).
  Idle preload at minimum: `magit` and `org` with `:defer 2`.

- [ ] **Step 1:** Clean profile: in a bench copy, run one launch and
  dump `use-package-statistics` sorted by
  `use-package-statistics-time` (prior art: `upstats.el`), plus
  `features` count. Record top 30 in the description; this replaces
  the spec's cumulative baseline.
- [ ] **Step 2: First-use test.** Script that, right after a bench
  launch (after `elpaca-after-init-time`, before any idle timer can
  fire: probe within 1 s), times via `emacsclient` each of
  `(require 'magit)`, `(require 'org-agenda)`, `(require 'consult)`
  separately (fresh launch per package), printing seconds. Run before
  deferral: baseline per package.
- [ ] **Step 3:** Defer the forms in one topic, largest
  `use-package-statistics-time` first.
- [ ] **Step 4:** Bench gate plus first-use test: each command's time
  not worse than its Step 2 baseline by more than 0.05 s, or the
  package gets `:defer N`.
- [ ] **Step 5:** `jj describe -m` (text below), then `jj new`: `[SLOP] defer: <topic>`; repeat
  Steps 3-5 per topic.

### Task 6: exec-path-from-shell

**Files:**
- Modify: the module that holds `(use-package exec-path-from-shell`
  (currently `lisp/config-qol.el`; after Task 4 its new home).

- [ ] **Step 1:** Measure its init+config time alone in a bench launch
  (`use-package-statistics`). If under 0.05 s, stop and record.
- [ ] **Step 2:** Otherwise compare in bench (10 runs each): current;
  `exec-path-from-shell-arguments` set to `'("-l")` (drop `-i`);
  initializing on `:defer 1`. Pick the lowest `elpaca_s` median that
  keeps `(getenv "PATH")` identical to the current value after startup
  (check via `emacsclient`).
- [ ] **Step 3:** Bench gate; `jj describe -m` (text below), then `jj new`:
  `[SLOP] defer: exec-path-from-shell (<chosen option>)`.
