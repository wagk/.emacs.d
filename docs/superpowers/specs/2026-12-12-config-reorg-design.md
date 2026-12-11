# Config reorganization: finer `lisp/` split, deferred startup

Author: Claude (agent), from a design conversation with the user on
2026-12-12. `[SLOP]`.

## Intent

The config in `lisp/` (35 files, 17,377 lines) is split into files, but
the split is loose: `config-emacs.el` holds 77 `use-package` forms in
2,390 lines, `config-qol.el` is a 58-form grab bag, and large
package-specific code sits outside its `use-package` form. The user
wants:

1. Tighter organization: smaller files, one topic or one package each.
2. Faster startup, measured in the pessimistic case of frequent
   restarts, without making first use of anything noticeably worse.
3. A startup that survives a broken file (typically a missing or extra
   paren) well enough to fix it from inside Emacs instead of vim.
4. All own Lisp compiled, for speed.

## Goals

- `init.el` reads as the load order of the whole config.
- One topic per file; a package with a big configuration gets its own
  file holding its `use-package` form and the code that serves it.
- At startup only the essentials load: Elpaca, no-littering, general,
  evil (in that order). Everything else loads on first use or on idle.
- A broken module does not stop the essentials or other modules.
- Startup time (`emacs-init-time` and time to `elpaca-after-init-hook`)
  does not regress at any step, and ends lower than baseline.

## Non-goals

- `user-lisp-directory`. Rejected 2026-11-18 and again 2026-12-12 (see
  Approaches).
- Supporting Elpaca bootstrap or fetch failures (offline, fresh
  machine).
- Long-running partial configs: once the essentials load, the user
  fixes the broken module.
- Changing behaviour (bindings, settings), except where deferral needs
  a different trigger.
- Replacing general with built-in keymap functions.

## Anti-goals

- New abstraction: no custom module loader, wrapper functions or
  macros around `load`/`require`, report buffer, safe mode, or
  check-on-save hook. Rejected by the user.
- Packages or package machinery in `early-init.el`.
- Startup made faster by moving the wait to first use.
- Miscompiled `.elc` or `.eln` (package macros compiled as calls).

## Constraints (verified)

- `with-demoted-errors` around `load` catches both paren failures and
  continues: `(end-of-file ...)` for a missing paren,
  `(invalid-read-syntax ")" 3 42)` for an extra one. Forms before the
  bad one have run; forms after it have not.
- `normal-top-level-add-subdirs-to-load-path` with `default-directory`
  bound to `lisp/` adds `lisp/3p`, `lisp/jj`, `lisp/rust` (all
  subdirectories), but not `lisp/` itself (tested `emacs -Q --batch`).
- Native-compile workers run `emacs -Q` and cannot expand
  `use-package ... :ensure` forms; JIT native-compiling `lisp/` broke
  the config on 2026-11-18 (memory: lisp-compile-scheme). In-session
  `native-compile` of `lisp/` worked (~16 s, 33 files).
- `.el` and `.elc` startup measured the same (~0.25 s) on 2026-11-18.
- `general` is used 89 times as `:general` and 55 times as
  `general-define-key`/`general-def`; it must load before any module
  that uses `:general`.
- Essentials' dependencies with custom recipes must be declared before
  `elpaca-wait`, or the dependent package silently stays "Declared"
  (spike: no-littering without compat, 2026-12-12; only visible in
  `elpaca--event-log`: `failed dependency: compat`).
- `~/.emacs.d/{var,etc,auto-save-list}` are symlinks to
  `~/.config/emacs/`. Test copies must dereference them.

## Baseline (live session, 2026-12-12)

| Measure                               | Value   |
|---------------------------------------|---------|
| `emacs-init-time`                     | 0.288 s |
| start to `elpaca-after-init-hook`     | 1.204 s |
| features loaded                       | 1069    |
| `:demand` / `:defer` uses             | 23 / 5  |
| `use-package-always-defer`            | `nil`   |

Largest `use-package` times (cumulative over the session, not a clean
startup profile): `exec-path-from-shell` 0.264 s, `magit` 0.153 s,
`queue` 0.136 s, `evil` 0.136 s, `whitespace-cleanup-mode` 0.078 s,
`ghostel` 0.077 s, `auto-compile` 0.072 s, `agent-shell` 0.068 s.
The first plan step replaces this with a clean measurement.

## Approaches considered

1. `init/` (package declarations) + `user-lisp/` (own code), compiled
   after init with `user-lisp-auto-scrape nil`. Worked in spikes, but
   the user judged two trees plus the compile-timing rules too much
   trouble.
2. Elpaca and essentials in `early-init.el`, auto-scrape on. Worked in
   spikes (daemon and GUI, 0.14 s for the block), but a missing
   dependency declaration fails silently, evil's configuration would
   have to move into `early-init.el`, and `user-lisp/` files needing
   non-essential packages never compile at startup.
3. Auto-scrape on with `lisp/` moved to `user-lisp/`: breaks startup
   (`--rename-buffer` void, evil off; 2026-11-18 and 2026-12-12).
4. **Chosen.** Keep `lisp/`, split it finer, load modules from a flat
   `init.el` list. Least machinery; subdirectory `load-path` handled by
   one built-in call.

## Design (decided)

### Layout

- `lisp/<topic>.el` for topic files; `lisp/<topic>/` subdirectories
  allowed. A package whose `use-package` form plus dedicated code
  (helper `defun`s, `evil-define-*`, advice) exceeds ~60 lines
  (author's threshold) gets its own file, e.g. `lisp/vc/magit.el`,
  holding both. Standalone libraries (`jj/`, `rust/`,
  `markdown-datetree`, `config-todo`) stay libraries.
- On 2026-12-12, 32 `use-package` forms already exceed 60 lines;
  largest: `project` 361 (`config-project.el:53`), `evil` 306
  (`config-evil.el:63`), `org` 303 (`config-org.el:32`), `eglot` 217
  (`config-emacs.el:989`), `consult` 167 (`config-completions.el:131`),
  `consult-omni` 159, `agent-shell` 152, `markdown-mode` 149, `magit`
  149, `org-agenda` 144.
- Topics (initial; builder may merge or split): core (Elpaca,
  no-littering, gcmh, auto-compile), evil, completion, ui/theme,
  editing, vc (git, jj), project, org, markdown, todo, prog
  (eglot/lsp, treesit, one file per language), llm, term, misc.
  `config-emacs.el` and `config-qol.el` are split across these.

### Startup sequence

- `early-init.el`: unchanged, except the `.elc` deletion policy (see
  Compilation).
- `init.el`, replacing `init.el:4-6` and `config.el`:
  ```elisp
  (add-to-list 'load-path (locate-user-emacs-file "lisp"))
  (let ((default-directory (locate-user-emacs-file "lisp/")))
    (normal-top-level-add-subdirs-to-load-path))
  ```
  then a flat, explicit list, essentials first, one line per module:
  ```elisp
  (with-demoted-errors "lisp/vc/magit: %S" (require 'config-magit))
  ```
  No helper function. `load` vs `require` is the builder's call as long
  as it stays one built-in form per line.
- Essentials, in order: Elpaca (bootstrap, `elpaca-use-package`,
  `elpaca-wait`), no-littering (with compat declared before the wait),
  general, evil. Plus cheap core built-ins and the theme faces
  (`config-theme.el`, no package dependencies).

### Everything else

- Deferred to first use via `:commands`, `:hook`, `:mode`, `:after`, or
  autoload cookies.
- Packages with a noticeable first-use cost (at least magit, org) are
  preloaded with `use-package`'s built-in `:defer N` so first use does
  not stall.
- `exec-path-from-shell` (largest single cost) is measured first, then
  made async, cached, or replaced; the choice follows the measurement.

### Compilation (user decision: compile all own Lisp, for speed)

- Byte-compile `lisp/` in-session on `elpaca-after-init-hook`, as
  `config-prelude.el:93` does today.
- `lisp/` is added to `native-comp-jit-compilation-deny-list` so no
  `emacs -Q` worker native-compiles it. Native code, if wanted, comes
  from an in-session `native-compile` only.
- Files using package macros carry `(eval-when-compile (require 'PKG))`
  without `nil t`, so a missing package fails compilation (no `.elc`)
  instead of writing a broken one. Files using `cl-defun` carry
  `(require 'cl-lib)` (missing today in `markdown-datetree.el`,
  `jj/config-jj-git-link.el`, `jj/config-jj-todo.el`,
  `jj/config-jj-blame-mode.el`).
- `.elc` deletion: today `early-init.el:22-25` deletes all `lisp/*.elc`
  on every start, so init always runs source. Whether to keep that or
  delete only after an Elpaca update is decided by measurement (does
  loading `.elc` at init beat `.el`?).

### Verification, per step

- A scratch script (outside the repo) copies the config with state
  symlinks dereferenced, starts an isolated daemon
  (`--init-directory`, `--bg-daemon`) 10 times, and reports median and
  spread of `emacs-init-time` and time to `elpaca-after-init-hook`,
  plus error lines in `*Messages*` and `evil-mode` state.
- Pass: no new errors versus baseline (baseline has 3
  `Cannot load lsp-ui-*`), `evil-mode` on, and the 10-run median is not
  worse than the previous step's median by more than its spread
  (author's call).

### Migration

- One topic per jj change, `[SLOP]` in the description.
- Step 1: measurement script and clean baseline.
- Step 2: `init.el` load-path change and flat module list over the
  existing files (no splitting yet), each line wrapped in
  `with-demoted-errors`.
- Then split topics, largest file first (`config-emacs.el`,
  `config-qol.el`); builder may reorder.
- Deferral changes land per topic, each measured.

## Left to the builder

- Exact topic boundaries and file/feature names (keep a prefix such as
  `config-` to avoid clashing with package features).
- Which deferral trigger fits each package.
- Which packages beyond magit and org get idle preload, based on
  measured first-use cost.
- Whether utility libraries (dash, s, f, ht, ts, compat, transient)
  load eagerly or on demand.
- Where `config.el` contents (identity, coding systems, server start)
  and `local.el` loading go (`init.el` or a core module).
