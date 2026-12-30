# AGENTS.md

This repository is mostly an Emacs config.

## Planning

Prefer to write plans in the `plans/` directory.

## Verifying changes

After modifying any `init/*.el` files, always run the native compilation check
to verify your work:

- `./scripts/native-comp-all.sh`

This catches syntax errors, invalid face references, unbalanced parens, obsolete
functions, and other issues that only surface during byte/native compilation. Do
not consider a change complete until this script passes cleanly.

## Reference: Emacs source checkout

A full Emacs source tree is checked out at `extra/emacs/`. This is useful for
looking up face definitions, understanding built-in mode internals, or checking
how upstream Emacs implements specific features. This directory is read-only
reference material and is not loaded by the running Emacs instance. Never modify
files under `extra/emacs/`; instead, use advice, function overrides, or other
mechanisms in `init/*.el` to change behavior.

## Dev loop tools

Here are some strategies to obtain a reliable “dev loop” for validating
formatter integrations.

### Introspecting Elisp functions/variables from CLI

To check a function's arguments or documentation without starting interactive
Emacs:

- Get argument list (using `eglot` as an example):
  - `emacs -Q --batch --eval "(require 'eglot)" --eval "(princ (help-function-arglist 'eglot))"`
- Get function documentation (using `eglot` as an example):
  - `emacs -Q --batch --eval "(require 'eglot)" --eval "(princ (documentation 'eglot))"`
- Get variable documentation (using `eglot-server-programs` as an example):
  - `emacs -Q --batch --eval "(require 'eglot)" --eval "(princ (documentation-property 'eglot-server-programs 'variable-documentation))"`

### Quick Elisp sanity check

- Check parentheses balance after edits:
  - `emacs -Q --batch --eval '(progn (with-temp-buffer (insert-file-contents "init/shared-init.el") (check-parens)))'`

### Bootstrap / install packages

Install all packages from a fresh or existing `~/.config/emacs/elpa`:

- `emacs -Q --batch -l scripts/install-packages.el`

This script:

- Installs missing packages (both ELPA and `:vc`)
- Reinstalls `:vc` packages whose configured source URL changed
- Fixes any VC packages stuck on detached HEAD (from old `:last-release`
  installs) by checking out the default branch
- Runs `package-vc-upgrade-all` to pull latest commits for all VC packages
- Cleans stale `.elc` files from upgraded VC packages

For a completely fresh install, move `~/.config/emacs/elpa` aside first.

### Native compilation check

Run native compilation on all config files to catch warnings and errors:

- `./scripts/native-comp-all.sh`

`vcupp-native-comp` sets `vcupp-native-comp-active-p` to t and enables
`compile-angel-on-load-mode` before loading the config, so packages and other
libraries loaded during init are byte-compiled and native-compiled
automatically. It then native-compiles the main config entry files after
loading. The batch wrapper bootstraps `vcupp` with `use-package :vc :demand`, so
it also works from a fresh `package-user-dir`.

Warnings to watch for:

- Obsolete macros/functions (e.g., `defadvice`, `when-let`, `incf`)
- Unused lexical variables/arguments
- References to free variables (usually fine in `with-eval-after-load` blocks)
- Unknown functions (usually fine when using autoloads or
  `with-eval-after-load`)
- Recursive require errors (usually from autoloaded `progn` blocks that call
  `require` on themselves during batch load; guard with `noninteractive`)

After upgrading VC packages, always re-run this script -- stale `.elc` files
from compile-angel can cause recursive load errors if the source changed.

### Package smoke test

Verify that all expected packages are installed, key features are loadable, and
byte-compilation succeeded:

- `emacs --script scripts/test-packages.el`

Exits non-zero on failure, printing a summary of passed/failed checks. When
adding or removing a package, update the package lists in this script to match.

### Startup time benchmark

Measure config load time and deferred-task time:

- `emacs -Q --batch -l scripts/test-startup-time.el`

Prints three timings: config load, deferred tasks, and total. Useful for
catching regressions when changing `:defer` or `:demand` settings in use-package
declarations. Not a pass/fail gate -- purely informational.

### Debugging init errors

The user's `~/.config/emacs/early-init.el` loads `init/early-shared-init.el`,
and `~/.config/emacs/init.el` loads `init/shared-init.el`.

To run the full user init headlessly:

- `emacs --batch -l ~/.config/emacs/early-init.el -l ~/.config/emacs/init.el`

Note: `--batch` alone does not load user init files; you must pass them
explicitly with `-l`. Some errors only occur with a live display (e.g., color
resolution, frame parameters) and cannot be reproduced in `--batch` mode; ask
the user to run `emacs --debug-init` and share the backtrace in those cases.

To reproduce display-dependent early-init issues from the CLI (e.g., when
`color-values` returns nil before the GUI frame is ready), launch GUI Emacs with
an isolated init directory and capture stderr:

- Create a minimal repro under `tmp/`, e.g. `tmp/repro/early-init.el`.
- Symlink packages if needed: `ln -s ~/.config/emacs/elpa tmp/repro/elpa`
- Launch with nohup (macOS example):
  - `EMACS_BIN="/opt/homebrew/Caskroom/emacs-plus-app/31.1-*/Emacs.app/Contents/MacOS/Emacs"`
  - `nohup $EMACS_BIN --init-directory=tmp/repro --debug-init > tmp/repro/nohup.out 2>&1 &`
- Check `tmp/repro/nohup.out` for the backtrace.
- To probe state interactively, add `(setq debug-on-error t)` to the
  `early-init.el` so that Emacs drops into the debugger in the GUI window
  instead of just logging to stderr.

After fixing issues in `init/*.el` files, always recompile native code:

- `./scripts/native-comp-all.sh`

Stale `.eln` files will keep running old code even after the `.el` source is
fixed. This is a common gotcha when the user reports "my fix didn't work."

### One-off batch harnesses

When iterating on a small part of the config (a single function, hook, or
integration), prefer writing a tiny one-off `.el` file under `tmp/` and running
it via `emacs -Q --batch`. This keeps the feedback loop fast without requiring a
full interactive Emacs session.

- Example workflow:
  - Create `tmp/<topic>-test.el` that loads just what you need (either by
    copying the relevant forms or by selectively `load-file`-ing a small file).
  - Run it:
    - `emacs -Q --batch -l tmp/<topic>-test.el`
  - Print output with `princ` and exit non-zero with `(kill-emacs 1)` on
    failure.

- When debugging errors that originate inside a third-party package, read the
  package source to find the exact function call sequence, then replicate that
  sequence in a batch harness. This isolates whether the bug is in the package's
  logic, the user config, or the interaction between them. Compare
  `emacs --batch -Q` (vanilla) against
  `emacs --batch -l ~/.config/emacs/early-init.el -l ~/.config/emacs/init.el`
  (user config) to narrow the cause.

### PR screenshots

User-facing Emacs changes count as UI changes and should include screenshots in
the PR description (uploaded via `gh-pr-screenshot` and inlined under
`## Screenshots`). Cover the meaningful states the change affects:

- `*Warnings*` buffers, echo-area or minibuffer prompts, and interactive command
  output buffers (such as `*compilation*`)
- `M-x customize-option` or theme/face changes
- Mode-line, dashboard, completion, or diagnostic display changes

To capture crisp PNGs without manual cropping on Cairo-enabled GUI Emacs, write
a scratch script under `tmp/` (do not commit the script or PNGs) that sets up
each state, clears the echo area with `(message nil)`, calls `(redisplay t)`,
and writes `(x-export-frames (selected-frame) 'png)` to `tmp/*.png` before
calling `(kill-emacs 0)`. Inspect each PNG before uploading.

### Inspecting the running Emacs

The user's Emacs runs a server (a systemd user service on Linux, the GUI app on
macOS), so `emacsclient --eval` can read live buffers, hooks, and modes. When
something is slow or misbehaving, start with what the user is actually running:

- Check `*Messages*` for `Error during redisplay`. A fontification function that
  signals there runs again on every redisplay.
- Read `major-mode`, `local-minor-modes`, `post-command-hook`,
  `after-change-functions`, and `buffer-size` in the affected buffer.

For anything longer than a one-liner, write the form to `tmp/` and evaluate it
with lexical binding. A bare `load` returns `t` rather than the result:

- `emacsclient --eval '(with-temp-buffer (insert-file-contents "tmp/x.el") (eval (read (current-buffer)) t))'`

Benchmark against a copy of the user's buffer, never the buffer itself:

- Font-lock skips buffers whose names start with a space, so name the copy
  `*foo*` and not ` *foo*`.
- To time typing, display the copy with `switch-to-buffer` inside
  `save-window-excursion`, then loop over `(insert "x")`,
  `(run-hooks 'post-command-hook)`, and `(redisplay t)`.
- For a magit commit buffer, copy `COMMIT_EDITMSG` into a throwaway repo under
  `tmp/` and open it with `find-file-noselect`, which runs the full git-commit
  setup. These buffers block killing through a buffer-local
  `kill-buffer-query-functions`; `setq-local` it to nil before `kill-buffer`.

New definitions can be loaded live by evaluating just the changed forms. The
user still has to reopen affected buffers, or restart Emacs, to pick them up.

### Tree-sitter grammars

`bootstrap.sh` builds grammars from the `extra/tree-sitter-*` submodules into
the directory cached in `build/.treesit-dir`. That cache can go stale (it
pointed at `~/.emacs.d/tree-sitter` after the config moved), so refresh it
before building one grammar by hand:

- `bash -c '. scripts/include.sh; set_treesit_dir'`
- `./scripts/install-treesit-grammar.sh markdown-inline markdown tree-sitter-markdown-inline/src`

The library name must match the language symbol Emacs asks for
(`markdown-inline`, not `markdown_inline`). Grammars in
`~/.config/emacs/tree-sitter` take precedence over system ones such as
`/usr/lib/libtree-sitter-*.so` from Arch packages.

### Updating another checkout

To bring a second machine's checkout up to date with pushed changes, run these
from its checkout. Over SSH, wrap them in `bash -lc` if the remote login shell
is zsh, such as on macOS.

1. `git pull --ff-only`
2. `git submodule update --init --depth 1 <path>` for any submodule the pull
   moved
3. Rebuild any grammar whose submodule or bootstrap entry changed
4. `./scripts/native-comp-all.sh`
5. `./scripts/build-tramp-rpc.sh` when `tramp-rpc` was added or upgraded
6. `emacs --script scripts/test-packages.el`

A headless full init (see **Debugging init errors**) installs `:vc` packages the
pull added.

The running Emacs keeps the old code until it restarts. Ask before restarting
it. To restart, first check for unsaved buffers:

- `emacsclient --eval '(seq-filter (lambda (b) (and (buffer-file-name b) (buffer-modified-p b))) (buffer-list))'`

Then restart it the way that machine runs Emacs:

- Linux user service (see `doc/install.md`):
  `systemctl --user restart emacs.service`
- macOS GUI app: quit through a short timer, so `emacsclient` gets its reply
  before Emacs exits, then relaunch the app.
  - `emacsclient --eval '(progn (run-at-time 0.5 nil (function kill-emacs)) t)'`
  - `open -a Emacs`

Confirm the new instance with `emacsclient --eval '(emacs-pid)'`.

## Local checkouts of mwolson projects

This config uses several mwolson-authored packages installed via
`use-package :vc`, plus companion desktop tools for Emacs. The canonical
development checkouts live outside this repo. The preferred workflow for Elisp
libraries is to develop in the `~/devel/projects/` checkout, push changes, then
update the submodule or `:vc` install here. Some libraries have commented-out
`add-to-list 'load-path` blocks in `init/shared-init.el` to make it easy to test
the local checkout directly.

| Project                 | Local checkout                              | Used in                                                     | Local-dev shortcut in shared-init |
| ----------------------- | ------------------------------------------- | ----------------------------------------------------------- | --------------------------------- |
| eglot-python-preset     | `~/devel/projects/eglot-python-preset/`     | `init/shared-init.el`                                       | yes (commented `load-path`)       |
| eglot-typescript-preset | `~/devel/projects/eglot-typescript-preset/` | `init/shared-init.el`                                       | yes (commented `load-path`)       |
| emacs-url-handler       | `~/devel/projects/emacs-url-handler/`       | `init/shared-init.el` (`emacs-url`) + OS `emacs://` handler | yes (commented `load-path`)       |
| tramp-url-handler       | `~/devel/projects/tramp-url-handler/`       | `init/shared-init.el` (`tramp-url`) + OS `tramp://` handler | yes (commented `load-path`)       |
| vcupp                   | `~/devel/projects/vcupp/`                   | `init/early-shared-init.el`                                 | no                                |

Other mwolson Emacs projects in `~/devel/projects/` that are not currently used
in this config: `gptel-fn-complete`.

## Gotchas

### Markdown modes

Markdown files and magit commit messages use the built-in `markdown-ts-mode`.
The `markdown-mode` package stays installed because eglot renders hover docs
with `gfm-view-mode`.

- `markdown-ts-mode` declares `markdown-mode` as an extra parent, so
  `(derived-mode-p 'markdown-mode)` is true in it. `markdown-mode-hook` does not
  run there, though; put hooks on `markdown-ts-mode-hook`.
- `my-git-commit-markdown-mode` limits the markdown parser to the message above
  Git's first comment line. With magit's `--verbose` commit argument, the diff
  below can be megabytes. Do not reintroduce whole-buffer markdown font-lock
  there: markdown-mode's regexes overflowed the regexp stack on such a diff and
  made each keystroke take about 200 ms.
- git-commit's ChangeLog support sets `fill-paragraph-function` to
  `log-edit-fill-entry` after the major mode runs, so a commit mode's own fill
  function never takes effect.

### JSON serialization

When working with JSON serialization issues (especially with LSP
configurations):

- **Test individual components**: Isolate problematic parts by testing JSON
  serialization of individual plists and values to identify the exact issue.

- **Use plists for JSON objects**: `json-serialize` can't handle lists
  containing other lists, but can handle plists:

  ```elisp
  ;; This fails:
  :args '("my-key-1" ("my-key-2" ("--format=unix" "--quiet" "%file")))

  ;; This works:
  :args '(:my-key-1 (:my-key-2 ["--format=unix" "--quiet" "%file"]))
  ```

- **Use vectors for JSON arrays**: `json-serialize` can't handle lists
  containing strings, but can handle vectors:

  ```elisp
  ;; This fails:
  :args '("--format=unix" "--quiet" "%file")

  ;; This works:
  :args ["--format=unix" "--quiet" "%file"]
  ```

- **Keyword vs string handling**: `json-serialize` expects keyword keys in
  plists, but values must be strings. When converting between formats, ensure
  proper type conversion:

  ```elisp
  ;; Convert keywords to strings for values:
  (substring (symbol-name key) 1)  ; Remove leading :
  ```

- **Incremental testing**: Build up the JSON structure piece by piece to isolate
  where serialization fails.

### Deprecated macros

- **`when-let` and `if-let`**: These are deprecated in favor of `when-let*` and
  `if-let*`. Always use the starred versions.

### Compile-time vs runtime evaluation

When silencing byte-compilation warnings about unknown functions or variables,
prefer `eval-when-compile` with `require` over `declare-function` or `defvar`.
This ensures we catch deprecations and API changes during compilation.

Key points about `eval-when-compile` vs `eval-and-compile`:

- Both forms run at compile time even when placed inside a function body
- `eval-when-compile`: runs at compile time only; the return value is baked into
  the compiled code
- `eval-and-compile`: runs at both compile time and runtime

Use cases:

- **Macro expansion**: Use `(eval-when-compile (require 'pkg))` before code that
  uses macros from `pkg`. The macro will expand at compile time. If the code
  also calls functions from `pkg` at runtime, add a separate `(require 'pkg)`.

- **Top-level compile-time checks**: Use `(eval-when-compile (require 'pkg))` at
  the top-level of a file to catch deprecation warnings for packages used in
  `with-eval-after-load` blocks. This also helps compile-angel pick up these
  references for automatic compilation.

- **Function-only calls**: If code only calls functions (no macros), a plain
  `(require 'pkg)` inside the function is sufficient - no compile-time require
  needed.

- **Package initialization**: Use `(eval-and-compile (package-initialize))` or
  similar when the side effects must happen at both compile time and runtime.

- **Settings file**: Load the settings file (which contains package
  customizations) at compile time before requiring packages:

  ```elisp
  (eval-when-compile
    (load (concat my-emacs-path "init/settings") nil t)
    (require 'some-package))
  ```

- **Functions not in ELPA packages**: Use `declare-function` for functions from
  packages that aren't installed via ELPA and have compile-time issues:
  ```elisp
  (declare-function my-fn "my-package")
  ```

### Customize type validation warnings

Rarely, some packages define defcustoms with types like `(repeat function)` but
use default values containing symbols for packages that do not match the type
due to not being loaded (e.g., `evil-goto-line`). When using `setopt` with such
variables, the customize system validates the value and warns if any symbols
aren't recognized as functions.

To avoid these spurious warnings, use `setq` instead of `setopt` for such
variables, with a comment explaining why:

```elisp
;; Use setq instead of setopt: pkg's defcustom type is (repeat function),
;; but its default includes symbols for packages not always loaded.
(setq pkg-some-variable modified-value)
```
