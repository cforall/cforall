# Cforall Test Suite

This folder holds the regression tests for `cfa-cc`, together with the runner
(`test.py` + `pybin/`) and the build rules (`Makefile.am`) that compile them.

Each test is a program, or a compiler invocation, whose output is compared to
a stored expected-output file. A test passes when the output matches exactly.


## Running the tests

Run tests from the **build** tree's `tests/` directory. If you configured in
a separate build directory (`build$ ../cfa-cc/configure`), that is
`build/tests/`. If you configured in-tree (`cfa-cc$ ./configure`), it is this
folder, so `./test.py` and `make` work right here.

From here on, this document shows paths for a separate build tree named
`build/`. If you configured in-tree, read `build/` as `cfa-cc/`.

`configure` sets up `build/tests/` as follows:

- `build/tests/Makefile` is generated from `Makefile.am`.
- `build/tests/config.py` is generated from `config.py.in`. It records the
  source dir, build dir, host arch and whether distcc is available.
- In a separate build tree, `build/tests/test.py` is a symlink back to the
  `test.py` in this folder.

The runner looks for `config.py` next to the `test.py` path it was launched
from. Launch it from the build tree, not through some other path.

### Through make

| Command                                | Effect                                          |
|----------------------------------------|-------------------------------------------------|
| `make` (or `make tests`)               | run every test (same as `test.py --all`)        |
| `make quick`                           | run a small smoke-test subset (listed in var `$(quick_test)`)    |
| `make concurrency`                     | run everything under folder `concurrency/`      |
| `make list`                            | list the tests                                  |
| `make help`                            | print the above, with options                   |
| `make check` (top-level build dir)     | same as `make tests` here                       |

These targets accept the make variables `debug=yes|no`, `installed=yes|no`,
`arch=...`, `timeout=N`, `global-timeout=N` and `archive-errors=DIR`. They
pass them on to `test.py` as the matching options. Use `make -jN` for
parallelism: `test.py` joins make's jobserver. Don't pass `-j` to `test.py`
when make calls it.

### Directly

`./test.py` gives finer control. Run `./test.py --help` for the full list of
options. In summary:

- **Choosing tests.** Name tests explicitly (e.g. `concurrency/preempt`), use
  `--all`, or use `-I dir` / `-E dir` to include or exclude by path prefix.
  `--list` prints the tests without running them.
- **Build configuration.** `--debug`, `--install` and `--arch` each accept a
  comma-separated list. The runner runs the whole selection once for every
  combination. `--continue` decides whether it carries on after a
  combination fails.
- **Execution.** Use `-j` for parallel jobs. `--timeout` limits each test and
  `--global-timeout` limits the whole run. `--timeout-with-gdb` leaves a hung
  test running and prints its pid instead of killing it. `--dry-run` prints
  the commands without running them.
- **Diagnostics.** `--archive-errors DIR` saves the core dump and executable
  of tests that crash. `--invariant` passes `--invariant` through to the
  compiler.
- **Maintenance.** `--regenerate-expected` overwrites the expected files with
  the actual output. It also creates expected files for new tests, and works
  with `--arch` for arch-specific results. `--list-comp` (shell completion)
  and `--list-dist` (`make dist`) are for tooling.

A run prints one line per test (`PASSED` / `FAILED with code N` / `TIMEOUT`,
plus compile and run times). On failure it also prints a diff or the error
text. At the end it prints a tally. The exit status is non-zero if any test
failed.


## Anatomy of a test

A test's identity is its **target**: a path relative to this folder with no
extension, such as `raii/dtor-early-exit` or `array-ERR1`.

| File                                     | Role                                                        |
|------------------------------------------|-------------------------------------------------------------|
| `dir/.expect/name.txt`                   | expected output. **Its existence is what makes `dir/name` a test.** |
| `dir/.expect/name.ARCH.txt`              | arch-specific expected output (`ARCH` is one of `x64`, `x86`, `arm64`, `arm32`); run only on that arch |
| `dir/name.cfa`                           | usual source (not required; see custom rules below)          |
| `dir/.in/name.txt`                       | optional; fed to the test's stdin                           |
| `dir/.in/name.*`                         | other inputs the test opens itself, through the `IN_DIR` macro that the default build rule defines |
| `build/tests/dir/.out/name.log`          | actual output (written during the run)                      |
| `build/tests/dir/.err/name.log`          | compiler stderr (written during the run)                    |

Discovery works only from `.expect` files. A `.cfa` file with no expected file
never runs, and an expected file with no way to build it fails with "No rule
to make target".

### Naming conventions

- Use `-ERRn` for a variant that must fail to compile, e.g. `array-ERR1`, or
  `raii/partial-ERR1` built from `raii/partial.cfa` with `-DERR1`. The
  expected file holds the compiler's diagnostics.
- Use `-WRNn` for a variant that must compile with a specific warning, e.g.
  `ctrl-flow/loop_else-WRN1`.
- `exceptions/X-threads` is `exceptions/X.cfa` rebuilt with libcfathread,
  through a pattern rule.
- Helper files that are not tests themselves use other extensions or
  infixes. Examples: `foo.hfa`, `boxed.main.cfa`, `cross-cu.lib.cfa`,
  `dimexpr-match.py`.
- Test names may contain only letters, digits, `_`, `-` and `+`. A target
  must not end in a source extension.


## How a test runs: `test.py` vs. `Makefile`

The work splits cleanly between the two.

**`test.py` decides *what* runs and *whether it passed*.** It:

- discovers tests from the `.expect` files;
- loops over the arch, debug and install combinations;
- schedules tests in parallel and enforces timeouts;
- runs each built program in a temporary directory, with `.in/name.txt` as
  stdin;
- diffs the output against the expected file, reports the results and
  collects core-dump information.

It never compiles anything itself. For each test it runs
`make <target> test=<.err log> DEBUG_FLAGS=... ARCH_FLAGS=... installed=...`.

So make appears twice, with two different kinds of target:

```
# suite target: runs the runner
make quick                             
  `-- ./test.py avl_test operators ...
       |   # test target: only builds
       |-- make avl_test
       |-- make operators
       `-- ...
```

Suite targets (`make`, `make tests`, `make quick`, `make concurrency`) are
how a human starts a run. They build nothing themselves; they just call
`test.py`.

Test targets (`make builtins/sync`) are what `test.py` calls. Run one by
hand and you get only the build product, `build/tests/builtins/sync`. Nothing
runs, nothing is compared with `.expect`, and you get no pass/fail result.

To run a single test, use `./test.py builtins/sync`. Use
`make builtins/sync` only when you are debugging the build of that test.

**`Makefile` decides *how* each target is built.** The contract is: after
`make <target>`, the file `build/tests/<target>` exists. Then:

- If that file is **executable**, `test.py` runs it and compares its output.
- If it is **not executable**, `test.py` compares its contents directly. The
  syntax-only and `-ERRn` rules use this: they copy the compiler's stderr (the
  `${test}` file) into the target. Generated-code tests and
  `array-collections/dimexpr-match` (a Python harness) do the same.
- If **make fails**, the compiler's stderr becomes the output to compare. A
  test that is meant to fail to compile still gets compared.

The Makefile also owns compiler flags. These include the strict and lax
warning sets, `-XCFA --deterministic-out`, debug-path mapping, the
installed-vs-in-tree `cfa` choice, distcc, and per-target flags.


## When you need to edit `Makefile.am`

A typical new test needs **no** Makefile change. Add `dir/name.cfa` and
create its expected output.
Commit both files (and any `.in/` files). The pattern rule `% : %.cfa`
covers the build.

Edit `Makefile.am` when the test:

- **Spans several compile units.** Add the target to `EXTRA_PROGRAMS` and
  define `target_SOURCES`. In variable names, `/` and `-` become `_`. See
  `avl_test` and `array-collections/cross-cu`.
- **Is a variant built from another test's source** (`-ERRn`, `-WRNn`,
  `-DFOO` variants). Write an explicit rule; copy a neighbouring `-ERRn`
  rule.
- **Should only be compiled, or should have its compiler output compared.**
  Add it to `SYNTAX_ONLY_CODE` or `GENERATED_CODE`.
- **Needs extra flags.** Define `target_FLAGSCFA` (compile) or
  `target_FLAGSLD` (link), with `/` and `-` mapped to `_`. Example:
  `gmp_FLAGSLD = -lgmp`.
- **Can't build under `-Wall -Wextra -Werror`.** Add it to one of the
  `WFLAGS_OPT_LAX_*` lists. New tests get the strict flags by default, so
  pick the list that gives the reason.
- **Needs an extra file, such as `foo.hfa`.** This also covers helper `.c`
  files, scripts, and anything else outside the naming patterns. Add it to
  `EXTRA_DIST`. Without that, the test still passes in your checkout but
  breaks in a `make dist` tarball, because the file is never packaged.
  (`dist-hook` already collects each test's expected file, its `.in/` files
  and the `.cfa` sources that make would read; it does not find `#include`d
  headers.)
- **Belongs in `make quick`.** Add it to `quick_test`.

Edits to `test.py` or `pybin/*` need no regeneration step. The build tree's
`test.py` is either a symlink to this folder's copy or, in-tree, that same
file.


## Automake / configure integration

`tests/` is one subdirectory of the project-wide autotools build:

- The top-level `configure.ac` lists `tests/Makefile` in
  `AC_CONFIG_FILES`. It also generates `build/tests/config.py` from
  `cfa-cc/config.py.in`, and links `build/tests/test.py` per `AC_CONFIG_LINKS`.
- Because of this project-wide confuguration, values like `@CFACC@`,
  `@CFACC_INSTALL@` and `@CFA_FLAGS@` are available.
- After editing `Makefile.am`, regenerate. In principle the build tree's
  `Makefile` should do this itself, but that automatic step can silently do
  nothing, so run the steps explicitly:

  ```sh
  cfa-cc$ automake-1.16 --foreign tests/Makefile
  build$  ./config.status tests/Makefile
  ```

- The top-level `make check` / `make installcheck` recurse into `tests` with
  `debug`, `installed` and `arch` forwarded.


## Other folder contents

- `pybin/`: the runner's library. `settings.py` holds the global
  configuration and the arch/debug/install models. `test_run.py` holds the
  `Test` and `TestResult` classes. `tools.py` wraps shell, make, the
  jobserver, diff and core dumps. `print-core.gdb` is the gdb script that
  extracts backtraces.
- `.validate` / `.validate.cfa`: a throwaway target that `test.py` builds
  once per configuration to check that the compiler works before running
  anything.
- `.dummy_hack*`: these exist only to make automake emit C/C++ rules.
- `long_tests.hfa`: included by some concurrency tests (e.g. `preempt`,
  `coroutineYield`). When built with `-DTEST_FOREVER`, those tests run
  forever as stress tests and kick a watchdog. Otherwise they stop after
  their normal iteration count.
