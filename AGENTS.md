# AGENTS.md

Notes for coding agents that work on el-mutante.el itself. To use el-mutante in another project, read `skills/el-mutante/SKILL.md`.

## Commands

- `make deps` installs package-lint, pkg-info and buttercup into `.elpa/`.
- `make test` runs the ERT suite (`test/*-tests.el`). Its whole-run tests start worker Emacs processes on the fixtures in `test/fixtures/`.
- `make mutate` runs el-mutante on its own mutant maker.
- `make lint` runs package-lint and checkdoc, `make check-compile` byte-compiles with warnings as errors, and `make melpazoid` runs the checks a MELPA reviewer runs.
- Every target starts Emacs with `--init-directory .sandbox`. Do the same for any Emacs you start: `-Q` and `--batch` alone still write into `~/.emacs.d`.

## Rules

- Terms come from PIT, Stryker, mutmut and cargo-mutants: the outcomes killed, survived, no-coverage, timeout and unviable, Stryker's score, cargo-mutants' exit codes. A new term needs a reason none of theirs fits.
- buttercup is optional. The worker reaches its structs through slot offsets and needs nothing of buttercup at compile time.
- buttercup, and ERT on Emacs 29, catch a failed test through `debugger`. A `condition-case` around a test run needs `debug` among its conditions, or it swallows the failure.
- buttercup cannot run inside an ERT test: ERT takes its failure signal. Test buttercup behavior through a worker on a fixture.
- Each fixture defun exists to give one outcome, and the fixture's Commentary says which.
- CI runs Emacs 29.4 and 31.1. `make lint` turns on checkdoc's verb check, which Emacs 29 and 30 run by default and 31 does not.
- The examples in README.org come from real runs. Rerun an example when a change alters what it shows.
- Every change gets a test and an entry under Unreleased in changelog.org.
