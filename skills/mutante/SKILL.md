---
name: mutante
description: Grade Emacs Lisp tests with mutante, a mutation tester - it changes one form of a defun at a time (< to <=, car to cdr, a dropped form), runs the ERT tests and buttercup specs that call that defun, and reports each change no test fails on. Use after the tests of an Elisp change pass, to check that they would catch a bug in the defuns the change touched; when a project has a mutate target; or when asked for mutation testing, or to grade tests, properties or specs in Elisp.
license: GPL-3.0-or-later
---

# Mutation testing for Emacs Lisp with mutante

mutante makes mutants of the top-level `defun`, `cl-defun` and `define-minor-mode` forms of a file: copies with one small change, such as `<` to `<=`, `car` to `cdr`, or a dropped form. It runs the tests that call the changed defun, and reports the mutant as killed when a test fails and as survived when every test passes. A survivor is a bug the tests let through. To write the tests that kill survivors, use the skills test-check-el (<https://github.com/agzam/test-check.el>) for properties and spec-el (<https://github.com/agzam/spec.el>) for function contracts.

## When to run

Run mutante after the tests of a change pass, on the defuns the change touched. When the tests fail before any mutation, it stops with exit code 4.

## Set up

Install mutante with the project's other test dependencies, in the Makefile or the CI step. It needs Emacs 29.1 or later and no other package:

```elisp
(package-vc-install "https://github.com/agzam/mutante.el")
```

In a batch Emacs started with `--init-directory DIR`, create DIR first: `package-vc-install` records the clone in `projects.eld` there, and fails after the clone when DIR is missing.

Add a `mutate` target that runs mutante in the batch Emacs the tests run in, with the same load path and the same test files:

```make
JOBS ?= 4

mutate: $(ELPA_DIR)
	$(EMACS_BATCH) -L . -L test -l mutante -f mutante-batch-and-exit \
	--jobs $(JOBS) --defuns '$(value DEFUNS)' $(FILE) -- $(TESTS)
```

- `$(TESTS)` lists the files the test target loads. Leave out tests that reach the network or change real data, such as end-to-end tests: each worker runs them once, and again for every mutant of a defun they call.
- `$(value DEFUNS)` keeps the `$` that ends an anchored regexp. `$(DEFUNS)` would expand it away.
- To try mutante without changing the project, put a clone of it on the load path instead: `-L /path/to/mutante.el`.

## Run it on the touched defuns

```sh
make mutate FILE=my-pkg.el DEFUNS='^my-pkg--\(parse\|render\)$'
```

- Files before `--` get mutated. Files after it hold the tests.
- `--defuns` takes a regexp, tested with `string-match-p` against each defun and minor mode name, so `my-pkg-parse` also matches `my-pkg-parse-line`. Anchor it with `^` and `$`. An empty regexp, as when DEFUNS is unset, takes every defun of the file.
- Before any mutant, each worker runs the whole suite once, to time each test and to learn which tests call which defun. That run sets the floor of the run time. In agzam/go-jira.el, whose suite takes about 20 s, one defun (8 mutants) took 39 s with 4 workers and 76 s with 1, and the whole file (280 mutants) took 7.5 min with 4.
- Print only the lines that need action: `make mutate ... 2>&1 | grep -E ': (survived|timeout|no-coverage) |^mutante:'`.

## Read the report

```text
mutante: 8 mutants in emf.el, 1 worker
emf.el:20:3: survived boundary (< n 10) -> (<= n 10) in emf-small-p (2 tests ran)
emf.el:20:3: killed negation (< n 10) -> (>= n 10) in emf-small-p by emf-small
emf.el:37:8: no-coverage number 2 -> 3 in emf-unused
mutante: 8 mutants: 5 killed, 2 survived, 1 no-coverage, 0 timeout, 0 unviable (0:00:00)
mutante: score 62.5% (5 of 8 detected), covered score 71.4%
```

A line gives `file:line:column`, the outcome, the operator family, the original form, the mutant form and the defun; then the test that killed the mutant, or how many tests ran.

| Outcome | Meaning |
| --- | --- |
| killed | A test failed |
| survived | Every test that calls the defun passed |
| no-coverage | No test calls the defun |
| timeout | The tests ran past the mutant's time limit |
| unviable | The changed defun failed to macroexpand or evaluate |

- The score is the share of killed and timed-out mutants among all but the unviable ones. The covered score leaves out the no-coverage mutants.
- The exit code is 0 when every mutant was detected, 2 when one survived or had no coverage, 3 when one timed out and none survived, 4 when the tests failed before any mutation, and 1 when mutante could not run. Exit code 2 is the usual result of a run, not a failure of the command, though make reports it as `Error 2`.

## Sort the survivors

| Kind | How to tell | What to do |
| --- | --- | --- |
| equivalent | No input gives the original and the mutant different results | Name it in the reply, with the reason |
| missing case | An input tells them apart, and no test passes it | Add a test with that input |
| weak assertion | A test passes that input but checks too little of the result | Check more of the result |

Examples from real runs:

- Equivalent: 32 of the 67 survivors in agzam/go-jira.el's go-jira-markup.el. Among them: the tag in a placeholder that the code swaps back after pandoc runs, a first value the code always overwrites, and `t` to `nil` on the LITERAL argument of a `replace-regexp-in-string` whose replacement holds no backslash.
- Missing case: in go-jira-markup.el, `(and jira-text (not (string-empty-p jira-text)))` to `(or jira-text ...)` survived, since no test passed nil or `""`.
- Weak assertion: about 80 survivors in agzam/prisma.el's Org parser changed only the `:start` and `:end` positions of nodes. The property checked only `0 <= start <= end <= length`. A property that the text between a node's positions parses back to that node kills them.
- Dead code: a dropped form survives because nothing needs it. In go-jira-markup.el, a step that kept pandoc from reading `my_variable` as a subscript survived its removal: an option line the code adds already does that. Report such a form; do not delete it unasked.

## Kill a survivor

1. Compare the original and the mutant form on the reported line. Find an input for which they return different values, or leave different buffer text or state. When no such input exists, the mutant is equivalent.
2. Write a test with that input. It must pass on the original code.
3. Run mutante again on that defun, and check that the mutant now shows as killed.

Tests at 3 and 30 leave `(< n 10)` to `(<= n 10)` and `10` to `11` alive. One test at the boundary kills both:

```elisp
(ert-deftest emf-small-boundary ()
  (should (emf-small-p 9))
  (should-not (emf-small-p 10)))
```

```text
emf.el:20:3: killed boundary (< n 10) -> (<= n 10) in emf-small-p by emf-small-boundary
emf.el:20:8: killed number 10 -> 11 in emf-small-p by emf-small-boundary
```

A property kills a mutant only when it draws an input that tells the two apart. A 5-trial property over `(gen/choose -5 5)` killed `(< n 0)` to `(<= n 0)` with seeds 2, 3 and 5, and missed it with seeds 1 and 4: only 0 tells them apart. Add such a boundary as an example test next to the property, rather than change the seed or the trial count until the mutant dies.

## Traps

- The tests must pass unmutated. Otherwise mutante prints `the tests fail before any mutation: TEST` and exits with 4.
- State outlives a test. A worker runs every test and every mutant in one Emacs, so a value cached in a variable during the whole-suite run answers in place of the mutated defun. In a real run, all three mutants of a defun whose result went into a `defvar` cache survived tests that checked that result exactly. Binding the cache in each test, `(let ((my-cache nil)) ...)`, killed all three.
- A call from a buttercup `before-all` counts as a call from every spec of its suite. Those specs run for every mutant of the called defun, but they kill only what they check: in mutante's own fixture, every mutant of a defun called only from a `before-all` survived.
- A test-check property that names no `:seed` gets seed 1 under mutante, and `--seed N` changes it. So every mutant meets the same values, and a run repeats. A property with its own seed keeps it.
- Results depend on the programs the code calls. In go-jira-markup.el, a step that turns `{code:example}` into `{noformat}` survived with pandoc 3.14, which writes `{noformat}` itself, while pandoc 3.6.4 in CI needs it. Such a survivor is not equivalent: name the version in the reply.
- A timeout counts as detected. A mutant's limit is `--timeout-factor` (3) times the baseline seconds of its tests, plus `--timeout-constant` (5). In go-jira-markup.el, 4 of 280 mutants timed out: a regexp emptied to `""` in a `while (string-match ...)` loop, a dropped `setq` that moved the search on, and two more that timed out again when rerun with `--timeout-constant 120`.
- Only top-level `defun`, `cl-defun` and `define-minor-mode` forms get mutants, and a minor mode only in its body: no macros, `defsubst`, `cl-defmethod`, `define-derived-mode`, or defuns nested in other forms. Quoted data, `rx` forms, and the keywords, variables and patterns of a `cl-loop` get none either.

## Report

In the reply, give the score for the touched defuns and name each survivor you left, with its kind and the reason. When mutante misbehaves or its output misleads, say so, with the command and the output line.
