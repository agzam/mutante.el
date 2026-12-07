;;; el-mutante-worker.el --- Run mutants inside the test Emacs -*- lexical-binding: t; -*-
;;
;; Copyright (C) 2026 Ag Ibragimov
;;
;; Author: Ag Ibragimov <agzam.ibragimov@gmail.com>
;; Assisted-by: ECA:claude-opus-5-5
;; Maintainer: Ag Ibragimov <agzam.ibragimov@gmail.com>
;; Homepage: https://github.com/agzam/el-mutante.el
;;
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; This file is not part of GNU Emacs.
;;
;;; Commentary:
;;
;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'seq)
(require 'subr-x)
(require 'el-mutante-mutate)

;; buttercup is optional: the worker drives it only when the suite loads it.
(defvar buttercup-suites)
(defvar buttercup-reporter)
(declare-function buttercup-run "buttercup")
(declare-function buttercup-spec-full-name "buttercup")

(defvar el-mutante--test nil
  "The test running now: an ERT test name or a buttercup spec.")

(defvar el-mutante--test-start nil
  "The `float-time' at which `el-mutante--test' started.")

(defvar el-mutante--suites nil
  "The buttercup suites running now, innermost first.")

(defvar el-mutante--durations nil
  "A hash table from test to its baseline seconds.")

(defvar el-mutante--timing nil
  "Non-nil while the baseline runs, so that each test gets timed.")

(defvar el-mutante--coverage nil
  "A hash table from defun name to a hash table of the tests that call it.")

;;;; Protocol

(defun el-mutante--send (message)
  "Print MESSAGE, a plist, on a line of its own for the parent to read."
  (let ((print-escape-newlines t)
        (print-length nil)
        (print-level nil))
    (send-string-to-terminal (concat "el-mutante> " (prin1-to-string message) "\n"))))

(defun el-mutante--read-command ()
  "Return the next command from stdin: a mutant index, or `quit'."
  (condition-case nil
      (let ((line (string-trim (read-from-minibuffer ""))))
        (if (string-match-p "\\`[0-9]+\\'" line) (string-to-number line) 'quit))
    (error 'quit)))

;;;; Tests and their events

;; buttercup's struct accessors and setters exist only once buttercup loads,
;; so slots go through their offsets in the record.
(defun el-mutante--slot (slot object)
  "Return SLOT of OBJECT, a buttercup suite or spec."
  (aref object (cl-struct-slot-offset (type-of object) slot)))

(defun el-mutante--set-slot (slot object value)
  "Set SLOT of OBJECT, a buttercup suite or spec, to VALUE."
  (aset object (cl-struct-slot-offset (type-of object) slot) value))

(defun el-mutante--spec-p (object)
  "Return non-nil when OBJECT is a buttercup spec."
  (and (recordp object) (eq (type-of object) 'buttercup-spec)))

(defun el-mutante--specs (suites)
  "Return every buttercup spec under SUITES, in order."
  (seq-mapcat (lambda (sos)
                (if (el-mutante--spec-p sos)
                    (list sos)
                  (el-mutante--specs (el-mutante--slot 'children sos))))
              suites))

(defun el-mutante--test-name (test)
  "Return the name of TEST for a report."
  (if (symbolp test) (symbol-name test) (buttercup-spec-full-name test)))

(defun el-mutante--started (test)
  "Note that TEST started."
  (setq el-mutante--test test
        el-mutante--test-start (float-time)))

(defun el-mutante--ended ()
  "Note the end of the current test, and time it during the baseline."
  (when el-mutante--timing
    (puthash el-mutante--test (- (float-time) el-mutante--test-start) el-mutante--durations))
  (setq el-mutante--test nil))

(defun el-mutante--ert-listener (event &rest args)
  "Follow the ERT EVENT with ARGS; throw the name of the first failed test."
  (pcase event
    ('test-started (el-mutante--started (ert-test-name (nth 1 args))))
    ('test-ended
     (el-mutante--ended)
     (unless (ert-test-result-expected-p (nth 1 args) (nth 2 args))
       (throw 'el-mutante--failed (ert-test-name (nth 1 args)))))))

(defvar el-mutante--pruned nil
  "The copied suites a mutant's run goes through; nil while the baseline runs.")

(defun el-mutante--buttercup-reporter (event arg)
  "Follow the buttercup EVENT about ARG, a suite or a spec."
  (pcase event
    ('suite-started (setq el-mutante--suites (cons arg el-mutante--suites)))
    ('suite-done (setq el-mutante--suites (cdr el-mutante--suites)))
    ('spec-started (el-mutante--started arg))
    ('spec-done
     (el-mutante--ended)
     (when (and el-mutante--pruned (eq (el-mutante--slot 'status arg) 'failed))
       (el-mutante--cut arg)))))

(defun el-mutante--cut (spec)
  "End the buttercup run in progress after SPEC, its first failure.
Each running suite's list of children loses the part after the running
child, so no later spec runs and every after-all still does.  Only the
lists `el-mutante--prune' built change."
  (named-let up ((child spec) (suites el-mutante--suites))
    (when-let* ((cell (memq child (if suites
                                      (el-mutante--slot 'children (car suites))
                                    el-mutante--pruned))))
      (setcdr cell nil))
    (when suites
      (up (car suites) (cdr suites)))))

(defun el-mutante--reset (suites)
  "Mark every suite and spec under SUITES as not run yet.
A buttercup status only gets worse within a run, so each run starts clean."
  (dolist (sos suites)
    (el-mutante--set-slot 'status sos 'passed)
    (el-mutante--set-slot 'failure-description sos nil)
    (el-mutante--set-slot 'failure-stack sos nil)
    (unless (el-mutante--spec-p sos)
      (el-mutante--reset (el-mutante--slot 'children sos)))))

(defun el-mutante--prune (suites keep)
  "Return copies of SUITES that hold only the specs in KEEP, a hash table."
  (seq-keep (lambda (sos)
              (if (el-mutante--spec-p sos)
                  (and (gethash sos keep) sos)
                (when-let* ((children (el-mutante--prune (el-mutante--slot 'children sos) keep)))
                  (let ((copy (copy-sequence sos)))
                    (el-mutante--set-slot 'children copy children)
                    copy))))
            suites))

(defun el-mutante--run-ert (names)
  "Run the ERT test NAMES in order; return the first failure, or nil."
  (when names
    (catch 'el-mutante--failed
      (ert-run-tests `(member ,@names) #'el-mutante--ert-listener)
      nil)))

(defun el-mutante--run-buttercup (specs)
  "Run the buttercup SPECS, or every spec when SPECS is t.
Return the first spec that fails, or nil."
  (when (and specs (bound-and-true-p buttercup-suites))
    (el-mutante--reset buttercup-suites)
    (let* ((keep (and (listp specs)
                      (let ((table (make-hash-table :test #'eq)))
                        (dolist (spec specs table) (puthash spec t table)))))
           (suites (if keep (el-mutante--prune buttercup-suites keep) buttercup-suites))
           (all (el-mutante--specs suites)))
      (let ((buttercup-suites suites)
            (buttercup-reporter #'el-mutante--buttercup-reporter)
            (el-mutante--suites nil)
            (el-mutante--pruned (and keep suites)))
        (buttercup-run t))
      (seq-find (lambda (spec) (eq (el-mutante--slot 'status spec) 'failed)) all))))

(defun el-mutante--run (chosen)
  "Run CHOSEN, ERT test names and buttercup specs; return the first failure."
  (or (el-mutante--run-ert (seq-filter #'symbolp chosen))
      (el-mutante--run-buttercup (seq-remove #'symbolp chosen))))

;;;; Baseline and coverage

(defun el-mutante--recorder (name)
  "Return an advice that records which test is running when NAME gets called.
A call outside any spec, from a before-all, counts for its suite's specs."
  (lambda (&rest _)
    (dolist (test (cond (el-mutante--test (list el-mutante--test))
                        (el-mutante--suites (el-mutante--specs (list (car el-mutante--suites))))))
      (puthash test t (or (gethash name el-mutante--coverage)
                          (puthash name (make-hash-table :test #'eq) el-mutante--coverage))))))

(defun el-mutante--baseline (names)
  "Run every test once and record which test reaches each of the defuns NAMES.
Return the first test that fails, or nil."
  (setq el-mutante--coverage (make-hash-table :test #'eq)
        el-mutante--durations (make-hash-table :test #'eq))
  (dolist (name names)
    (advice-add name :before (el-mutante--recorder name) '((name . el-mutante-coverage))))
  (unwind-protect
      (let ((el-mutante--timing t))
        (or (el-mutante--run-ert (mapcar #'ert-test-name (ert-select-tests t t)))
            (el-mutante--run-buttercup t)))
    (dolist (name names)
      (advice-remove name 'el-mutante-coverage))))

(defun el-mutante--covering (name)
  "Return every test that reaches the defun NAME, the fastest first."
  (when-let* ((tests (gethash name el-mutante--coverage)))
    (seq-sort-by (lambda (test) (gethash test el-mutante--durations 0)) #'<
                 (hash-table-keys tests))))

(defun el-mutante--seconds (chosen)
  "Return the sum of the baseline seconds of each test in CHOSEN."
  (seq-reduce (lambda (sum test) (+ sum (gethash test el-mutante--durations 0))) chosen 0))

;;;; Mutants

(defun el-mutante--install (mutant)
  "Define the changed defun of MUTANT; return an error message if that fails."
  (condition-case err
      (progn (eval (macroexpand-all (el-mutante-mutant-form mutant))
                   (el-mutante-mutant-lexical mutant))
             nil)
    (error (error-message-string err))))

(defun el-mutante--try (index mutant)
  "Run each test that covers MUTANT, number INDEX; return its result plist."
  (let* ((name (el-mutante-mutant-defun mutant))
         (tests (el-mutante--covering name)))
    (if (null tests)
        (list :outcome 'no-coverage)
      (el-mutante--send (list :start index :expected (el-mutante--seconds tests)))
      (let ((saved (symbol-function name)))
        (unwind-protect
            (if-let* ((err (el-mutante--install mutant)))
                (list :outcome 'unviable :error err)
              (if-let* ((killer (el-mutante--run tests)))
                  (list :outcome 'killed :by (el-mutante--test-name killer))
                (list :outcome 'survived :tests (length tests))))
          (fset name saved))))))

(defconst el-mutante--quick-check 'test-check-quick-check
  "The function every test-check property run goes through.")

(defun el-mutante--seeded (seed)
  "Return an advice giving SEED to a `test-check-quick-check' call without one."
  (lambda (fn num-tests property &rest keys)
    (apply fn num-tests property (if (plist-get keys :seed) keys (append (list :seed seed) keys)))))

;;;; Options

(defconst el-mutante--flags
  '(("--jobs" :jobs integer) ("--operators" :operators symbols)
    ("--defuns" :defuns string) ("--timeout-factor" :timeout-factor number)
    ("--timeout-constant" :timeout-constant number) ("--seed" :seed integer))
  "Command-line flags as (FLAG KEY TYPE).")

(defun el-mutante--option-value (type string)
  "Return STRING, a flag's value, read as TYPE."
  (pcase type
    ((or 'integer 'number)
     (if (string-match-p "\\`-?[0-9.]+\\'" string)
         (string-to-number string)
       (error "El-mutante: %S is not a number" string)))
    ('symbols (mapcar #'intern (split-string string "," t " ")))
    (_ string)))

(defun el-mutante--parse-args (args)
  "Return the options plist that ARGS, command-line strings, give.
Files before \"--\" get mutated; files after it hold the tests."
  (named-let next ((args args) (options nil) (files nil) (tests nil) (after nil))
    (let ((flag (and (not after) (assoc (car args) el-mutante--flags))))
      (cond
       ((null args) (append (list :files (reverse files) :tests (reverse tests)) options))
       ((and (not after) (equal (car args) "--")) (next (cdr args) options files tests t))
       (flag
        (unless (cdr args) (error "El-mutante: %s needs a value" (car args)))
        (next (cddr args)
              (append (list (nth 1 flag) (el-mutante--option-value (nth 2 flag) (cadr args)))
                      options)
              files tests after))
       ((and (not after) (string-prefix-p "--" (car args)))
        (error "El-mutante: unknown option %s" (car args)))
       (after (next (cdr args) options files (cons (car args) tests) after))
       (t (next (cdr args) options (cons (car args) files) tests after))))))

;;;; Serving

(defun el-mutante--serve (options)
  "Load the code and the suite OPTIONS name, then run mutants on request."
  (let ((files (plist-get options :files)))
    (dolist (file files)
      (load (expand-file-name file) nil t t))
    (dolist (file (plist-get options :tests))
      (load (expand-file-name file) nil t))
    (when (fboundp el-mutante--quick-check)
      (advice-add el-mutante--quick-check :around (el-mutante--seeded (plist-get options :seed))))
    (let* ((mutants (vconcat (seq-mapcat (lambda (file)
                                           (el-mutante-file-mutants file (plist-get options :operators)
                                                                    (plist-get options :defuns)))
                                         files)))
           (names (seq-uniq (mapcar #'el-mutante-mutant-defun mutants)))
           (start (float-time)))
      (if-let* ((failed (el-mutante--baseline names)))
          (el-mutante--send (list :baseline-failed (el-mutante--test-name failed)))
        (el-mutante--send (list :ready (length mutants) :seconds (- (float-time) start)))
        ;; Commands arrive on stdin until the parent says quit: no sequence to map.
        (while (let ((command (el-mutante--read-command)))
                 (when (integerp command)
                   (el-mutante--send (append (list :result command)
                                             (el-mutante--try command (aref mutants command))))
                   t)))))))

;;;###autoload
(defun el-mutante-worker-main ()
  "Serve mutants to a parent el-mutante over stdin and stdout.
A worker Emacs runs this with -f, followed by the parent's arguments."
  (let ((options (el-mutante--parse-args command-line-args-left)))
    (setq command-line-args-left nil
          backtrace-on-error-noninteractive nil)
    ;; `debug' keeps the debugger on: buttercup, and ERT on Emacs 29, catch a
    ;; failed test through it, which a plain handler here would bypass.
    (condition-case err
        (el-mutante--serve options)
      ((debug error)
       (el-mutante--send (list :error (error-message-string err)))
       (kill-emacs 1)))
    (kill-emacs 0)))

(provide 'el-mutante-worker)
;;; el-mutante-worker.el ends here
