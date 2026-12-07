;;; el-mutante.el --- Mutation testing for Emacs Lisp -*- lexical-binding: t; -*-
;;
;; Copyright (C) 2026 Ag Ibragimov
;;
;; Author: Ag Ibragimov <agzam.ibragimov@gmail.com>
;; Assisted-by: ECA:claude-opus-5-5
;; Maintainer: Ag Ibragimov <agzam.ibragimov@gmail.com>
;; Created: December 07, 2026
;; Version: 0.1.0
;; Keywords: lisp tools
;; Homepage: https://github.com/agzam/el-mutante.el
;; Package-Requires: ((emacs "29.1"))
;;
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; This file is not part of GNU Emacs.
;;
;;; Commentary:
;;
;; Grades a test suite by the bugs it catches: el-mutante changes one
;; form in a defun at a time, runs the ERT or buttercup tests that call
;; that defun, and reports each change no test failed on.
;;
;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'el-mutante-mutate)
(require 'el-mutante-worker)

(defgroup el-mutante nil
  "Mutation testing for Emacs Lisp."
  :group 'lisp
  :prefix "el-mutante-")

(defcustom el-mutante-jobs 1
  "How many worker Emacs processes run mutants at once."
  :type 'natnum)

(defcustom el-mutante-timeout-factor 3.0
  "A mutant's time limit is this times its tests' baseline time, plus a constant.
`el-mutante-timeout-constant' is the constant."
  :type 'number)

(defcustom el-mutante-timeout-constant 5.0
  "Seconds added to every mutant's time limit."
  :type 'number)

(defcustom el-mutante-seed 1
  "The seed a test-check property gets when its call names none.
Every mutant then meets the same generated values."
  :type 'integer)

(cl-defstruct (el-mutante--run (:constructor el-mutante--run-create) (:copier nil))
  "The state of one run: mutants, workers, results."
  mutants options prefix printer queue results workers failure baseline-failed)

(cl-defstruct (el-mutante--worker (:constructor el-mutante--worker-create) (:copier nil))
  "One worker Emacs, the mutant it runs, and the last lines it printed."
  process (output "") index deadline ready stopping log)

;;;; Reports

(defun el-mutante--show (form)
  "Return FORM printed short, on one line."
  (let ((print-length 4)
        (print-level 3)
        (print-escape-newlines t))
    (truncate-string-to-width (prin1-to-string form) 80 nil nil "...")))

(defun el-mutante--line (mutant result)
  "Return the report line of MUTANT and its RESULT plist."
  (format "%s:%d:%d: %s %s %s -> %s in %s%s"
          (file-relative-name (el-mutante-mutant-file mutant))
          (el-mutante-mutant-line mutant)
          (1+ (el-mutante-mutant-column mutant))
          (plist-get result :outcome)
          (el-mutante-mutant-operator mutant)
          (el-mutante--show (el-mutante-mutant-original mutant))
          (el-mutante--show (el-mutante-mutant-mutant mutant))
          (el-mutante-mutant-defun mutant)
          (pcase (plist-get result :outcome)
            ('killed (format " by %s" (plist-get result :by)))
            ('survived (format " (%d tests ran)" (plist-get result :tests)))
            ('unviable (format ": %s" (plist-get result :error)))
            (_ ""))))

(defun el-mutante--count (results outcome)
  "Return how many of RESULTS, (MUTANT . RESULT) pairs, have OUTCOME."
  (seq-count (lambda (pair) (eq (plist-get (cdr pair) :outcome) outcome)) results))

(defun el-mutante--summary (results seconds)
  "Return the summary lines of RESULTS, a run that took SECONDS."
  (let* ((counts (mapcar (lambda (o) (cons o (el-mutante--count results o)))
                         '(killed survived no-coverage timeout unviable)))
         (detected (+ (alist-get 'killed counts) (alist-get 'timeout counts)))
         (valid (+ detected (alist-get 'survived counts) (alist-get 'no-coverage counts)))
         (covered (+ detected (alist-get 'survived counts))))
    (list (format "el-mutante: %d mutants: %s (%s)" (length results)
                  (mapconcat (lambda (c) (format "%d %s" (cdr c) (car c))) counts ", ")
                  (format-seconds "%h:%02m:%02s" seconds))
          (format "el-mutante: score %s (%d of %d detected), covered score %s"
                  (el-mutante--percent detected valid) detected valid
                  (el-mutante--percent detected covered)))))

(defun el-mutante--percent (part whole)
  "Return PART of WHOLE as a percentage string, or \"n/a\" for an empty WHOLE."
  (if (zerop whole) "n/a" (format "%.1f%%" (/ (* 100.0 part) whole))))

(defun el-mutante-exit-code (outcome)
  "Return the exit code of OUTCOME, the plist that `el-mutante-run' gives back.
4: the tests failed before any mutation; 1: el-mutante could not run;
2: a mutant survived or no test calls its defun; 3: a mutant timed out."
  (let ((results (plist-get outcome :results)))
    (cond ((plist-get outcome :baseline-failed) 4)
          ((plist-get outcome :failure) 1)
          ((seq-some (lambda (p) (memq (plist-get (cdr p) :outcome) '(survived no-coverage)))
                     results)
           2)
          ((seq-some (lambda (p) (eq (plist-get (cdr p) :outcome) 'timeout)) results) 3)
          (t 0))))

;;;; Workers

(defun el-mutante--worker-args (options)
  "Return the command-line arguments that pass OPTIONS to a worker."
  (append (list "--operators" (mapconcat #'symbol-name (plist-get options :operators) ",")
                "--seed" (number-to-string (plist-get options :seed)))
          (when-let* ((defuns (plist-get options :defuns)))
            (list "--defuns" defuns))
          (mapcar #'expand-file-name (plist-get options :files))
          (cons "--" (mapcar #'expand-file-name (plist-get options :tests)))))

(defun el-mutante--start-worker (run)
  "Start one more worker Emacs for RUN."
  (let* ((worker (el-mutante--worker-create))
         (process (make-process
                   :name "el-mutante-worker"
                   :command (append (el-mutante--run-prefix run)
                                    (list "-f" "el-mutante-worker-main")
                                    (el-mutante--worker-args (el-mutante--run-options run)))
                   :connection-type 'pipe
                   :noquery t
                   :filter (lambda (_process string) (el-mutante--receive run worker string))
                   :sentinel (lambda (_process _event) (el-mutante--worker-exited run worker)))))
    (setf (el-mutante--worker-process worker) process
          (el-mutante--run-workers run) (cons worker (el-mutante--run-workers run)))))

(defun el-mutante--receive (run worker string)
  "Handle STRING, output from WORKER of RUN, a line at a time.
Lines without the protocol prefix are the suite's own output: the last
twenty stay in the worker's log."
  (let* ((lines (split-string (concat (el-mutante--worker-output worker) string) "\n")))
    (setf (el-mutante--worker-output worker) (car (last lines)))
    (dolist (line (butlast lines))
      (if-let* ((at (string-search "el-mutante> " line)))
          (el-mutante--handle run worker (read (substring line (+ at 12))))
        (setf (el-mutante--worker-log worker)
              (seq-take (cons line (el-mutante--worker-log worker)) 20))))))

(defun el-mutante--handle (run worker message)
  "Act on MESSAGE, a plist from WORKER of RUN."
  (pcase message
    (`(:ready ,count . ,_)
     (if (= count (length (el-mutante--run-mutants run)))
         (progn (setf (el-mutante--worker-ready worker) t)
                (el-mutante--assign run worker))
       (el-mutante--fail run (format "a worker made %d mutants, not %d" count
                                     (length (el-mutante--run-mutants run))))))
    (`(:start ,_index :expected ,seconds)
     (setf (el-mutante--worker-deadline worker)
           (+ (float-time) (el-mutante--limit run seconds))))
    (`(:result ,index . ,result)
     (el-mutante--record run index result)
     (setf (el-mutante--worker-index worker) nil
           (el-mutante--worker-deadline worker) nil)
     (el-mutante--assign run worker))
    (`(:baseline-failed ,test)
     (setf (el-mutante--run-baseline-failed run) t)
     (el-mutante--fail run (format "the tests fail before any mutation: %s" test)))
    (`(:error ,text) (el-mutante--fail run (format "a worker failed: %s" text)))))

(defun el-mutante--limit (run seconds)
  "Return the time limit of a mutant whose test run took SECONDS in RUN's baseline."
  (let ((options (el-mutante--run-options run)))
    (+ (* (plist-get options :timeout-factor) seconds)
       (plist-get options :timeout-constant))))

(defun el-mutante--assign (run worker)
  "Give WORKER of RUN the next mutant, or let it go when none is left."
  (if-let* ((index (car (el-mutante--run-queue run))))
      (progn
        (setf (el-mutante--run-queue run) (cdr (el-mutante--run-queue run))
              (el-mutante--worker-index worker) index
              (el-mutante--worker-deadline worker) (+ (float-time) (el-mutante--limit run 0)))
        (process-send-string (el-mutante--worker-process worker) (format "%d\n" index)))
    (el-mutante--stop-worker worker)))

(defun el-mutante--stop-worker (worker)
  "Ask WORKER to quit."
  (setf (el-mutante--worker-stopping worker) t)
  (when (process-live-p (el-mutante--worker-process worker))
    (process-send-string (el-mutante--worker-process worker) "quit\n")))

(defun el-mutante--kill-worker (worker)
  "Kill WORKER's Emacs now."
  (setf (el-mutante--worker-stopping worker) t)
  (delete-process (el-mutante--worker-process worker)))

(defun el-mutante--worker-exited (run worker)
  "Handle the end of WORKER's Emacs in RUN."
  (let ((process (el-mutante--worker-process worker)))
    (unless (process-live-p process)
      (setf (el-mutante--run-workers run) (delq worker (el-mutante--run-workers run)))
      (cond
       ((el-mutante--worker-stopping worker) nil)
       ((el-mutante--worker-index worker)
        (el-mutante--record run (el-mutante--worker-index worker)
                            (list :outcome 'killed :by "the worker Emacs exiting"))
        (el-mutante--respawn run))
       ((not (el-mutante--run-failure run))
        (el-mutante--fail run (format "a worker exited before it was ready:\n%s"
                                      (string-join (reverse (el-mutante--worker-log worker))
                                                   "\n"))))))))

(defun el-mutante--respawn (run)
  "Start a worker in place of one that ended, while RUN has mutants left."
  (when (and (el-mutante--run-queue run) (not (el-mutante--run-failure run)))
    (el-mutante--start-worker run)))

(defun el-mutante--check-deadlines (run)
  "Time out every worker of RUN past its mutant's deadline."
  (dolist (worker (copy-sequence (el-mutante--run-workers run)))
    (when-let* ((deadline (el-mutante--worker-deadline worker))
                (index (el-mutante--worker-index worker)))
      (when (< deadline (float-time))
        (el-mutante--kill-worker worker)
        (el-mutante--record run index (list :outcome 'timeout))
        (el-mutante--respawn run)))))

(defun el-mutante--record (run index result)
  "Store RESULT for mutant INDEX of RUN and print its line."
  (let ((mutant (aref (el-mutante--run-mutants run) index)))
    (puthash index result (el-mutante--run-results run))
    (funcall (el-mutante--run-printer run) (el-mutante--line mutant result))))

(defun el-mutante--fail (run text)
  "End RUN early because of TEXT."
  (unless (el-mutante--run-failure run)
    (setf (el-mutante--run-failure run) text)
    (funcall (el-mutante--run-printer run) (concat "el-mutante: " text))))

(defun el-mutante--finished-p (run)
  "Return non-nil when RUN has every result, or failed."
  (or (el-mutante--run-failure run)
      (= (hash-table-count (el-mutante--run-results run))
         (length (el-mutante--run-mutants run)))))

;;;; Running

(defun el-mutante--command-line-prefix ()
  "Return the worker command made from this batch Emacs's arguments, or nil.
It repeats this Emacs's arguments up to -f el-mutante-batch-and-exit."
  (let* ((args (cdr command-line-args))
         (at (seq-position args "el-mutante-batch-and-exit")))
    (when (and noninteractive at (member (nth (1- at) args) '("-f" "--funcall")))
      (append (list (expand-file-name invocation-name invocation-directory)
                    "-Q" "--batch" "--init-directory" user-emacs-directory)
              (seq-take args (1- at))))))

(defun el-mutante--load-path-prefix (directory)
  "Return a batch Emacs command with this `load-path'.
DIRECTORY becomes the worker's `user-emacs-directory'."
  (append (list (expand-file-name invocation-name invocation-directory)
                "-Q" "--batch" "--init-directory" directory)
          (seq-mapcat (lambda (dir) (list "-L" dir)) (reverse load-path))
          (list "-l" "el-mutante")))

(defun el-mutante--options (files test-files options)
  "Return OPTIONS for FILES and TEST-FILES with every default filled in."
  (let ((operators (or (plist-get options :operators) el-mutante-operators)))
    (when-let* ((unknown (seq-difference operators el-mutante-operators)))
      (error "El-mutante: unknown operators %s; known: %s" unknown el-mutante-operators))
    (append (list :files files :tests test-files :operators operators
                  :jobs (max 1 (or (plist-get options :jobs) el-mutante-jobs))
                  :seed (or (plist-get options :seed) el-mutante-seed)
                  :timeout-factor (or (plist-get options :timeout-factor) el-mutante-timeout-factor)
                  :timeout-constant (or (plist-get options :timeout-constant)
                                        el-mutante-timeout-constant))
            options)))

(defun el-mutante-run (files test-files &rest options)
  "Mutate the defuns of FILES and run the suite in TEST-FILES on each mutant.
OPTIONS: :operators, :defuns (a regexp), :jobs, :seed, :timeout-factor,
:timeout-constant, :prefix (the worker command) and :printer (a function
of one line).  Return a plist with :results, (MUTANT . RESULT) pairs."
  (let* ((options (el-mutante--options files test-files options))
         (scratch (unless (plist-get options :prefix) (make-temp-file "el-mutante-" t)))
         (mutants (vconcat (seq-mapcat (lambda (file)
                                         (el-mutante-file-mutants file (plist-get options :operators)
                                                                  (plist-get options :defuns)))
                                       files)))
         (run (el-mutante--run-create
               :mutants mutants :options options
               :prefix (or (plist-get options :prefix) (el-mutante--load-path-prefix scratch))
               :printer (or (plist-get options :printer) #'el-mutante--print)
               :queue (number-sequence 0 (1- (length mutants)))
               :results (make-hash-table)))
         (start (float-time)))
    (funcall (el-mutante--run-printer run)
             (format "el-mutante: %d mutants in %s, %d worker%s" (length mutants)
                     (mapconcat #'file-relative-name files ", ") (plist-get options :jobs)
                     (if (= 1 (plist-get options :jobs)) "" "s")))
    (unwind-protect
        (when (< 0 (length mutants))
          (dotimes (_ (min (plist-get options :jobs) (length mutants)))
            (el-mutante--start-worker run))
          ;; Waits on worker processes: there is no sequence to map over.
          (while (not (el-mutante--finished-p run))
            (accept-process-output nil 0.05)
            (el-mutante--check-deadlines run)))
      (mapc #'el-mutante--kill-worker (el-mutante--run-workers run))
      (when scratch (delete-directory scratch t)))
    (let ((results (seq-keep (lambda (index)
                               (when-let* ((result (gethash index (el-mutante--run-results run))))
                                 (cons (aref mutants index) result)))
                             (number-sequence 0 (1- (length mutants))))))
      (unless (el-mutante--run-failure run)
        (mapc (el-mutante--run-printer run) (el-mutante--summary results (- (float-time) start))))
      (list :results results
            :failure (el-mutante--run-failure run)
            :baseline-failed (el-mutante--run-baseline-failed run)))))

(defun el-mutante--print (line)
  "Print LINE on stdout in batch mode, as a message otherwise.
`princ' would hold the lines back while stdout is a pipe."
  (if noninteractive
      (send-string-to-terminal (concat line "\n"))
    (message "%s" line)))

;;;###autoload
(defun el-mutante-batch-and-exit ()
  "Run el-mutante on the command line and exit with its status.
Arguments: [--jobs N] [--operators A,B] [--defuns REGEXP] [--seed N]
\[--timeout-factor F] [--timeout-constant S] FILE... -- TEST-FILE..."
  (let* ((options (el-mutante--parse-args command-line-args-left))
         (prefix (el-mutante--command-line-prefix)))
    (setq command-line-args-left nil)
    (kill-emacs
     (condition-case err
         (el-mutante-exit-code
          (apply #'el-mutante-run (plist-get options :files) (plist-get options :tests)
                 :prefix prefix options))
       (error (el-mutante--print (error-message-string err)) 1)))))

(provide 'el-mutante)
;;; el-mutante.el ends here
