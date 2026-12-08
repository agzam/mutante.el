;;; mutante.el --- Mutation testing for Emacs Lisp -*- lexical-binding: t; -*-
;;
;; Copyright (C) 2026 Ag Ibragimov
;;
;; Author: Ag Ibragimov <agzam.ibragimov@gmail.com>
;; Assisted-by: ECA:claude-opus-5-5
;; Maintainer: Ag Ibragimov <agzam.ibragimov@gmail.com>
;; Created: December 07, 2026
;; Version: 0.1.0
;; Keywords: lisp tools
;; Homepage: https://github.com/agzam/mutante.el
;; Package-Requires: ((emacs "29.1"))
;;
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; This file is not part of GNU Emacs.
;;
;;; Commentary:
;;
;; Grades a test suite by the bugs it catches: mutante changes one
;; form in a defun at a time, runs the ERT or buttercup tests that call
;; that defun, and reports each change no test failed on.
;;
;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'mutante-mutate)
(require 'mutante-worker)

(defgroup mutante nil
  "Mutation testing for Emacs Lisp."
  :group 'lisp
  :prefix "mutante-")

(defcustom mutante-jobs 1
  "How many worker Emacs processes run mutants at once."
  :type 'natnum)

(defcustom mutante-timeout-factor 3.0
  "A mutant's time limit is this times its tests' baseline time, plus a constant.
`mutante-timeout-constant' is the constant."
  :type 'number)

(defcustom mutante-timeout-constant 5.0
  "Seconds added to every mutant's time limit."
  :type 'number)

(defcustom mutante-seed 1
  "The seed a test-check property gets when its call names none.
Every mutant then meets the same generated values."
  :type 'integer)

(cl-defstruct (mutante--run (:constructor mutante--run-create) (:copier nil))
  "The state of one run: mutants, workers, results."
  mutants options prefix printer queue results workers failure baseline-failed)

(cl-defstruct (mutante--worker (:constructor mutante--worker-create) (:copier nil))
  "One worker Emacs, the mutant it runs, and the last lines it printed."
  process (output "") index deadline ready stopping log)

;;;; Reports

(defun mutante--show (form)
  "Return FORM printed short, on one line."
  (let ((print-length 4)
        (print-level 3)
        (print-escape-newlines t))
    (truncate-string-to-width (prin1-to-string form) 80 nil nil "...")))

(defun mutante--line (mutant result)
  "Return the report line of MUTANT and its RESULT plist."
  (format "%s:%d:%d: %s %s %s -> %s in %s%s"
          (file-relative-name (mutante-mutant-file mutant))
          (mutante-mutant-line mutant)
          (1+ (mutante-mutant-column mutant))
          (plist-get result :outcome)
          (mutante-mutant-operator mutant)
          (mutante--show (mutante-mutant-original mutant))
          (mutante--show (mutante-mutant-mutant mutant))
          (mutante-mutant-defun mutant)
          (pcase (plist-get result :outcome)
            ('killed (format " by %s" (plist-get result :by)))
            ('survived (format " (%d tests ran)" (plist-get result :tests)))
            ('unviable (format ": %s" (plist-get result :error)))
            (_ ""))))

(defun mutante--count (results outcome)
  "Return how many of RESULTS, (MUTANT . RESULT) pairs, have OUTCOME."
  (seq-count (lambda (pair) (eq (plist-get (cdr pair) :outcome) outcome)) results))

(defun mutante--summary (results seconds)
  "Return the summary lines of RESULTS, a run that took SECONDS."
  (let* ((counts (mapcar (lambda (o) (cons o (mutante--count results o)))
                         '(killed survived no-coverage timeout unviable)))
         (detected (+ (alist-get 'killed counts) (alist-get 'timeout counts)))
         (valid (+ detected (alist-get 'survived counts) (alist-get 'no-coverage counts)))
         (covered (+ detected (alist-get 'survived counts))))
    (list (format "mutante: %d mutants: %s (%s)" (length results)
                  (mapconcat (lambda (c) (format "%d %s" (cdr c) (car c))) counts ", ")
                  (format-seconds "%h:%02m:%02s" seconds))
          (format "mutante: score %s (%d of %d detected), covered score %s"
                  (mutante--percent detected valid) detected valid
                  (mutante--percent detected covered)))))

(defun mutante--percent (part whole)
  "Return PART of WHOLE as a percentage string, or \"n/a\" for an empty WHOLE."
  (if (zerop whole) "n/a" (format "%.1f%%" (/ (* 100.0 part) whole))))

(defun mutante-exit-code (outcome)
  "Return the exit code of OUTCOME, the plist that `mutante-run' gives back.
4: the tests failed before any mutation; 1: mutante could not run;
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

(defun mutante--worker-args (options)
  "Return the command-line arguments that pass OPTIONS to a worker."
  (append (list "--operators" (mapconcat #'symbol-name (plist-get options :operators) ",")
                "--seed" (number-to-string (plist-get options :seed)))
          (when-let* ((defuns (plist-get options :defuns)))
            (list "--defuns" defuns))
          (mapcar #'expand-file-name (plist-get options :files))
          (cons "--" (mapcar #'expand-file-name (plist-get options :tests)))))

(defun mutante--start-worker (run)
  "Start one more worker Emacs for RUN."
  (let* ((worker (mutante--worker-create))
         (process (make-process
                   :name "mutante-worker"
                   :command (append (mutante--run-prefix run)
                                    (list "-f" "mutante-worker-main")
                                    (mutante--worker-args (mutante--run-options run)))
                   :connection-type 'pipe
                   :noquery t
                   :filter (lambda (_process string) (mutante--receive run worker string))
                   :sentinel (lambda (_process _event) (mutante--worker-exited run worker)))))
    (setf (mutante--worker-process worker) process
          (mutante--run-workers run) (cons worker (mutante--run-workers run)))))

(defun mutante--receive (run worker string)
  "Handle STRING, output from WORKER of RUN, a line at a time.
Lines without the protocol prefix are the suite's own output: the last
twenty stay in the worker's log."
  (let* ((lines (split-string (concat (mutante--worker-output worker) string) "\n")))
    (setf (mutante--worker-output worker) (car (last lines)))
    (dolist (line (butlast lines))
      (if-let* ((at (string-search mutante--protocol-prefix line)))
          (mutante--handle run worker
                           (read (substring line (+ at (length mutante--protocol-prefix)))))
        (setf (mutante--worker-log worker)
              (seq-take (cons line (mutante--worker-log worker)) 20))))))

(defun mutante--handle (run worker message)
  "Act on MESSAGE, a plist from WORKER of RUN."
  (pcase message
    (`(:ready ,count . ,_)
     (if (= count (length (mutante--run-mutants run)))
         (progn (setf (mutante--worker-ready worker) t)
                (mutante--assign run worker))
       (mutante--fail run (format "a worker made %d mutants, not %d" count
                                  (length (mutante--run-mutants run))))))
    (`(:start ,_index :expected ,seconds)
     (setf (mutante--worker-deadline worker)
           (+ (float-time) (mutante--limit run seconds))))
    (`(:result ,index . ,result)
     (mutante--record run index result)
     (setf (mutante--worker-index worker) nil
           (mutante--worker-deadline worker) nil)
     (mutante--assign run worker))
    (`(:baseline-failed ,test)
     (setf (mutante--run-baseline-failed run) t)
     (mutante--fail run (format "the tests fail before any mutation: %s" test)))
    (`(:error ,text) (mutante--fail run (format "a worker failed: %s" text)))))

(defun mutante--limit (run seconds)
  "Return the time limit of a mutant whose test run took SECONDS in RUN's baseline."
  (let ((options (mutante--run-options run)))
    (+ (* (plist-get options :timeout-factor) seconds)
       (plist-get options :timeout-constant))))

(defun mutante--assign (run worker)
  "Give WORKER of RUN the next mutant, or let it go when none is left."
  (if-let* ((index (car (mutante--run-queue run))))
      (progn
        (setf (mutante--run-queue run) (cdr (mutante--run-queue run))
              (mutante--worker-index worker) index
              (mutante--worker-deadline worker) (+ (float-time) (mutante--limit run 0)))
        (process-send-string (mutante--worker-process worker) (format "%d\n" index)))
    (mutante--stop-worker worker)))

(defun mutante--stop-worker (worker)
  "Ask WORKER to quit."
  (setf (mutante--worker-stopping worker) t)
  (when (process-live-p (mutante--worker-process worker))
    (process-send-string (mutante--worker-process worker) "quit\n")))

(defun mutante--kill-worker (worker)
  "Kill WORKER's Emacs now."
  (setf (mutante--worker-stopping worker) t)
  (delete-process (mutante--worker-process worker)))

(defun mutante--worker-exited (run worker)
  "Handle the end of WORKER's Emacs in RUN."
  (let ((process (mutante--worker-process worker)))
    (unless (process-live-p process)
      (setf (mutante--run-workers run) (delq worker (mutante--run-workers run)))
      (cond
       ((mutante--worker-stopping worker) nil)
       ((mutante--worker-index worker)
        (mutante--record run (mutante--worker-index worker)
                         (list :outcome 'killed :by "the worker Emacs exiting"))
        (mutante--respawn run))
       ((not (mutante--run-failure run))
        (mutante--fail run (format "a worker exited before it was ready:\n%s"
                                   (string-join (reverse (mutante--worker-log worker))
                                                "\n"))))))))

(defun mutante--respawn (run)
  "Start a worker in place of one that ended, while RUN has mutants left."
  (when (and (mutante--run-queue run) (not (mutante--run-failure run)))
    (mutante--start-worker run)))

(defun mutante--check-deadlines (run)
  "Time out every worker of RUN past its mutant's deadline."
  (dolist (worker (copy-sequence (mutante--run-workers run)))
    (when-let* ((deadline (mutante--worker-deadline worker))
                (index (mutante--worker-index worker)))
      (when (< deadline (float-time))
        (mutante--kill-worker worker)
        (mutante--record run index (list :outcome 'timeout))
        (mutante--respawn run)))))

(defun mutante--record (run index result)
  "Store RESULT for mutant INDEX of RUN and print its line."
  (let ((mutant (aref (mutante--run-mutants run) index)))
    (puthash index result (mutante--run-results run))
    (funcall (mutante--run-printer run) (mutante--line mutant result))))

(defun mutante--fail (run text)
  "End RUN early because of TEXT."
  (unless (mutante--run-failure run)
    (setf (mutante--run-failure run) text)
    (funcall (mutante--run-printer run) (concat "mutante: " text))))

(defun mutante--finished-p (run)
  "Return non-nil when RUN has every result, or failed."
  (or (mutante--run-failure run)
      (= (hash-table-count (mutante--run-results run))
         (length (mutante--run-mutants run)))))

;;;; Running

(defun mutante--command-line-prefix ()
  "Return the worker command made from this batch Emacs's arguments, or nil.
It repeats this Emacs's arguments up to -f mutante-batch-and-exit."
  (let* ((args (cdr command-line-args))
         (at (seq-position args "mutante-batch-and-exit")))
    (when (and noninteractive at (member (nth (1- at) args) '("-f" "--funcall")))
      (append (list (expand-file-name invocation-name invocation-directory)
                    "-Q" "--batch" "--init-directory" user-emacs-directory)
              (seq-take args (1- at))))))

(defun mutante--load-path-prefix (directory)
  "Return a batch Emacs command with this `load-path'.
DIRECTORY becomes the worker's `user-emacs-directory'."
  (append (list (expand-file-name invocation-name invocation-directory)
                "-Q" "--batch" "--init-directory" directory)
          (seq-mapcat (lambda (dir) (list "-L" dir)) (reverse load-path))
          (list "-l" "mutante")))

(defun mutante--options (files test-files options)
  "Return OPTIONS for FILES and TEST-FILES with every default filled in."
  (let ((operators (or (plist-get options :operators) mutante-operators)))
    (when-let* ((unknown (seq-difference operators mutante-operators)))
      (error "Mutante: unknown operators %s; known: %s" unknown mutante-operators))
    (append (list :files files :tests test-files :operators operators
                  :jobs (max 1 (or (plist-get options :jobs) mutante-jobs))
                  :seed (or (plist-get options :seed) mutante-seed)
                  :timeout-factor (or (plist-get options :timeout-factor) mutante-timeout-factor)
                  :timeout-constant (or (plist-get options :timeout-constant)
                                        mutante-timeout-constant))
            options)))

(defun mutante-run (files test-files &rest options)
  "Mutate the defuns of FILES and run the suite in TEST-FILES on each mutant.
OPTIONS: :operators, :defuns (a regexp), :jobs, :seed, :timeout-factor,
:timeout-constant, :prefix (the worker command) and :printer (a function
of one line).  Return a plist with :results, (MUTANT . RESULT) pairs."
  (let* ((options (mutante--options files test-files options))
         (scratch (unless (plist-get options :prefix) (make-temp-file "mutante-" t)))
         (mutants (vconcat (seq-mapcat (lambda (file)
                                         (mutante-file-mutants file (plist-get options :operators)
                                                               (plist-get options :defuns)))
                                       files)))
         (run (mutante--run-create
               :mutants mutants :options options
               :prefix (or (plist-get options :prefix) (mutante--load-path-prefix scratch))
               :printer (or (plist-get options :printer) #'mutante--print)
               :queue (number-sequence 0 (1- (length mutants)))
               :results (make-hash-table)))
         (start (float-time)))
    (funcall (mutante--run-printer run)
             (format "mutante: %d mutants in %s, %d worker%s" (length mutants)
                     (mapconcat #'file-relative-name files ", ") (plist-get options :jobs)
                     (if (= 1 (plist-get options :jobs)) "" "s")))
    (unwind-protect
        (when (< 0 (length mutants))
          (dotimes (_ (min (plist-get options :jobs) (length mutants)))
            (mutante--start-worker run))
          ;; Waits on worker processes: there is no sequence to map over.
          (while (not (mutante--finished-p run))
            (accept-process-output nil 0.05)
            (mutante--check-deadlines run)))
      (mapc #'mutante--kill-worker (mutante--run-workers run))
      (when scratch (delete-directory scratch t)))
    (let ((results (seq-keep (lambda (index)
                               (when-let* ((result (gethash index (mutante--run-results run))))
                                 (cons (aref mutants index) result)))
                             (number-sequence 0 (1- (length mutants))))))
      (unless (mutante--run-failure run)
        (mapc (mutante--run-printer run) (mutante--summary results (- (float-time) start))))
      (list :results results
            :failure (mutante--run-failure run)
            :baseline-failed (mutante--run-baseline-failed run)))))

(defun mutante--print (line)
  "Print LINE on stdout in batch mode, as a message otherwise.
`princ' would hold the lines back while stdout is a pipe."
  (if noninteractive
      (send-string-to-terminal (concat line "\n"))
    (message "%s" line)))

;;;###autoload
(defun mutante-batch-and-exit ()
  "Run mutante on the command line and exit with its status.
Arguments: [--jobs N] [--operators A,B] [--defuns REGEXP] [--seed N]
\[--timeout-factor F] [--timeout-constant S] FILE... -- TEST-FILE..."
  (let* ((options (mutante--parse-args command-line-args-left))
         (prefix (mutante--command-line-prefix)))
    (setq command-line-args-left nil)
    (kill-emacs
     (condition-case err
         (mutante-exit-code
          (apply #'mutante-run (plist-get options :files) (plist-get options :tests)
                 :prefix prefix options))
       (error (mutante--print (error-message-string err)) 1)))))

(provide 'mutante)
;;; mutante.el ends here
