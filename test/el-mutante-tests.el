;;; el-mutante-tests.el --- Tests for el-mutante -*- lexical-binding: t; -*-

;;; Commentary:

;; Unit tests of the mutant maker and the reports, then whole runs over
;; test/fixtures/emf.el, whose suites give every outcome.

;;; Code:

(require 'ert)
(require 'el-mutante)

(defconst el-mutante-tests--fixtures
  (expand-file-name "fixtures" (file-name-directory (or load-file-name buffer-file-name)))
  "The directory of the fixture files.")

(defun el-mutante-tests--mutants (source &rest args)
  "Return the mutants of SOURCE, the text of a file; ARGS go to the maker."
  (let ((file (make-temp-file "el-mutante-test-" nil ".el" source)))
    (unwind-protect
        (apply #'el-mutante-file-mutants file args)
      (delete-file file))))

(defun el-mutante-tests--changes (source &rest args)
  "Return (OPERATOR ORIGINAL MUTANT) for each mutant of SOURCE.
ARGS go to the maker."
  (mapcar (lambda (m) (list (el-mutante-mutant-operator m)
                            (el-mutante-mutant-original m)
                            (el-mutante-mutant-mutant m)))
          (apply #'el-mutante-tests--mutants source args)))

(defun el-mutante-tests--operators (source)
  "Return the operators of the mutants of SOURCE, without repeats."
  (seq-uniq (mapcar #'car (el-mutante-tests--changes source))))

;;;; Operators

(ert-deftest el-mutante-boundary-and-negation ()
  (should (equal (el-mutante-tests--changes "(defun f (a b) (< a b))" '(boundary negation))
                 '((boundary (< a b) (<= a b)) (negation (< a b) (>= a b)))))
  (should (equal (el-mutante-tests--changes "(defun f (a b) (= a b))" '(negation))
                 '((negation (= a b) (/= a b)))))
  ;; `/=' takes two arguments only
  (should-not (el-mutante-tests--changes "(defun f (a b c) (= a b c))" '(negation))))

(ert-deftest el-mutante-logical ()
  (should (equal (el-mutante-tests--changes "(defun f (a b) (and a b))" '(logical))
                 '((logical (and a b) (or a b)))))
  (should-not (el-mutante-tests--changes "(defun f (a) (or a))" '(logical))))

(ert-deftest el-mutante-condition ()
  (should (equal (el-mutante-tests--changes "(defun f (c) (if c 'a 'b))" '(condition))
                 '((condition (if c 'a 'b) (if (not c) 'a 'b)))))
  (should (equal (el-mutante-tests--changes "(defun f (c) (when c 'a))" '(condition))
                 '((condition (when c 'a) (unless c 'a))))))

(ert-deftest el-mutante-boolean ()
  (should (equal (el-mutante-tests--changes "(defun f (x) (list t nil (not x) (null x)))"
                                            '(boolean))
                 '((boolean t nil) (boolean nil t) (boolean (not x) x) (boolean (null x) x)))))

(ert-deftest el-mutante-arithmetic ()
  (should (equal (el-mutante-tests--changes "(defun f (a b) (list (+ a b) (1+ a) (max a b)))"
                                            '(arithmetic))
                 '((arithmetic (+ a b) (- a b)) (arithmetic (1+ a) (1- a))
                   (arithmetic (max a b) (min a b))))))

(ert-deftest el-mutante-number ()
  (should (equal (el-mutante-tests--changes "(defun f () (list 1 0 5 -1 1.5))" '(number))
                 '((number 1 0) (number 0 1) (number 5 6) (number -1 0) (number 1.5 2.5)))))

(ert-deftest el-mutante-string ()
  (should (equal (el-mutante-tests--changes
                  "(defun f (x)\n  \"Doc.\"\n  (list \"\" (format \"%s!\" x) (error \"Bad %s\" x)))"
                  '(string))
                 '((string "" "el-mutante") (string "%s!" "")))))

(ert-deftest el-mutante-swap ()
  (should (equal (el-mutante-tests--changes "(defun f (x s) (list (car x) (string-prefix-p \"a\" s)))"
                                            '(swap))
                 '((swap (car x) (cdr x))
                   (swap (string-prefix-p "a" s) (string-suffix-p "a" s))))))

(ert-deftest el-mutante-drop-form ()
  (should (equal (el-mutante-tests--changes "(defun f () (foo) (bar))" '(drop-form))
                 '((drop-form (foo) removed) (drop-form (bar) removed))))
  (should-not (el-mutante-tests--changes "(defun f () (foo))" '(drop-form)))
  ;; dropping either of two equal forms makes the same mutant
  (should (= 1 (length (el-mutante-tests--changes "(defun f () (foo) (foo))" '(drop-form))))))

(ert-deftest el-mutante-clause ()
  (should (equal (el-mutante-tests--changes "(defun f (x) (cond ((a x) 1) (t 2)))" '(clause))
                 '((clause ((a x) 1) removed) (clause (t 2) removed))))
  ;; one clause alone stays; a clause of a test alone has no body
  (should-not (el-mutante-tests--changes "(defun f (x) (cond ((a x) 1)))" '(clause)))
  (should (equal (el-mutante-tests--changes "(defun f (x) (cond ((a x)) (t 2)))" '(clause boolean))
                 '((clause ((a x)) removed) (clause (t 2) removed) (boolean t nil))))
  ;; pcase patterns are not forms: the 1 in the first clause stays
  (should (equal (el-mutante-tests--changes "(defun f (x) (pcase x (1 'one) (_ 2)))"
                                            '(clause number))
                 '((clause (1 'one) removed) (clause (_ 2) removed) (number 2 3)))))

(ert-deftest el-mutante-body ()
  (should (equal (el-mutante-tests--changes "(defun f (x) (foo x))" '(body))
                 '((body (progn (foo x)) nil))))
  (should (equal (el-mutante-tests--changes "(defun f-p (x) (foo x))" '(body))
                 '((body (progn (foo x)) nil) (body (progn (foo x)) t))))
  (should-not (el-mutante-tests--changes "(defun f ())" '(body))))

;;;; What stays unchanged

(ert-deftest el-mutante-skips-what-the-code-does-not-evaluate ()
  (should (equal (el-mutante-tests--operators
                  "(defun f (a &optional b)
  \"Doc 1.\"
  (declare (indent 1))
  (interactive \"p\")
  (list 'q-1 `(1 ,a) #'car (rx \"a\" (or \"b\" \"c\")) (cl-loop for i from 1 to 3 collect i)))")
                 '(body))))

(ert-deftest el-mutante-walks-binding-values-only ()
  (should (equal (el-mutante-tests--changes "(defun f () (let ((x 1) y (z)) x))" '(number))
                 '((number 1 0))))
  (should (equal (el-mutante-tests--changes
                  "(defun f () (when-let* ((x (foo 3)) ((bar 2))) x))" '(number))
                 '((number 3 4) (number 2 3))))
  (should (equal (el-mutante-tests--changes "(defun f (l) (dolist (x l 7) (foo 5)))" '(number))
                 '((number 7 8) (number 5 6))))
  (should (equal (el-mutante-tests--changes "(defun f (v) (setq v 4) (setf (car v) 6))" '(number))
                 '((number 4 5) (number 6 7)))))

(ert-deftest el-mutante-walks-lambdas ()
  (should (equal (el-mutante-tests--changes
                  "(defun f (xs) (list (mapcar (lambda (x) (< x 1)) xs) (seq-filter #'(lambda (y) (< y 2)) xs)))"
                  '(boundary))
                 '((boundary (< x 1) (<= x 1)) (boundary (< y 2) (<= y 2)))))
  ;; a lambda's docstring stays, and its body loses one form at a time
  (should (equal (el-mutante-tests--changes
                  "(defun f () (lambda (x) \"Doc.\" (foo x) (bar)))" '(string drop-form))
                 '((drop-form (foo x) removed) (drop-form (bar) removed)))))

(ert-deftest el-mutante-walks-special-forms ()
  ;; one binding as the spec of `if-let'; a then form, then an else body
  (should (equal (el-mutante-tests--changes
                  "(defun f () (if-let (x (foo 1)) (bar 2) (baz 3) (qux 4)))" '(number drop-form))
                 '((number 1 0) (number 2 3) (drop-form (baz 3) removed) (number 3 4)
                   (drop-form (qux 4) removed) (number 4 5))))
  (should (equal (el-mutante-tests--changes "(defun f () (when-let (x (foo 5)) (bar 6)))" '(number))
                 '((number 5 6) (number 6 7))))
  ;; the variable of `condition-case' is no form; a handler body is a body
  (should (equal (el-mutante-tests--changes
                  "(defun f () (condition-case nil (foo) (error (bar) 2)))" '(boolean number drop-form))
                 '((drop-form (bar) removed) (drop-form 2 removed) (number 2 3))))
  (should (equal (el-mutante-tests--changes
                  "(defun f (v) (named-let next ((i 0)) (pcase-let ((`(,a . ,_) v)) (next a))))"
                  '(number))
                 '((number 0 1))))
  (should (equal (el-mutante-tests--changes "(defun f (v) (pcase-let ((`(,a ,_) (foo 7))) a))" '(number))
                 '((number 7 8))))
  ;; loop bodies lose one form at a time; a `dolist' without a result gains none
  (should (equal (el-mutante-tests--changes
                  "(defun f (l) (dolist (x l) (foo x) (bar)) (seq-let (a) l (baz a) (qux)))"
                  '(boolean drop-form))
                 '((drop-form (dolist (x l) (foo x) (bar)) removed) (drop-form (foo x) removed)
                   (drop-form (bar) removed) (drop-form (seq-let (a) l (baz a) (qux)) removed)
                   (drop-form (baz a) removed) (drop-form (qux) removed))))
  ;; a `setf' place is not changed, its value is
  (should (equal (el-mutante-tests--changes "(defun f (x) (setf (car x) (cdr x)))" '(swap))
                 '((swap (cdr x) (car x))))))

;;;; Places and forms

(ert-deftest el-mutante-places ()
  (let ((mutants (el-mutante-tests--mutants
                  ";;; f.el -*- lexical-binding: t; -*-
(defun f (xs)
  ;; a comment between forms
  (seq-filter #'(lambda (y)
                  (< y 2))
              xs))" '(boundary number))))
    (should (equal (mapcar (lambda (m) (list (el-mutante-mutant-line m) (el-mutante-mutant-column m)))
                           mutants)
                   '((5 18) (5 23))))
    (should (seq-every-p #'el-mutante-mutant-lexical mutants))
    (should (eq 'f (el-mutante-mutant-defun (car mutants))))))

(ert-deftest el-mutante-mutant-forms ()
  (pcase-let ((`(,body ,drop) (el-mutante-tests--mutants
                               "(defun f (x)\n  \"Doc.\"\n  (foo x)\n  (bar))" '(body drop-form))))
    (should (equal (el-mutante-mutant-form body) '(defun f (x) "Doc." nil)))
    (should (equal (el-mutante-mutant-form drop) '(defun f (x) "Doc." (bar)))))
  ;; a change deep inside keeps every other form in place
  (should (equal (mapcar #'el-mutante-mutant-form
                         (el-mutante-tests--mutants
                          "(defun f (x)\n  (let ((y (car x)))\n    (foo)\n    (< y 1)))"
                          '(swap boundary drop-form)))
                 '((defun f (x) (let ((y (cdr x))) (foo) (< y 1)))
                   (defun f (x) (let ((y (car x))) (< y 1)))
                   (defun f (x) (let ((y (car x))) (foo)))
                   (defun f (x) (let ((y (car x))) (foo) (<= y 1))))))
  ;; a string that ends the body is its value, not a docstring
  (should (equal (el-mutante-tests--changes "(defun f () \"value\")" '(string))
                 '((string "value" "")))))

(ert-deftest el-mutante-defuns-and-files ()
  (let ((source "(defun keep-me () 1)\n(defun skip-me () 2)\n(defvar not-a-defun 3)\n(cl-defun also-me (&key (k 4)) k)"))
    (should (equal (seq-uniq (mapcar #'el-mutante-mutant-defun (el-mutante-tests--mutants source)))
                   '(keep-me skip-me also-me)))
    (should (equal (seq-uniq (mapcar #'el-mutante-mutant-defun
                                     (el-mutante-tests--mutants source nil "me\\'")))
                   '(keep-me skip-me also-me)))
    (should (equal (seq-uniq (mapcar #'el-mutante-mutant-defun
                                     (el-mutante-tests--mutants source nil "\\`keep")))
                   '(keep-me)))
    (should-not (el-mutante-mutant-lexical (car (el-mutante-tests--mutants source))))))

;;;; Options and reports

(ert-deftest el-mutante-parse-args ()
  (should (equal (el-mutante--parse-args
                  '("--jobs" "2" "--operators" "boundary,swap" "a.el" "b.el" "--" "t.el"))
                 '(:files ("a.el" "b.el") :tests ("t.el") :operators (boundary swap) :jobs 2)))
  (should (equal (plist-get (el-mutante--parse-args '("--timeout-factor" "1.5")) :timeout-factor)
                 1.5))
  (should-error (el-mutante--parse-args '("--nope" "a.el")))
  (should-error (el-mutante--parse-args '("--jobs")))
  (should-error (el-mutante--parse-args '("--jobs" "many")))
  (should-error (el-mutante--options nil nil '(:operators (boundary nope)))))

(ert-deftest el-mutante-exit-codes ()
  (let ((with (lambda (&rest outcomes)
                (list :results (mapcar (lambda (o) (cons nil (list :outcome o))) outcomes)))))
    (should (= 0 (el-mutante-exit-code (funcall with 'killed 'unviable))))
    (should (= 2 (el-mutante-exit-code (funcall with 'killed 'survived 'timeout))))
    (should (= 2 (el-mutante-exit-code (funcall with 'no-coverage))))
    (should (= 3 (el-mutante-exit-code (funcall with 'killed 'timeout))))
    (should (= 1 (el-mutante-exit-code '(:failure "x"))))
    (should (= 4 (el-mutante-exit-code '(:failure "x" :baseline-failed t))))))

(ert-deftest el-mutante-summary ()
  (let ((results (mapcar (lambda (o) (cons nil (list :outcome o)))
                         '(killed killed killed timeout survived no-coverage unviable))))
    (should (equal (el-mutante--summary results 75)
                   '("el-mutante: 7 mutants: 3 killed, 1 survived, 1 no-coverage, 1 timeout, 1 unviable (0:01:15)"
                     "el-mutante: score 66.7% (4 of 6 detected), covered score 80.0%")))))

(ert-deftest el-mutante-seeds-calls-without-one ()
  (let ((advice (el-mutante--seeded 7))
        (keys (lambda (_n _property &rest keys) keys)))
    (should (equal (funcall advice keys 100 'p) '(:seed 7)))
    (should (equal (funcall advice keys 100 'p :seed nil :max-size 5) '(:seed 7 :seed nil :max-size 5)))
    (should (equal (funcall advice keys 100 'p :seed 3) '(:seed 3)))))

(ert-deftest el-mutante-command-line-prefix ()
  (let ((noninteractive t)
        (user-emacs-directory "/sandbox/")
        (command-line-args '("emacs" "--eval" "(setq x 1)" "-L" "." "-l" "el-mutante"
                             "-f" "el-mutante-batch-and-exit" "a.el" "--" "t.el")))
    (should (equal (cdr (el-mutante--command-line-prefix))
                   '("-Q" "--batch" "--init-directory" "/sandbox/"
                     "--eval" "(setq x 1)" "-L" "." "-l" "el-mutante"))))
  (let ((noninteractive t)
        (command-line-args '("emacs" "-l" "x" "-f" "ert-run-tests-batch-and-exit")))
    (should-not (el-mutante--command-line-prefix))))

;;;; Whole runs

(defun el-mutante-tests--run (tests &rest options)
  "Run el-mutante on emf.el against the fixture files TESTS with OPTIONS.
Return the outcome plist and the lines it printed, as (OUTCOME . LINES)."
  (let* ((lines nil)
         (outcome (apply #'el-mutante-run
                         (list (expand-file-name "emf.el" el-mutante-tests--fixtures))
                         (mapcar (lambda (f) (expand-file-name f el-mutante-tests--fixtures)) tests)
                         :timeout-constant 1
                         :printer (lambda (line) (push line lines))
                         options)))
    (cons outcome (reverse lines))))

(defun el-mutante-tests--outcome-of (outcome defun operator original)
  "Return the outcome of the mutant of DEFUN by OPERATOR on ORIGINAL in OUTCOME."
  (plist-get (thread-last
               (plist-get outcome :results)
               (seq-find (lambda (pair)
                           (let ((m (car pair)))
                             (and (eq (el-mutante-mutant-defun m) defun)
                                  (eq (el-mutante-mutant-operator m) operator)
                                  (equal (el-mutante-mutant-original m) original)))))
               (cdr))
             :outcome))

(defun el-mutante-tests--counts (outcome)
  "Return the number of results of each kind in OUTCOME."
  (mapcar (lambda (o) (cons o (el-mutante--count (plist-get outcome :results) o)))
          '(killed survived no-coverage timeout unviable)))

(ert-deftest el-mutante-run-ert-suite ()
  (pcase-let ((`(,outcome . ,lines) (el-mutante-tests--run '("emf-ert.el"))))
    (should-not (plist-get outcome :failure))
    (should (equal (el-mutante-tests--counts outcome)
                   '((killed . 14) (survived . 2) (no-coverage . 3) (timeout . 1) (unviable . 1))))
    (should (eq 'survived (el-mutante-tests--outcome-of outcome 'emf-small-p 'boundary '(< n 10))))
    (should (eq 'killed (el-mutante-tests--outcome-of outcome 'emf-small-p 'negation '(< n 10))))
    (should (eq 'unviable (el-mutante-tests--outcome-of outcome 'emf-describe 'string "small")))
    (should (eq 'timeout (el-mutante-tests--outcome-of outcome 'emf-count-down 'arithmetic '(1- i))))
    (should (eq 'no-coverage (el-mutante-tests--outcome-of outcome 'emf-unused 'body '(progn (* x 2)))))
    (should (= 2 (el-mutante-exit-code outcome)))
    (should (member "emf.el:20:3: survived boundary (< n 10) -> (<= n 10) in emf-small-p (2 tests ran)"
                    (mapcar (lambda (line) (replace-regexp-in-string "\\`.*/" "" line)) lines)))
    (should (string-match-p "score 75.0% (15 of 20 detected)" (car (last lines))))))

(ert-deftest el-mutante-run-buttercup-suite-in-parallel ()
  (skip-unless (locate-library "buttercup"))
  (pcase-let ((`(,outcome . ,_) (el-mutante-tests--run '("emf-buttercup.el") :jobs 2)))
    (should-not (plist-get outcome :failure))
    ;; `emf-count-down' runs only in a before-all, so its mutants survive
    (should (equal (el-mutante-tests--counts outcome)
                   '((killed . 6) (survived . 10) (no-coverage . 3) (timeout . 1) (unviable . 1))))
    (should (eq 'survived (el-mutante-tests--outcome-of outcome 'emf-count-down 'negation '(< 0 i))))))

(ert-deftest el-mutante-run-ends-a-buttercup-run-at-its-first-failure ()
  (skip-unless (locate-library "buttercup"))
  (let* ((log (make-temp-file "el-mutante-stop-" nil ".log"))
         (process-environment (cons (concat "EMF_STOP_LOG=" log) process-environment)))
    (unwind-protect
        (let ((outcome (el-mutante-run
                        (list (expand-file-name "emf-stop.el" el-mutante-tests--fixtures))
                        (list (expand-file-name "emf-stop-buttercup.el" el-mutante-tests--fixtures))
                        :printer #'ignore)))
          (should (equal (el-mutante-tests--counts outcome)
                         '((killed . 2) (survived . 0) (no-coverage . 0) (timeout . 0) (unviable . 0))))
          ;; the baseline runs every spec; each mutant stops at the first,
          ;; and the after-all still runs
          (should (equal (with-temp-buffer (insert-file-contents log) (buffer-string))
                         "later\nlast\nafter-all\nafter-all\nafter-all\n")))
      (delete-file log))))

(ert-deftest el-mutante-run-stops-when-the-tests-fail-unmutated ()
  (let ((tests (make-temp-file "el-mutante-red-" nil ".el"
                               "(require 'emf)\n(ert-deftest el-mutante-red () (should (emf-small-p 30)))")))
    (unwind-protect
        (pcase-let ((`(,outcome . ,lines) (el-mutante-tests--run (list tests))))
          (should (plist-get outcome :baseline-failed))
          (should (= 4 (el-mutante-exit-code outcome)))
          (should (member "el-mutante: the tests fail before any mutation: el-mutante-red" lines)))
      (delete-file tests))))

(ert-deftest el-mutante-run-reports-a-suite-that-does-not-load ()
  (let ((tests (make-temp-file "el-mutante-broken-" nil ".el" "(error \"Broken suite\")")))
    (unwind-protect
        (pcase-let ((`(,outcome . ,_) (el-mutante-tests--run (list tests))))
          (should (string-match-p "Broken suite" (plist-get outcome :failure)))
          (should (= 1 (el-mutante-exit-code outcome))))
      (delete-file tests))))

;;;; The Agent Skill

(ert-deftest el-mutante-skill-keeps-the-agent-skills-limits ()
  "A client skips a skill outside the limits agentskills.io sets."
  (let* ((lines (with-temp-buffer
                  (insert-file-contents
                   (expand-file-name "../../skills/el-mutante/SKILL.md" el-mutante-tests--fixtures))
                  (split-string (buffer-string) "\n")))
         (front (seq-take-while (lambda (line) (not (equal line "---"))) (cdr lines)))
         (field (lambda (key)
                  (seq-some (lambda (line)
                              (when (string-prefix-p (concat key ": ") line)
                                (substring line (+ 2 (length key)))))
                            front))))
    (should (equal "---" (car lines)))
    (should (equal "el-mutante" (funcall field "name")))
    (should (<= 1 (length (funcall field "description")) 1024))
    (should (< (length lines) 500))))

(provide 'el-mutante-tests)
;;; el-mutante-tests.el ends here
