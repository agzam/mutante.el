;;; mutante-tests.el --- Tests for mutante -*- lexical-binding: t; -*-

;;; Commentary:

;; Unit tests of the mutant maker and the reports, then whole runs over
;; test/fixtures/emf.el, whose suites give every outcome, and over
;; test/fixtures/emf-loop.el, a `cl-loop' and a minor mode.

;;; Code:

(require 'ert)
(require 'mutante)

(defconst mutante-tests--fixtures
  (expand-file-name "fixtures" (file-name-directory (or load-file-name buffer-file-name)))
  "The directory of the fixture files.")

(defun mutante-tests--mutants (source &rest args)
  "Return the mutants of SOURCE, the text of a file; ARGS go to the maker."
  (let ((file (make-temp-file "mutante-test-" nil ".el" source)))
    (unwind-protect
        (apply #'mutante-file-mutants file args)
      (delete-file file))))

(defun mutante-tests--changes (source &rest args)
  "Return (OPERATOR ORIGINAL MUTANT) for each mutant of SOURCE.
ARGS go to the maker."
  (mapcar (lambda (m) (list (mutante-mutant-operator m)
                            (mutante-mutant-original m)
                            (mutante-mutant-mutant m)))
          (apply #'mutante-tests--mutants source args)))

(defun mutante-tests--operators (source)
  "Return the operators of the mutants of SOURCE, without repeats."
  (seq-uniq (mapcar #'car (mutante-tests--changes source))))

;;;; Operators

(ert-deftest mutante-boundary-and-negation ()
  (should (equal (mutante-tests--changes "(defun f (a b) (< a b))" '(boundary negation))
                 '((boundary (< a b) (<= a b)) (negation (< a b) (>= a b)))))
  (should (equal (mutante-tests--changes "(defun f (a b) (= a b))" '(negation))
                 '((negation (= a b) (/= a b)))))
  ;; `/=' takes two arguments only
  (should-not (mutante-tests--changes "(defun f (a b c) (= a b c))" '(negation))))

(ert-deftest mutante-logical ()
  (should (equal (mutante-tests--changes "(defun f (a b) (and a b))" '(logical))
                 '((logical (and a b) (or a b)))))
  (should-not (mutante-tests--changes "(defun f (a) (or a))" '(logical))))

(ert-deftest mutante-condition ()
  (should (equal (mutante-tests--changes "(defun f (c) (if c 'a 'b))" '(condition))
                 '((condition (if c 'a 'b) (if (not c) 'a 'b)))))
  (should (equal (mutante-tests--changes "(defun f (c) (when c 'a))" '(condition))
                 '((condition (when c 'a) (unless c 'a))))))

(ert-deftest mutante-boolean ()
  (should (equal (mutante-tests--changes "(defun f (x) (list t nil (not x) (null x)))"
                                         '(boolean))
                 '((boolean t nil) (boolean nil t) (boolean (not x) x) (boolean (null x) x)))))

(ert-deftest mutante-arithmetic ()
  (should (equal (mutante-tests--changes "(defun f (a b) (list (+ a b) (1+ a) (max a b)))"
                                         '(arithmetic))
                 '((arithmetic (+ a b) (- a b)) (arithmetic (1+ a) (1- a))
                   (arithmetic (max a b) (min a b))))))

(ert-deftest mutante-number ()
  (should (equal (mutante-tests--changes "(defun f () (list 1 0 5 -1 1.5))" '(number))
                 '((number 1 0) (number 0 1) (number 5 6) (number -1 0) (number 1.5 2.5)))))

(ert-deftest mutante-string ()
  (should (equal (mutante-tests--changes
                  "(defun f (x)\n  \"Doc.\"\n  (list \"\" (format \"%s!\" x) (error \"Bad %s\" x)))"
                  '(string))
                 '((string "" "mutante") (string "%s!" "")))))

(ert-deftest mutante-swap ()
  (should (equal (mutante-tests--changes "(defun f (x s) (list (car x) (string-prefix-p \"a\" s)))"
                                         '(swap))
                 '((swap (car x) (cdr x))
                   (swap (string-prefix-p "a" s) (string-suffix-p "a" s))))))

(ert-deftest mutante-drop-form ()
  (should (equal (mutante-tests--changes "(defun f () (foo) (bar))" '(drop-form))
                 '((drop-form (foo) removed) (drop-form (bar) removed))))
  (should-not (mutante-tests--changes "(defun f () (foo))" '(drop-form)))
  ;; dropping either of two equal forms makes the same mutant
  (should (= 1 (length (mutante-tests--changes "(defun f () (foo) (foo))" '(drop-form))))))

(ert-deftest mutante-clause ()
  (should (equal (mutante-tests--changes "(defun f (x) (cond ((a x) 1) (t 2)))" '(clause))
                 '((clause ((a x) 1) removed) (clause (t 2) removed))))
  ;; one clause alone stays; a clause of a test alone has no body
  (should-not (mutante-tests--changes "(defun f (x) (cond ((a x) 1)))" '(clause)))
  (should (equal (mutante-tests--changes "(defun f (x) (cond ((a x)) (t 2)))" '(clause boolean))
                 '((clause ((a x)) removed) (clause (t 2) removed) (boolean t nil))))
  ;; pcase patterns are not forms: the 1 in the first clause stays
  (should (equal (mutante-tests--changes "(defun f (x) (pcase x (1 'one) (_ 2)))"
                                         '(clause number))
                 '((clause (1 'one) removed) (clause (_ 2) removed) (number 2 3)))))

(ert-deftest mutante-body ()
  (should (equal (mutante-tests--changes "(defun f (x) (foo x))" '(body))
                 '((body (progn (foo x)) nil))))
  (should (equal (mutante-tests--changes "(defun f-p (x) (foo x))" '(body))
                 '((body (progn (foo x)) nil) (body (progn (foo x)) t))))
  (should-not (mutante-tests--changes "(defun f ())" '(body))))

;;;; What stays unchanged

(ert-deftest mutante-skips-what-the-code-does-not-evaluate ()
  (should (equal (mutante-tests--operators
                  "(defun f (a &optional b)
  \"Doc 1.\"
  (declare (indent 1))
  (interactive \"p\")
  (list 'q-1 `(1 ,a) #'car (rx \"a\" (or \"b\" \"c\")) (cl-loop for (min max) in '((1 2)) collect min)))")
                 '(body))))

(ert-deftest mutante-walks-binding-values-only ()
  (should (equal (mutante-tests--changes "(defun f () (let ((x 1) y (z)) x))" '(number))
                 '((number 1 0))))
  (should (equal (mutante-tests--changes
                  "(defun f () (when-let* ((x (foo 3)) ((bar 2))) x))" '(number))
                 '((number 3 4) (number 2 3))))
  (should (equal (mutante-tests--changes "(defun f (l) (dolist (x l 7) (foo 5)))" '(number))
                 '((number 7 8) (number 5 6))))
  (should (equal (mutante-tests--changes "(defun f (v) (setq v 4) (setf (car v) 6))" '(number))
                 '((number 4 5) (number 6 7)))))

(ert-deftest mutante-walks-lambdas ()
  (should (equal (mutante-tests--changes
                  "(defun f (xs) (list (mapcar (lambda (x) (< x 1)) xs) (seq-filter #'(lambda (y) (< y 2)) xs)))"
                  '(boundary))
                 '((boundary (< x 1) (<= x 1)) (boundary (< y 2) (<= y 2)))))
  ;; a lambda's docstring stays, and its body loses one form at a time
  (should (equal (mutante-tests--changes
                  "(defun f () (lambda (x) \"Doc.\" (foo x) (bar)))" '(string drop-form))
                 '((drop-form (foo x) removed) (drop-form (bar) removed)))))

(ert-deftest mutante-walks-special-forms ()
  ;; one binding as the spec of `if-let'; a then form, then an else body
  (should (equal (mutante-tests--changes
                  "(defun f () (if-let (x (foo 1)) (bar 2) (baz 3) (qux 4)))" '(number drop-form))
                 '((number 1 0) (number 2 3) (drop-form (baz 3) removed) (number 3 4)
                   (drop-form (qux 4) removed) (number 4 5))))
  (should (equal (mutante-tests--changes "(defun f () (when-let (x (foo 5)) (bar 6)))" '(number))
                 '((number 5 6) (number 6 7))))
  ;; the variable of `condition-case' is no form; a handler body is a body
  (should (equal (mutante-tests--changes
                  "(defun f () (condition-case nil (foo) (error (bar) 2)))" '(boolean number drop-form))
                 '((drop-form (bar) removed) (drop-form 2 removed) (number 2 3))))
  (should (equal (mutante-tests--changes
                  "(defun f (v) (named-let next ((i 0)) (pcase-let ((`(,a . ,_) v)) (next a))))"
                  '(number))
                 '((number 0 1))))
  (should (equal (mutante-tests--changes "(defun f (v) (pcase-let ((`(,a ,_) (foo 7))) a))" '(number))
                 '((number 7 8))))
  ;; loop bodies lose one form at a time; a `dolist' without a result gains none
  (should (equal (mutante-tests--changes
                  "(defun f (l) (dolist (x l) (foo x) (bar)) (seq-let (a) l (baz a) (qux)))"
                  '(boolean drop-form))
                 '((drop-form (dolist (x l) (foo x) (bar)) removed) (drop-form (foo x) removed)
                   (drop-form (bar) removed) (drop-form (seq-let (a) l (baz a) (qux)) removed)
                   (drop-form (baz a) removed) (drop-form (qux) removed))))
  ;; a `setf' place is not changed, its value is
  (should (equal (mutante-tests--changes "(defun f (x) (setf (car x) (cdr x)))" '(swap))
                 '((swap (cdr x) (car x))))))

(ert-deftest mutante-walks-cl-loop-clauses ()
  ;; the value after a keyword changes; the keywords, a variable or
  ;; pattern after for and a variable after into stay
  (should (equal (mutante-tests--changes
                  "(defun f (n ranges)
  (cl-loop for i from 1 below 10
           for (min max) in ranges
           when (< i n) collect (- max min) into sum
           finally return sum))"
                  '(boundary arithmetic number))
                 '((number 1 0) (number 10 11) (boundary (< i n) (<= i n))
                   (arithmetic (- max min) (+ max min)))))
  ;; a variable named like a keyword is no keyword
  (should (equal (mutante-tests--changes
                  "(defun f (l) (cl-loop with count = 2 for x in l sum x into to do (foo 3)))"
                  '(number))
                 '((number 2 3) (number 3 4))))
  ;; nor are the words between the keywords
  (should (equal (mutante-tests--changes
                  "(defun f ()
  (cl-loop for x being the elements of (foo 1) using (index i)
           if (< i 2) collect x else collect (bar 3) and count t end))"
                  '(number boolean))
                 '((number 1 0) (number 2 3) (number 3 4) (boolean t nil))))
  ;; the forms after do, initially and finally are bodies
  (should (equal (mutante-tests--changes
                  "(defun f (l)
  (cl-loop initially (foo 1) for x in l do (bar x) (baz 2) finally do (qux 3)))"
                  '(number drop-form))
                 '((number 1 0) (drop-form (bar x) removed) (drop-form (baz 2) removed)
                   (number 2 3) (number 3 4)))))

(ert-deftest mutante-mutates-minor-mode-bodies ()
  ;; the body follows the docstring and the keyword arguments
  (should (equal (mutante-tests--changes
                  "(define-minor-mode m-mode
  \"Doc.\"
  :lighter \" M\" :global t
  (foo 2)
  (bar))"
                  '(body drop-form number string boolean))
                 '((body (progn (foo 2) (bar)) nil) (drop-form (foo 2) removed) (number 2 3)
                   (drop-form (bar) removed))))
  ;; the old positional INIT-VALUE, LIGHTER and KEYMAP come before it
  (should (equal (mutante-tests--changes
                  "(define-minor-mode m-mode \"Doc.\" nil \" M\" nil (foo 1))"
                  '(boolean number string))
                 '((number 1 0))))
  (should (equal (mutante-tests--changes
                  "(define-minor-mode m-mode \"Doc.\" t :lighter \" M\" (foo 1))"
                  '(boolean number string))
                 '((number 1 0))))
  ;; so forms with no keyword before them are those arguments
  (should-not (mutante-tests--changes "(define-minor-mode m-mode \"Doc.\" (foo 1))")))

;;;; Places and forms

(ert-deftest mutante-places ()
  (let ((mutants (mutante-tests--mutants
                  ";;; f.el -*- lexical-binding: t; -*-
(defun f (xs)
  ;; a comment between forms
  (seq-filter #'(lambda (y)
                  (< y 2))
              xs))" '(boundary number))))
    (should (equal (mapcar (lambda (m) (list (mutante-mutant-line m) (mutante-mutant-column m)))
                           mutants)
                   '((5 18) (5 23))))
    (should (seq-every-p #'mutante-mutant-lexical mutants))
    (should (eq 'f (mutante-mutant-defun (car mutants)))))
  ;; a paren in a comment inside a form is no paren
  (should (equal (mapcar (lambda (m) (list (mutante-mutant-line m) (mutante-mutant-column m)))
                         (mutante-tests--mutants
                          "(defun f (x)\n  (foo ; step 1)\n   (< x 2))\n  (bar 3))" '(number)))
                 '((3 8) (4 7)))))

(ert-deftest mutante-places-in-loops-and-modes ()
  (should (equal (mapcar (lambda (m) (list (mutante-mutant-defun m) (mutante-mutant-line m)
                                           (mutante-mutant-column m)))
                         (mutante-tests--mutants
                          "(defun f (n)
  (cl-loop for i from 0 below 10
           when (< i n) collect i))
(define-minor-mode m-mode
  \"Doc.\"
  :lighter \" M\"
  (when m-mode
    (foo 2)))" '(boundary number)))
                 '((f 2 22) (f 2 30) (f 3 16) (m-mode 8 9)))))

(ert-deftest mutante-mutant-forms ()
  (pcase-let ((`(,body ,drop) (mutante-tests--mutants
                               "(defun f (x)\n  \"Doc.\"\n  (foo x)\n  (bar))" '(body drop-form))))
    (should (equal (mutante-mutant-form body) '(defun f (x) "Doc." nil)))
    (should (equal (mutante-mutant-form drop) '(defun f (x) "Doc." (bar)))))
  ;; a change deep inside keeps every other form in place
  (should (equal (mapcar #'mutante-mutant-form
                         (mutante-tests--mutants
                          "(defun f (x)\n  (let ((y (car x)))\n    (foo)\n    (< y 1)))"
                          '(swap boundary drop-form)))
                 '((defun f (x) (let ((y (cdr x))) (foo) (< y 1)))
                   (defun f (x) (let ((y (car x))) (< y 1)))
                   (defun f (x) (let ((y (car x))) (foo)))
                   (defun f (x) (let ((y (car x))) (foo) (<= y 1))))))
  ;; a string that ends the body is its value, not a docstring
  (should (equal (mutante-tests--changes "(defun f () \"value\")" '(string))
                 '((string "value" "")))))

(ert-deftest mutante-defuns-and-files ()
  (let ((source "(defun keep-me () 1)\n(defun skip-me () 2)\n(defvar not-a-defun 3)\n(cl-defun also-me (&key (k 4)) k)\n(define-minor-mode mode-me \"Doc.\" :global t (foo 5))"))
    (should (equal (seq-uniq (mapcar #'mutante-mutant-defun (mutante-tests--mutants source)))
                   '(keep-me skip-me also-me mode-me)))
    (should (equal (seq-uniq (mapcar #'mutante-mutant-defun
                                     (mutante-tests--mutants source nil "me\\'")))
                   '(keep-me skip-me also-me mode-me)))
    (should (equal (seq-uniq (mapcar #'mutante-mutant-defun
                                     (mutante-tests--mutants source nil "\\`keep")))
                   '(keep-me)))
    (should (equal (seq-uniq (mapcar #'mutante-mutant-defun
                                     (mutante-tests--mutants source nil "\\`mode-me\\'")))
                   '(mode-me)))
    (should-not (mutante-mutant-lexical (car (mutante-tests--mutants source))))))

;;;; Options and reports

(ert-deftest mutante-parse-args ()
  (should (equal (mutante--parse-args
                  '("--jobs" "2" "--operators" "boundary,swap" "a.el" "b.el" "--" "t.el"))
                 '(:files ("a.el" "b.el") :tests ("t.el") :operators (boundary swap) :jobs 2)))
  (should (equal (plist-get (mutante--parse-args '("--timeout-factor" "1.5")) :timeout-factor)
                 1.5))
  (should-error (mutante--parse-args '("--nope" "a.el")))
  (should-error (mutante--parse-args '("--jobs")))
  (should-error (mutante--parse-args '("--jobs" "many")))
  (should-error (mutante--options nil nil '(:operators (boundary nope)))))

(ert-deftest mutante-exit-codes ()
  (let ((with (lambda (&rest outcomes)
                (list :results (mapcar (lambda (o) (cons nil (list :outcome o))) outcomes)))))
    (should (= 0 (mutante-exit-code (funcall with 'killed 'unviable))))
    (should (= 2 (mutante-exit-code (funcall with 'killed 'survived 'timeout))))
    (should (= 2 (mutante-exit-code (funcall with 'no-coverage))))
    (should (= 3 (mutante-exit-code (funcall with 'killed 'timeout))))
    (should (= 1 (mutante-exit-code '(:failure "x"))))
    (should (= 4 (mutante-exit-code '(:failure "x" :baseline-failed t))))))

(ert-deftest mutante-summary ()
  (let ((results (mapcar (lambda (o) (cons nil (list :outcome o)))
                         '(killed killed killed timeout survived no-coverage unviable))))
    (should (equal (mutante--summary results 75)
                   '("mutante: 7 mutants: 3 killed, 1 survived, 1 no-coverage, 1 timeout, 1 unviable (0:01:15)"
                     "mutante: score 66.7% (4 of 6 detected), covered score 80.0%")))))

(ert-deftest mutante-seeds-calls-without-one ()
  (let ((advice (mutante--seeded 7))
        (keys (lambda (_n _property &rest keys) keys)))
    (should (equal (funcall advice keys 100 'p) '(:seed 7)))
    (should (equal (funcall advice keys 100 'p :seed nil :max-size 5) '(:seed 7 :seed nil :max-size 5)))
    (should (equal (funcall advice keys 100 'p :seed 3) '(:seed 3)))))

(ert-deftest mutante-command-line-prefix ()
  (let ((noninteractive t)
        (user-emacs-directory "/sandbox/")
        (command-line-args '("emacs" "--eval" "(setq x 1)" "-L" "." "-l" "mutante"
                             "-f" "mutante-batch-and-exit" "a.el" "--" "t.el")))
    (should (equal (cdr (mutante--command-line-prefix))
                   '("-Q" "--batch" "--init-directory" "/sandbox/"
                     "--eval" "(setq x 1)" "-L" "." "-l" "mutante"))))
  (let ((noninteractive t)
        (command-line-args '("emacs" "-l" "x" "-f" "ert-run-tests-batch-and-exit")))
    (should-not (mutante--command-line-prefix))))

(ert-deftest mutante-reads-what-a-worker-sends ()
  "The parent reads a worker's message, whole or split across output chunks."
  (let* ((line (cl-letf (((symbol-function 'send-string-to-terminal) #'identity))
                 (mutante--send '(:error "boom"))))
         (run (mutante--run-create :printer #'ignore))
         (worker (mutante--worker-create)))
    (mutante--receive run worker (concat "suite output\n" (substring line 0 5)))
    (should-not (mutante--run-failure run))
    (mutante--receive run worker (substring line 5))
    (should (equal (mutante--run-failure run) "a worker failed: boom"))
    (should (equal (mutante--worker-log worker) '("suite output")))))

(ert-deftest mutante-receive-logs-the-last-twenty-lines ()
  (let ((run (mutante--run-create :printer #'ignore))
        (worker (mutante--worker-create)))
    (mutante--receive run worker (mapconcat #'number-to-string (number-sequence 1 25) "\n"))
    (should (equal (mutante--worker-log worker)
                   (mapcar #'number-to-string (number-sequence 24 5 -1))))
    (should (equal (mutante--worker-output worker) "25"))))

;;;; Whole runs

(defun mutante-tests--run (tests &rest options)
  "Run mutante on emf.el against the fixture files TESTS with OPTIONS.
Return the outcome plist and the lines it printed, as (OUTCOME . LINES)."
  (apply #'mutante-tests--run-file "emf.el" tests options))

(defun mutante-tests--run-file (file tests &rest options)
  "Run mutante on the fixture FILE against the fixture files TESTS with OPTIONS.
Return the outcome plist and the lines it printed, as (OUTCOME . LINES)."
  (let* ((lines nil)
         (outcome (apply #'mutante-run
                         (list (expand-file-name file mutante-tests--fixtures))
                         (mapcar (lambda (f) (expand-file-name f mutante-tests--fixtures)) tests)
                         :timeout-constant 1
                         :printer (lambda (line) (push line lines))
                         options)))
    (cons outcome (reverse lines))))

(defun mutante-tests--outcome-of (outcome defun operator original)
  "Return the outcome of the mutant of DEFUN by OPERATOR on ORIGINAL in OUTCOME."
  (plist-get (thread-last
               (plist-get outcome :results)
               (seq-find (lambda (pair)
                           (let ((m (car pair)))
                             (and (eq (mutante-mutant-defun m) defun)
                                  (eq (mutante-mutant-operator m) operator)
                                  (equal (mutante-mutant-original m) original)))))
               (cdr))
             :outcome))

(defun mutante-tests--counts (outcome)
  "Return the number of results of each kind in OUTCOME."
  (mapcar (lambda (o) (cons o (mutante--count (plist-get outcome :results) o)))
          '(killed survived no-coverage timeout unviable)))

(ert-deftest mutante-run-ert-suite ()
  (pcase-let ((`(,outcome . ,lines) (mutante-tests--run '("emf-ert.el"))))
    (should-not (plist-get outcome :failure))
    (should (equal (mutante-tests--counts outcome)
                   '((killed . 14) (survived . 2) (no-coverage . 3) (timeout . 1) (unviable . 1))))
    (should (eq 'survived (mutante-tests--outcome-of outcome 'emf-small-p 'boundary '(< n 10))))
    (should (eq 'killed (mutante-tests--outcome-of outcome 'emf-small-p 'negation '(< n 10))))
    (should (eq 'unviable (mutante-tests--outcome-of outcome 'emf-describe 'string "small")))
    (should (eq 'timeout (mutante-tests--outcome-of outcome 'emf-count-down 'arithmetic '(1- i))))
    (should (eq 'no-coverage (mutante-tests--outcome-of outcome 'emf-unused 'body '(progn (* x 2)))))
    (should (= 2 (mutante-exit-code outcome)))
    (should (member "emf.el:20:3: survived boundary (< n 10) -> (<= n 10) in emf-small-p (2 tests ran)"
                    (mapcar (lambda (line) (replace-regexp-in-string "\\`.*/" "" line)) lines)))
    (should (string-match-p "score 75.0% (15 of 20 detected)" (car (last lines))))))

(ert-deftest mutante-run-buttercup-suite-in-parallel ()
  (skip-unless (locate-library "buttercup"))
  (pcase-let ((`(,outcome . ,_) (mutante-tests--run '("emf-buttercup.el") :jobs 2)))
    (should-not (plist-get outcome :failure))
    ;; `emf-count-down' runs only in a before-all, so its mutants survive
    (should (equal (mutante-tests--counts outcome)
                   '((killed . 6) (survived . 10) (no-coverage . 3) (timeout . 1) (unviable . 1))))
    (should (eq 'survived (mutante-tests--outcome-of outcome 'emf-count-down 'negation '(< 0 i))))))

(ert-deftest mutante-run-grades-cl-loop-clauses-and-mode-bodies ()
  (pcase-let ((`(,outcome . ,_) (mutante-tests--run-file "emf-loop.el" '("emf-loop-ert.el"))))
    (should-not (plist-get outcome :failure))
    (should (equal (mutante-tests--counts outcome)
                   '((killed . 8) (survived . 2) (no-coverage . 0) (timeout . 0) (unviable . 0))))
    (should (eq 'survived (mutante-tests--outcome-of outcome 'emf-loop-small 'boundary '(< x 10))))
    (should (eq 'killed (mutante-tests--outcome-of outcome 'emf-loop-small 'negation '(< x 10))))
    ;; the condition mutant before it leaves both hooks on, which the
    ;; worker takes back by switching the restored mode off
    (should (eq 'killed (mutante-tests--outcome-of outcome 'emf-loop-mode 'drop-form
                                                   '(add-hook 'emf-loop-hook #'ignore))))))

(ert-deftest mutante-run-ends-a-buttercup-run-at-its-first-failure ()
  (skip-unless (locate-library "buttercup"))
  (let* ((log (make-temp-file "mutante-stop-" nil ".log"))
         (process-environment (cons (concat "EMF_STOP_LOG=" log) process-environment)))
    (unwind-protect
        (let ((outcome (mutante-run
                        (list (expand-file-name "emf-stop.el" mutante-tests--fixtures))
                        (list (expand-file-name "emf-stop-buttercup.el" mutante-tests--fixtures))
                        :printer #'ignore)))
          (should (equal (mutante-tests--counts outcome)
                         '((killed . 2) (survived . 0) (no-coverage . 0) (timeout . 0) (unviable . 0))))
          ;; the baseline runs every spec; each mutant stops at the first,
          ;; and the after-all still runs
          (should (equal (with-temp-buffer (insert-file-contents log) (buffer-string))
                         "later\nlast\nafter-all\nafter-all\nafter-all\n")))
      (delete-file log))))

(ert-deftest mutante-run-stops-when-the-tests-fail-unmutated ()
  (let ((tests (make-temp-file "mutante-red-" nil ".el"
                               "(require 'emf)\n(ert-deftest mutante-red () (should (emf-small-p 30)))")))
    (unwind-protect
        (pcase-let ((`(,outcome . ,lines) (mutante-tests--run (list tests))))
          (should (plist-get outcome :baseline-failed))
          (should (= 4 (mutante-exit-code outcome)))
          (should (member "mutante: the tests fail before any mutation: mutante-red" lines)))
      (delete-file tests))))

(ert-deftest mutante-run-reports-a-suite-that-does-not-load ()
  (let ((tests (make-temp-file "mutante-broken-" nil ".el" "(error \"Broken suite\")")))
    (unwind-protect
        (pcase-let ((`(,outcome . ,_) (mutante-tests--run (list tests))))
          (should (string-match-p "Broken suite" (plist-get outcome :failure)))
          (should (= 1 (mutante-exit-code outcome))))
      (delete-file tests))))

;;;; The Agent Skill

(ert-deftest mutante-skill-keeps-the-agent-skills-limits ()
  "A client skips a skill outside the limits agentskills.io sets."
  (let* ((lines (with-temp-buffer
                  (insert-file-contents
                   (expand-file-name "../../skills/mutante/SKILL.md" mutante-tests--fixtures))
                  (split-string (buffer-string) "\n")))
         (front (seq-take-while (lambda (line) (not (equal line "---"))) (cdr lines)))
         (field (lambda (key)
                  (seq-some (lambda (line)
                              (when (string-prefix-p (concat key ": ") line)
                                (substring line (+ 2 (length key)))))
                            front))))
    (should (equal "---" (car lines)))
    (should (equal "mutante" (funcall field "name")))
    (should (<= 1 (length (funcall field "description")) 1024))
    (should (< (length lines) 500))))

(provide 'mutante-tests)
;;; mutante-tests.el ends here
