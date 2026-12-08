;;; mutante-mutate.el --- Mutants of the defuns in a file -*- lexical-binding: t; -*-
;;
;; Copyright (C) 2026 Ag Ibragimov
;;
;; Author: Ag Ibragimov <agzam.ibragimov@gmail.com>
;; Assisted-by: ECA:claude-opus-5-5
;; Maintainer: Ag Ibragimov <agzam.ibragimov@gmail.com>
;; Homepage: https://github.com/agzam/mutante.el
;;
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; This file is not part of GNU Emacs.
;;
;;; Commentary:
;;
;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)

(cl-defstruct (mutante-mutant (:constructor mutante-mutant-create)
                              (:copier nil))
  "One change to one defun.
FORM is the changed defun, ORIGINAL and MUTANT the subforms a report shows."
  file defun line column operator original mutant form lexical)

(defconst mutante-operators
  '(boundary negation logical condition boolean arithmetic number string
             swap drop-form clause body)
  "Every operator family mutante knows.")

(defconst mutante--heads
  '((boundary (< . <=) (<= . <) (> . >=) (>= . >))
    (negation (< . >=) (<= . >) (> . <=) (>= . <) (= . /=) (/= . =))
    (logical (and . or) (or . and))
    (arithmetic (+ . -) (- . +) (* . /) (/ . *) (1+ . 1-) (1- . 1+)
                (max . min) (min . max))
    (swap (car . cdr) (cdr . car) (car-safe . cdr-safe) (cdr-safe . car-safe)
          (string-prefix-p . string-suffix-p) (string-suffix-p . string-prefix-p)
          (seq-filter . seq-remove) (seq-remove . seq-filter)
          (cl-remove-if . cl-remove-if-not) (cl-remove-if-not . cl-remove-if)
          (seq-some . seq-every-p) (seq-every-p . seq-some)
          (cl-some . cl-every) (cl-every . cl-some)
          (seq-take . seq-drop) (seq-drop . seq-take)
          (string-trim-left . string-trim-right) (string-trim-right . string-trim-left)
          (upcase . downcase) (downcase . upcase)
          (point-min . point-max) (point-max . point-min)
          (pos-bol . pos-eol) (pos-eol . pos-bol)
          (line-beginning-position . line-end-position)
          (line-end-position . line-beginning-position)
          (bolp . eolp) (eolp . bolp) (bobp . eobp) (eobp . bobp)
          (re-search-forward . re-search-backward)
          (re-search-backward . re-search-forward)
          (search-forward . search-backward) (search-backward . search-forward)))
  "Operator families that replace the head of a call, as (FAMILY (OLD . NEW)...).")

(defconst mutante--quiet-strings '(error user-error message warn)
  "Functions whose first argument, a message format, mutante leaves alone.")

(defconst mutante--opaque
  '(quote \` interactive declare rx pcase-defmacro)
  "Heads of forms mutante does not look into.")

(defconst mutante--loop-values
  '(in on in-ref of of-ref across across-ref from upfrom downfrom to upto downto
       above below by = then repeat while until always never thereis if when unless
       collect collecting append appending nconc nconcing concat concating
       vconcat vconcating sum summing count counting maximize maximizing
       minimize minimizing return)
  "`cl-loop' keywords followed by a form the loop evaluates.")

(defconst mutante--loop-bodies '(do doing initially finally)
  "`cl-loop' keywords followed by forms the loop evaluates, one or more.")

(defconst mutante--loop-names '(for as with into named)
  "`cl-loop' keywords followed by a variable, a pattern or a name.")

(defconst mutante--bodies
  '((progn . 1) (save-excursion . 1) (save-restriction . 1) (save-match-data . 1)
    (with-temp-buffer . 1) (with-silent-modifications . 1)
    (save-window-excursion . 1) (with-output-to-string . 1)
    (with-current-buffer . 2) (with-syntax-table . 2) (with-temp-file . 2)
    (while . 2) (catch . 2) (prog1 . 2) (unwind-protect . 2) (let-alist . 2)
    (cl-block . 2))
  "Forms whose arguments from an index on are a body, as (HEAD . INDEX).
Arguments before the index are evaluated forms too.")

;;;; Sites

;; A site is one change at PATH, a list of indexes from the defun form: :new
;; replaces the subform there, :drop removes it, :tail replaces it and every
;; form after it with a list.

(defun mutante--path (path &rest more)
  "Return PATH extended with the indexes MORE."
  (append path more))

(defun mutante--new (operator path new)
  "Return a site of OPERATOR that puts NEW at PATH."
  (list :operator operator :path path :new new))

(defun mutante--get-in (form path)
  "Return the subform of FORM at PATH."
  (seq-reduce (lambda (sub i) (nth i sub)) path form))

(defun mutante--update-in (form path fn)
  "Return FORM with the subform at PATH replaced by FN applied to it."
  (if path
      (let ((i (car path)))
        (append (seq-take form i)
                (list (mutante--update-in (nth i form) (cdr path) fn))
                (nthcdr (1+ i) form)))
    (funcall fn form)))

(defun mutante--apply (form site)
  "Return FORM changed by SITE."
  (let* ((path (plist-get site :path))
         (parent (butlast path))
         (i (car (last path))))
    (cond
     ((plist-get site :drop)
      (mutante--update-in form parent
                          (lambda (sub) (append (seq-take sub i) (nthcdr (1+ i) sub)))))
     ((plist-member site :tail)
      (mutante--update-in form parent
                          (lambda (sub) (append (seq-take sub i) (plist-get site :tail)))))
     (t (mutante--update-in form path (lambda (_) (plist-get site :new)))))))

(defun mutante--shown (form site)
  "Return (ORIGINAL . MUTANT), the part of FORM before and after SITE."
  (let ((path (plist-get site :path)))
    (cond
     ((plist-get site :drop) (cons (mutante--get-in form path) 'removed))
     ((plist-member site :tail)
      (cons (cons 'progn (nthcdr (car (last path)) (mutante--get-in form (butlast path))))
            (car (plist-get site :tail))))
     (t (cons (mutante--get-in form path) (plist-get site :new))))))

;;;; Walking evaluated forms

(defun mutante--walk-from (form path start)
  "Return the sites of the elements of FORM, at PATH, from index START on."
  (seq-mapcat (lambda (i) (mutante--walk (nth i form) (mutante--path path i)))
              (number-sequence start (1- (length form)))))

(defun mutante--walk-body (form path start &optional end)
  "Return the sites of the body of FORM, at PATH, from index START on.
The body ends before index END, or with FORM.  A body of two forms or
more also gets a drop-form site per form."
  (let ((stop (or end (length form))))
    (append (when (< 1 (- stop start))
              (mapcar (lambda (i) (list :operator 'drop-form :path (mutante--path path i)
                                        :drop t))
                      (number-sequence start (1- stop))))
            (mutante--walk-from (seq-take form stop) path start))))

(defun mutante--walk-at (form path i)
  "Return the sites of element I of FORM, at PATH, if it has one."
  (when (< i (length form))
    (mutante--walk (nth i form) (mutante--path path i))))

(defun mutante--walk-bindings (bindings path)
  "Return the sites of the init forms in BINDINGS, the list at PATH.
A binding is VAR, (VAR), (VAR INIT) or, in `when-let*' and kin, (INIT)."
  (when (proper-list-p bindings)
    (seq-mapcat (lambda (i)
                  (let ((binding (nth i bindings)))
                    (pcase binding
                      (`(,_var ,_init) (mutante--walk-at binding (mutante--path path i) 1))
                      (`(,init) (and (consp init)
                                     (mutante--walk-at binding (mutante--path path i) 0))))))
                (number-sequence 0 (1- (length bindings))))))

(defun mutante--walk-if-let (form path)
  "Return the sites of FORM, an `if-let*', `when-let*' or kin at PATH.
`if-let' and `when-let' also take one binding, (VAR INIT), as the spec."
  (let* ((spec (nth 1 form))
         (single (and (memq (car form) '(if-let when-let))
                      (consp spec) (symbolp (car spec)) (cdr spec) (null (cddr spec)))))
    (append (if single
                (mutante--walk-at spec (mutante--path path 1) 1)
              (mutante--walk-bindings spec (mutante--path path 1)))
            (if (memq (car form) '(if-let* if-let))
                (append (mutante--walk-at form path 2) (mutante--walk-body form path 3))
              (mutante--walk-body form path 2)))))

(defun mutante--walk-clauses (form path start test)
  "Return the sites of the clauses of FORM, at PATH, from index START on.
With TEST, a clause's first element is a form, as in `cond'; otherwise it
is a pattern.  With two clauses or more, each gets a clause site too."
  (let ((indexes (number-sequence start (1- (length form)))))
    (append (when (< 1 (length indexes))
              (mapcar (lambda (i) (list :operator 'clause :path (mutante--path path i) :drop t))
                      indexes))
            (seq-mapcat (lambda (i)
                          (let ((clause (nth i form))
                                (at (mutante--path path i)))
                            (when (and (consp clause) (proper-list-p clause))
                              (append (when test (mutante--walk-at clause at 0))
                                      (mutante--walk-body clause at 1)))))
                        indexes))))

(defun mutante--body-start (form start)
  "Return the index where the body of FORM begins, looking from START.
A docstring followed by more forms, `declare' and `interactive' come first."
  (named-let skip ((i start))
    (let ((sub (nth i form)))
      (if (or (and (stringp sub) (nthcdr (1+ i) form))
              (memq (car-safe sub) '(declare interactive)))
          (skip (1+ i))
        i))))

(defun mutante--walk-lambda (form path)
  "Return the sites of the body of FORM, a lambda at PATH."
  (mutante--walk-body form path (mutante--body-start form 2)))

(defun mutante--walk-loop (form path)
  "Return the sites of FORM, a `cl-loop' at PATH.
The form after a value keyword is walked, and the forms after `do' are a
body; keywords, variables and destructuring patterns stay."
  (named-let next ((i 1) (sites nil))
    (let ((word (nth i form)))
      (cond
       ((<= (length form) i) sites)
       ((memq word mutante--loop-names) (next (+ i 2) sites))
       ((memq word mutante--loop-values)
        (next (+ i 2) (append sites (mutante--walk-at form path (1+ i)))))
       ((memq word mutante--loop-bodies)
        (let ((end (named-let run ((j (1+ i)))
                     (if (consp (nth j form)) (run (1+ j)) j))))
          (next end (append sites (mutante--walk-body form path (1+ i) end)))))
       (t (next (1+ i) sites))))))

(defun mutante--head-sites (form path)
  "Return the sites that replace the head of FORM, a call at PATH."
  (let ((head (car form))
        (argc (length (cdr form))))
    (seq-keep (lambda (family)
                (when-let* ((new (alist-get head (cdr family))))
                  (when (pcase (car family)
                          ('negation (or (not (memq head '(= /=))) (= argc 2)))
                          ('logical (<= 2 argc))
                          ('boundary (<= 2 argc))
                          (_ t))
                    (mutante--new (car family) path (cons new (cdr form))))))
              mutante--heads)))

(defun mutante--walk-call (form path)
  "Return the sites of FORM, a list in an evaluated place, at PATH."
  (let ((head (car form)))
    (pcase head
      ((guard (memq head mutante--opaque)) nil)
      ('lambda (mutante--walk-lambda form path))
      ('cl-loop (mutante--walk-loop form path))
      ((or 'let 'let*)
       (append (mutante--walk-bindings (nth 1 form) (mutante--path path 1))
               (mutante--walk-body form path 2)))
      ((or 'if-let* 'when-let* 'and-let* 'while-let 'if-let 'when-let)
       (mutante--walk-if-let form path))
      ((or 'pcase-let 'pcase-let*)
       (append (seq-mapcat (lambda (i)
                             (mutante--walk-at (nth i (nth 1 form))
                                               (mutante--path path 1 i) 1))
                           (number-sequence 0 (1- (length (nth 1 form)))))
               (mutante--walk-body form path 2)))
      ((or 'dolist 'dotimes 'pcase-dolist 'seq-doseq 'cl-dolist 'cl-dotimes)
       (append (mutante--walk-at (nth 1 form) (mutante--path path 1) 1)
               (mutante--walk-at (nth 1 form) (mutante--path path 1) 2)
               (mutante--walk-body form path 2)))
      ((or 'seq-let 'cl-destructuring-bind)
       (append (mutante--walk-at form path 2) (mutante--walk-body form path 3)))
      ('named-let
       (append (mutante--walk-bindings (nth 2 form) (mutante--path path 2))
               (mutante--walk-body form path 3)))
      ((or 'cl-flet 'cl-labels 'cl-letf 'cl-letf* 'cl-macrolet 'cl-symbol-macrolet)
       (mutante--walk-body form path 2))
      ('cond (mutante--walk-clauses form path 1 t))
      ((or 'pcase 'pcase-exhaustive 'cl-case 'cl-ecase 'cl-typecase 'cl-etypecase)
       (append (mutante--walk-at form path 1) (mutante--walk-clauses form path 2 nil)))
      ('condition-case
       (append (mutante--walk-at form path 2)
               (seq-mapcat (lambda (i)
                             (mutante--walk-body (nth i form) (mutante--path path i) 1))
                           (number-sequence 3 (1- (length form))))))
      ('setf
       (seq-mapcat (lambda (i) (mutante--walk-at form path i))
                   (number-sequence 2 (1- (length form)) 2)))
      ((or 'cl-incf 'cl-decf) (mutante--walk-at form path 2))
      ('push (mutante--walk-at form path 1))
      ('pop nil)
      ('if
       (append (list (mutante--new 'condition path
                                   (append (list 'if (list 'not (nth 1 form))) (nthcdr 2 form))))
               (mutante--walk-at form path 1)
               (mutante--walk-at form path 2)
               (mutante--walk-body form path 3)))
      ((or 'when 'unless)
       (append (list (mutante--new 'condition path
                                   (cons (if (eq head 'when) 'unless 'when) (cdr form))))
               (mutante--walk-at form path 1)
               (mutante--walk-body form path 2)))
      ((or 'not 'null)
       (append (when (= (length form) 2)
                 (list (mutante--new 'boolean path (nth 1 form))))
               (mutante--walk-from form path 1)))
      ((guard (assq head mutante--bodies))
       (let ((start (alist-get head mutante--bodies)))
         (append (mutante--walk-from (seq-take form start) path 1)
                 (mutante--walk-body form path start))))
      ((pred symbolp)
       (append (mutante--head-sites form path)
               (mutante--walk-from form path
                                   (if (and (memq head mutante--quiet-strings)
                                            (stringp (nth 1 form)))
                                       2 1))))
      (_ (mutante--walk-from form path 1)))))

(defun mutante--walk (form path)
  "Return the sites of FORM, a form in an evaluated place, at PATH."
  (cond
   ((eq form t) (list (mutante--new 'boolean path nil)))
   ((null form) (list (mutante--new 'boolean path t)))
   ((integerp form) (list (mutante--new 'number path (if (= form 1) 0 (1+ form)))))
   ((floatp form) (list (mutante--new 'number path (+ form 1.0))))
   ((stringp form)
    (list (mutante--new 'string path (if (string-empty-p form) "mutante" ""))))
   ((and (consp form) (proper-list-p form)) (mutante--walk-call form path))))

(defun mutante--mode-body-start (form)
  "Return the index where the body of FORM, a `define-minor-mode', begins.
As `define-minor-mode' reads it, up to three positional arguments may
follow the docstring, then keyword arguments."
  (named-let skip ((i 3) (positional 3))
    (cond ((keywordp (nth i form)) (skip (+ i 2) 0))
          ((< 0 positional) (skip (1+ i) (1- positional)))
          (t i))))

(defun mutante--defun-sites (form)
  "Return the sites of FORM, a `defun', `cl-defun' or `define-minor-mode'."
  (let* ((start (if (eq (car form) 'define-minor-mode)
                    (mutante--mode-body-start form)
                  (mutante--body-start form 3)))
         (body (nthcdr start form))
         (predicate (string-suffix-p "-p" (symbol-name (nth 1 form)))))
    (append (when (and body (not (equal body '(nil))))
              (list (list :operator 'body :path (list start) :tail '(nil))))
            (when (and body predicate (not (equal body '(t))))
              (list (list :operator 'body :path (list start) :tail '(t))))
            (mutante--walk-body form nil start))))

;;;; Positions

(defun mutante--goto-path (start path)
  "Move point to the subform at PATH of the form that begins at START."
  (goto-char start)
  (dolist (i path)
    (if (and (= i 1) (looking-at-p "#'"))
        (forward-char 2)
      (down-list 1)
      (forward-comment (buffer-size))
      (dotimes (_ i)
        (forward-sexp 1)
        (forward-comment (buffer-size))))))

(defun mutante--position (start form path)
  "Return (LINE . COLUMN) of the subform at PATH of FORM, which begins at START.
When the text there does not read as that subform, return FORM's own place."
  (save-excursion
    (let ((pos (condition-case nil
                   (progn (mutante--goto-path start path)
                          (and (equal (save-excursion (read (current-buffer)))
                                      (mutante--get-in form path))
                               (point)))
                 (error nil))))
      (goto-char (or pos start))
      (cons (line-number-at-pos) (current-column)))))

;;;; Mutants of a file

(defun mutante--top-level-forms ()
  "Return (START . FORM) for every top-level form in the current buffer."
  (goto-char (point-min))
  (named-let next ((acc nil))
    (forward-comment (buffer-size))
    (if (eobp)
        (reverse acc)
      (let* ((start (point))
             (form (read (current-buffer))))
        (next (cons (cons start form) acc))))))

(defun mutante--lexical-p ()
  "Return non-nil when the buffer's first line has `lexical-binding' on."
  (save-excursion
    (goto-char (point-min))
    (and (re-search-forward "lexical-binding: *\\([^ \t;]+\\)" (pos-eol) t)
         (not (equal (match-string 1) "nil")))))

(defun mutante-file-mutants (file &optional operators defuns)
  "Return the mutants of the top-level defuns and minor modes of FILE.
OPERATORS lists the families to use, all when nil; DEFUNS, a regexp,
keeps the defuns and modes whose names match it."
  (with-temp-buffer
    (insert-file-contents file)
    (with-syntax-table emacs-lisp-mode-syntax-table
      (setq-local parse-sexp-ignore-comments t)
      (let ((lexical (mutante--lexical-p))
            (families (or operators mutante-operators)))
        (seq-mapcat
         (lambda (top)
           (pcase-let ((`(,start . ,form) top))
             (when (and (memq (car-safe form) '(defun cl-defun define-minor-mode))
                        (symbolp (nth 1 form))
                        (or (null defuns) (string-match-p defuns (symbol-name (nth 1 form)))))
               (thread-last
                 (mutante--defun-sites form)
                 (seq-filter (lambda (site) (memq (plist-get site :operator) families)))
                 (seq-sort-by (lambda (site) (plist-get site :path)) #'mutante--path<)
                 (mapcar (lambda (site)
                           (let ((place (mutante--position start form (plist-get site :path)))
                                 (shown (mutante--shown form site)))
                             (mutante-mutant-create
                              :file file :defun (nth 1 form)
                              :line (car place) :column (cdr place)
                              :operator (plist-get site :operator)
                              :original (car shown) :mutant (cdr shown)
                              :form (mutante--apply form site) :lexical lexical))))
                 (seq-remove (lambda (m) (equal (mutante-mutant-form m) form)))
                 (mutante--uniq-forms)))))
         (mutante--top-level-forms))))))

(defun mutante--uniq-forms (mutants)
  "Return MUTANTS without those whose form repeats an earlier one."
  (seq-uniq mutants (lambda (a b) (equal (mutante-mutant-form a)
                                         (mutante-mutant-form b)))))

(defun mutante--path< (a b)
  "Return non-nil when path A comes before path B in the text."
  (cond ((null b) nil)
        ((null a) t)
        ((= (car a) (car b)) (mutante--path< (cdr a) (cdr b)))
        (t (< (car a) (car b)))))

(provide 'mutante-mutate)
;;; mutante-mutate.el ends here
