;;; emf-loop.el --- A cl-loop and a minor mode for mutante's tests to mutate -*- lexical-binding: t; -*-

;;; Commentary:

;; Each form gives mutante one outcome to produce: `emf-loop-small' has a
;; boundary in a `cl-loop' clause that no test checks, and the tests kill
;; every mutant of the body of `emf-loop-mode', though its condition
;; mutant leaves the mode's hooks on.

;;; Code:

(require 'cl-lib)

(defun emf-loop-small (xs)
  "Return the elements of XS below 10."
  (cl-loop for x in xs
           when (< x 10) collect x))

(defvar emf-loop-hook nil
  "The hook `emf-loop-mode' fills while it is on.")

(define-minor-mode emf-loop-mode
  "Put `ignore' and `identity' on `emf-loop-hook' while this mode is on."
  :global t
  :group 'lisp
  (if emf-loop-mode
      (progn (add-hook 'emf-loop-hook #'ignore)
             (add-hook 'emf-loop-hook #'identity))
    (remove-hook 'emf-loop-hook #'ignore)
    (remove-hook 'emf-loop-hook #'identity)))

(provide 'emf-loop)
;;; emf-loop.el ends here
