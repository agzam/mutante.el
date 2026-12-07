;;; emf.el --- Code for el-mutante's own tests to mutate -*- lexical-binding: t; -*-

;;; Commentary:

;; Each defun gives el-mutante one outcome to produce: `emf-small-p' has a
;; boundary no test checks, `emf-describe' a macro that rejects an empty
;; label, `emf-count-down' a loop that never ends when mutated, and no
;; test calls `emf-unused'.

;;; Code:

(defmacro emf--label (name)
  "Expand to NAME, a string that must not be empty."
  (when (string-empty-p name)
    (error "Empty label"))
  name)

(defun emf-small-p (n)
  "Return non-nil when N is below 10."
  (< n 10))

(defun emf-describe (n)
  "Return a label for N."
  (if (emf-small-p n) (emf--label "small") "large"))

(defun emf-count-down (n)
  "Return the number of steps from N down to 0."
  (let ((i n)
        (steps 0))
    (while (< 0 i)
      (setq i (1- i)
            steps (1+ steps)))
    steps))

(defun emf-unused (x)
  "Return X doubled; no test calls this."
  (* x 2))

(provide 'emf)
;;; emf.el ends here
