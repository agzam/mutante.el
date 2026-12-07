;;; emf-stop.el --- Code whose mutants the first spec kills -*- lexical-binding: t; -*-

;;; Commentary:

;; emf-stop-buttercup.el logs each run of its later specs, so a test can
;; see that a run ends at the first failure.

;;; Code:

(defun emf-stop-value ()
  "Return 1."
  1)

(provide 'emf-stop)
;;; emf-stop.el ends here
