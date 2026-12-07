;;; emf-stop-buttercup.el --- Specs that log the runs of their later specs -*- lexical-binding: t; -*-

;;; Code:

(require 'buttercup)
(require 'emf-stop)

(defun emf-stop-log (line)
  "Append LINE to the file that $EMF_STOP_LOG names."
  (write-region (concat line "\n") nil (getenv "EMF_STOP_LOG") t 'silent))

(describe "emf-stop"
  (after-all (emf-stop-log "after-all"))
  (describe "inner"
    (it "checks the value" (expect (emf-stop-value) :to-equal 1))
    (it "comes later" (emf-stop-value) (emf-stop-log "later")))
  (it "comes last" (emf-stop-value) (emf-stop-log "last")))

(provide 'emf-stop-buttercup)
;;; emf-stop-buttercup.el ends here
