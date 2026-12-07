;;; emf-buttercup.el --- buttercup specs of emf.el -*- lexical-binding: t; -*-

;;; Code:

(require 'buttercup)
(require 'emf)

(describe "emf"
  (describe "with a counter set up before all specs"
    (before-all (emf-count-down 2))
    (it "knows small numbers"
      (expect (emf-small-p 3) :to-be-truthy)
      (expect (emf-small-p 30) :not :to-be-truthy)))
  (it "labels numbers"
    (expect (emf-describe 3) :to-equal "small")
    (expect (emf-describe 30) :to-equal "large")))

(provide 'emf-buttercup)
;;; emf-buttercup.el ends here
