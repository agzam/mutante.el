;;; emf-ert.el --- ERT tests of emf.el -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'emf)

(ert-deftest emf-small ()
  (should (emf-small-p 3))
  (should-not (emf-small-p 30)))

(ert-deftest emf-labels ()
  (should (equal "small" (emf-describe 3)))
  (should (equal "large" (emf-describe 30))))

(ert-deftest emf-count ()
  (should (= 3 (emf-count-down 3))))

(provide 'emf-ert)
;;; emf-ert.el ends here
