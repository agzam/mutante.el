;;; emf-loop-ert.el --- ERT tests of emf-loop.el -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'emf-loop)

(ert-deftest emf-loop-small ()
  (should (equal '(3) (emf-loop-small '(3 30)))))

(ert-deftest emf-loop-mode ()
  (unwind-protect
      (progn
        (emf-loop-mode 1)
        (should (equal '(identity ignore) emf-loop-hook))
        (emf-loop-mode -1)
        (should-not emf-loop-hook))
    (emf-loop-mode -1)))

(provide 'emf-loop-ert)
;;; emf-loop-ert.el ends here
