;;; bg-build-mode-tests.el --- Tests for background build diagnostics  -*- lexical-binding: t; -*-
;; MLton is released under a HPND-style license.
;; See the file MLton-LICENSE for details.

;; From ide/emacs:
;; emacs -Q --batch -L . -l tests/bg-build-mode-tests.el -f ert-run-tests-batch-and-exit

(require 'ert)
(require 'bg-build-mode)

(defun bg-build-test-output (&rest lines)
  (insert "Compiling project:\n\n")
  (dolist (line lines)
    (insert line "\n"))
  (compilation-mode)
  (setq-local compilation-error-regexp-alist
              '(("^Error: \\(.+\\) \\([0-9]+\\)\\.\\([0-9]+\\)\\(?:-\\([0-9]+\\)\\.\\([0-9]+\\)\\)?\\.$"
                 1 (2 . 4) (3 . 5)))))

(ert-deftest bg-build-range-has-one-start ()
  (with-temp-buffer
    (bg-build-test-output "Error: sample.sml 2.9-2.13.")
    (should (equal (bg-build-parse-messages)
                   (list (cons (file-truename "sample.sml") '(2 . 8)))))))

(ert-deftest bg-build-keeps-messages-at-the-same-location ()
  (with-temp-buffer
    (bg-build-test-output "Error: sample.sml 2.9." "Error: sample.sml 2.9.")
    (should (= 2 (length (bg-build-parse-messages))))))

(ert-deftest bg-build-tracks-make-directories ()
  (with-temp-buffer
    (bg-build-test-output
     (format "make[1]: Entering directory '%s'" (expand-file-name "sub"))
     "Error: sample.sml 1.1."
     (format "make[1]: Leaving directory '%s'" (expand-file-name "sub"))
     "Error: sample.sml 2.1.")
    (should (equal (bg-build-parse-messages)
                   (list (cons (file-truename "sub/sample.sml") '(1 . 0))
                         (cons (file-truename "sample.sml") '(2 . 0)))))))

(ert-deftest bg-build-navigation-does-not-recount-errors ()
  (with-temp-buffer
    (bg-build-test-output "Error: sample.sml 2.9-2.13.")
    (bg-build-parse-messages)
    (should (= 1 compilation-num-errors-found))
    (compilation-next-error 1 nil (point-min))
    (should (= 1 compilation-num-errors-found))))
