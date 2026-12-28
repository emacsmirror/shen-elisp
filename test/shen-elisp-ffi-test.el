;;; shen-elisp-ffi-test.el --- Test shen-elisp FFI  -*- lexical-binding: t; -*-
;; Copyright (C) 2026  Pierre Rouleau

;; Author: Pierre Rouleau <prouleau001@gmail.com>
;; URL: https://github.com/pierre-rouleau/shen-elisp
;; Created   : Saturday, December 19 2026.
;; Version: 0.2.1
;; Package-Version: 20261222.1526
;; Keywords: languages, shen, elisp
;; Package-Requires: ((emacs "25.1"))
;; SPDX-License-Identifier: BSD-3-Clause

;; This file is part of the SHEN-ELISP package.
;; This file is not part of GNU Emacs.

;;; --------------------------------------------------------------------------
;;; Commentary:
;;
;;

;;; --------------------------------------------------------------------------
;;; Dependencies:
;;
;;
(require 'ert)
(require 'shen-elisp-ffi)
(require 'shen-elisp-batch)

;;; --------------------------------------------------------------------------
;;; Code:
;;


(ert-deftest shen-elisp-ffi-both-directions ()
  "Call Elisp from Shen and Shen from Elisp."
  (let* ((symbols '(shen/elisp.ert-concat
                    shen/elisp.ert-string-equal?
                    shen/ert-ffi-double))
         (saved
          (mapcar (lambda (symbol)
                    (cons symbol
                          (and (fboundp symbol)
                               (symbol-function symbol))))
                  symbols)))
    (unwind-protect
        (progn
          ;; Register Elisp functions for calls from Shen.
          (shen-export-elisp elisp.ert-concat concat nil 2)
          (shen-export-elisp elisp.ert-string-equal? string= t 2)

          (should
           (equal (shen/batch-eval-source
                   "(elisp.ert-concat \"Hello, \" \"Shen!\")")
                  "Hello, Shen!"))
          (should
           (eq (shen/batch-eval-source
                "(elisp.ert-string-equal? \"a\" \"a\")")
               'true))
          (should
           (eq (shen/batch-eval-source
                "(elisp.ert-string-equal? \"a\" \"b\")")
               'false))

          ;; Call an Elisp function without registering it.
          (should
           (equal (shen/batch-eval-source
                   "(elisp.call \"concat\" [\"Hello, \" \"Shen!\"])")
                  "Hello, Shen!"))

          ;; Call a built-in Shen function from Elisp.
          (should (equal (shen-funcall 'append '(1 2) '(3 4))
                         '(1 2 3 4)))

          ;; Define a function in Shen, then call it from Elisp.
          (shen/batch-eval-source
           "(define ert-ffi-double X -> (* X 2))")
          (should (= (shen-funcall 'ert-ffi-double 21) 42))
          (should (= (shen-funcall "ert-ffi-double" 3) 6)))
      (dolist (entry saved)
        (if (cdr entry)
            (fset (car entry) (cdr entry))
          (fmakunbound (car entry)))))))

;; ---------------------------------------------------------------------------
(provide 'shen-elisp-ffi-test)
;;; shen-elisp-ffi-test.el ends here
