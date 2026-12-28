;;; shen-elisp-batch-test.el --- Test the shen-elisp headless CLI -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Pierre Rouleau, Reuben Brooks

;; Author: Pierre Rouleau <prouleau001@gmail.com>
;; URL: https://github.com/pierre-rouleau/shen-elisp
;; Keywords: languages, shen, elisp
;; Package-Requires: ((emacs "25.1"))
;; SPDX-License-Identifier: BSD-3-Clause

;;; Commentary:

;; ERT tests for `bin/shen-elisp' and `shen-elisp-batch.el'.

;;; Code:

(require 'ert)
(require 'shen-elisp-batch)

(defconst shen-elisp-batch-test--root
  (expand-file-name ".." (file-name-directory load-file-name)))

(defconst shen-elisp-batch-test--cli
  (expand-file-name "bin/shen-elisp" shen-elisp-batch-test--root))

(defun shen-elisp-batch-test--run-full (args &optional stdin-file)
  "Invoke `bin/shen-elisp' with ARGS, returning (EXIT-CODE STDOUT STDERR)."
  (let* ((default-directory shen-elisp-batch-test--root)
         (stderr-file (make-temp-file "shen-elisp-batch-stderr-"))
         (command (format "%s %s" (shell-quote-argument shen-elisp-batch-test--cli)
                          (mapconcat #'shell-quote-argument args " ")))
         (exit-code nil)
         (stdout nil)
         (stderr nil))
    (unwind-protect
        (progn
          (with-temp-buffer
            (setq exit-code
                  (call-process shell-file-name nil (list t stderr-file) nil
                                shell-command-switch
                                (if stdin-file
                                    (format "%s < %s" command
                                            (shell-quote-argument stdin-file))
                                  command)))
            (setq stdout (buffer-string)))
          (setq stderr (with-temp-buffer
                         (insert-file-contents stderr-file)
                         (buffer-string))))
      (delete-file stderr-file))
    (list exit-code stdout stderr)))

(defun shen-elisp-batch-test--run (args &optional stdin-file)
  "Invoke `bin/shen-elisp' with ARGS, returning (EXIT-CODE . STDOUT)."
  (let ((res (shen-elisp-batch-test--run-full args stdin-file)))
    (cons (nth 0 res) (nth 1 res))))

(defun shen-elisp-batch-test--cli-has-bignums-p ()
  "Return non-nil if the Emacs used by the CLI supports bignums.
Note: On Emacs<27.1, Emacs Lisp only supported fixed-width integers (fixnums)."
  (let* ((configured (getenv "EMACS"))
         (emacs (if (and configured (not (string= configured "")))
                    configured
                  "emacs")))
    (with-temp-buffer
      (let ((status
             (call-process
              emacs nil t nil "-Q" "--batch" "--eval"
              "(princ (if (> (1+ most-positive-fixnum) most-positive-fixnum) \"yes\" \"no\"))")))
        (unless (and (integerp status) (= status 0))
          (error "Could not detect CLI Emacs bignum support: %s" status))
        (string= (buffer-string) "yes")))))

(ert-deftest shen-elisp-batch-eval-value ()
  (should (equal (shen-elisp-batch-test--run '("eval" "-e" "(+ 40 2)"))
                 '(0 . "42\n"))))

(ert-deftest shen-elisp-batch-version ()
  (should (equal (shen-elisp-batch-test--run '("--version"))
                 '(0 . "43.9\n")))
  (should (equal (shen-elisp-batch-test--run '("eval" "-e" "(version)"))
                 '(0 . "43.9\n"))))

(ert-deftest shen-elisp-batch-eval-string-value ()
  (should (equal (shen-elisp-batch-test--run '("eval" "-e" "(cn \"foo\" \"bar\")"))
                 '(0 . "foobar\n"))))

(ert-deftest shen-elisp-batch-hush-stdout-only ()
  (let* ((dir (make-temp-file "shen-elisp-batch-" t))
         (file (expand-file-name "out.txt" dir))
         (prog (expand-file-name "prog.shen" dir))
         (result nil))
    (unwind-protect
        (progn
          (with-temp-file prog
            (insert (format "(let S (open %S out) (do (pr \"hello\" S) (close S)))\n"
                            file)))
          (setq result (shen-elisp-batch-test--run
                        (list "eval" "-q" "-l" prog)))
          (should (= (car result) 0))
          (should (string= (cdr result) ""))
          (should (string= (with-temp-buffer (insert-file-contents file) (buffer-string))
                           "hello")))
      (delete-directory dir t))))

(ert-deftest shen-elisp-batch-hush-false-prints ()
  (should (equal (shen-elisp-batch-test--run
                  '("eval" "-e"
                    "(do (hush +) (output \"H1~%\") (hush -) (output \"H2~%\") 42)"))
                 '(0 . "H2\n42\n")))
  (should (equal (shen-elisp-batch-test--run
                  '("eval" "-e" "(do (output \"OK~%\") 1)"))
                 '(0 . "OK\n1\n"))))

(ert-deftest shen-elisp-batch-repl-eof ()
  (let* ((dir (make-temp-file "shen-elisp-batch-" t))
         (input (expand-file-name "input.txt" dir))
         (result nil))
    (unwind-protect
        (progn
          (with-temp-file input (insert "(+ 1 2)\n"))
          (setq result (shen-elisp-batch-test--run '("repl") input))
          (should (= (car result) 0))
          (should (string= (cdr result) "3\n")))
      (delete-directory dir t))))

(ert-deftest shen-elisp-batch-repl-multiline ()
  (let* ((dir (make-temp-file "shen-elisp-batch-" t))
         (input (expand-file-name "input.txt" dir))
         (result nil))
    (unwind-protect
        (progn
          (with-temp-file input (insert "(define f\n  X -> (* X 2))\n(f 21)\n"))
          (setq result (shen-elisp-batch-test--run '("repl") input))
          (should (= (car result) 0))
          (should (string= (cdr result) "(fn f)\n42\n")))
      (delete-directory dir t))))

(ert-deftest shen-elisp-batch-bignums-and-integral-floats ()
  (should
   (equal (shen-elisp-batch-test--run
           '("eval" "-e" "(+ 9007199254740993 0)"))
          (if (shen-elisp-batch-test--cli-has-bignums-p)
              '(0 . "9007199254740993\n")
            '(0 . "9007199254740992.0\n"))))
  (should (equal (shen-elisp-batch-test--run '("eval" "-e" "(integer? 4.0)"))
                 '(0 . "true\n")))
  (should (equal (shen-elisp-batch-test--run '("eval" "-e" "(integer? 4.5)"))
                 '(0 . "false\n"))))

(ert-deftest shen-elisp-batch-non-finite-floats ()
  (should (equal (shen-elisp-batch-test--run '("eval" "-e" "(integer? (/ 1.0 0.0))"))
                 '(0 . "false\n")))
  (should (equal (shen-elisp-batch-test--run '("eval" "-e" "(integer? (/ 0.0 0.0))"))
                 '(0 . "false\n")))
  (should (equal (shen-elisp-batch-test--run '("eval" "-e" "(= (hash 1 1009) (hash 1.0 1009))"))
                 '(0 . "true\n")))
  (should (= (car (shen-elisp-batch-test--run '("eval" "-e" "(hash (/ 1.0 0.0) 100)"))) 0)))

(ert-deftest shen-elisp-batch-error-clean-stderr ()
  (let ((res (shen-elisp-batch-test--run-full '("eval" "-e" "(head [])"))))
    (should (= (nth 0 res) 1))
    (should (string= (nth 1 res) ""))
    (should (string-prefix-p "Shen error:" (nth 2 res)))
    (should-not (string-match-p "Shen error:.*Shen error:" (nth 2 res))))
  (let ((res (shen-elisp-batch-test--run-full '("eval" "--bogus"))))
    (should (= (nth 0 res) 1))
    (should (string= (nth 1 res) ""))
    (should (string-match-p "Unknown option: --bogus" (nth 2 res)))))


;; --
(ert-deftest shen-elisp-batch-repl-strings-and-comments ()
  (let* ((dir (make-temp-file "shen-elisp-batch-" t))
         (input (expand-file-name "input.txt" dir)))
    (unwind-protect
        (progn
          (with-temp-file input
            ;; A Shen string containing one backslash.
            (insert "\"\\\"\n")
            (insert "(+ 1 \\* ) *\\\n2)\n")
            (insert "(+ 1 \\* outer \\* inner *\\ ) *\\\n2)\n"))
          (should (equal (shen-elisp-batch-test--run '("repl") input)
                         '(0 . "\\\n3\n3\n"))))
      (delete-directory dir t))))

(ert-deftest shen-elisp-batch-missing-file ()
  (let* ((dir (make-temp-file "shen-elisp-batch-" t))
         (file (expand-file-name "missing.shen" dir)))
    (unwind-protect
        (dolist (args (list (list "run" file)
                            (list "eval" "-l" file)))
          (let ((result (shen-elisp-batch-test--run-full args)))
            (should (= (nth 0 result) 1))
            (should (string= (nth 1 result) ""))
            (should-not (string= (nth 2 result) ""))
            (should-not (string-match-p "Debugger entered" (nth 2 result)))))
      (delete-directory dir t))))

(ert-deftest shen-elisp-batch-eval-option-order ()
  (let* ((dir (make-temp-file "shen-elisp-batch-" t))
         (file (expand-file-name "increment.shen" dir))
         (set-expr "(set *cli-order* 41)"))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert "(set *cli-order* (+ (value *cli-order*) 1))\n"))
          (should
           (equal (shen-elisp-batch-test--run
                   (list "eval" "-e" set-expr "-l" file
                         "-e" "(value *cli-order*)"))
                  '(0 . "42\n")))
          ;; A later load must not replace the last expression's value.
          (should
           (equal (shen-elisp-batch-test--run
                   (list "eval" "-e" set-expr "-l" file))
                  '(0 . "41\n"))))
      (delete-directory dir t))))

(ert-deftest shen-elisp-batch-type-checking ()
  ;; Check the flag between forms in one source string.
  (let ((result
         (shen-elisp-batch-test--run-full
          '("eval" "-e" "(tc +) (if true 1 \"bad\")"))))
    (should (= (nth 0 result) 1))
    (should (string-match-p "type error" (nth 2 result))))

  ;; Check the flag between separate command-line steps.
  (let ((result
         (shen-elisp-batch-test--run-full
          '("eval" "-e" "(tc +)" "-e" "(if true 1 \"bad\")"))))
    (should (= (nth 0 result) 1))
    (should (string-match-p "type error" (nth 2 result))))

  (should
   (equal (shen-elisp-batch-test--run
           '("eval" "-e" "(tc +) (+ 1 2)"))
          '(0 . "3\n")))

  ;; Turning checking off affects the next form.
  (should
   (equal (shen-elisp-batch-test--run
           '("eval" "-e" "(tc +) (tc -) (if true 1 \"bad\")"))
          '(0 . "1\n"))))

(ert-deftest shen-elisp-batch-type-checking-file ()
  (let* ((dir (make-temp-file "shen-elisp-batch-" t))
         (file (expand-file-name "bad.shen" dir)))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert "(tc +)\n(if true 1 \"bad\")\n"))
          (dolist (args (list (list "run" file)
                              (list "eval" "-l" file)))
            (let ((result (shen-elisp-batch-test--run-full args)))
              (should (= (nth 0 result) 1))
              (should (string-match-p "type error" (nth 2 result))))))
      (delete-directory dir t))))

(ert-deftest shen-elisp-batch-delimiter-scanner ()
  (should (shen/batch--input-incomplete-p "[1"))
  (should (shen/batch--input-incomplete-p "([1"))
  (should-not (shen/batch--input-incomplete-p "[1 2]"))
  (should-not (shen/batch--input-incomplete-p "([)]"))
  (should-not (shen/batch--input-incomplete-p "]"))
  ;; Brackets inside strings and comments do not open a list.
  (should-not (shen/batch--input-incomplete-p "\"[\""))
  (should-not (shen/batch--input-incomplete-p "\\* [ *\\")))

(ert-deftest shen-elisp-batch-repl-lists-and-values ()
  (let* ((dir (make-temp-file "shen-elisp-batch-" t))
         (input (expand-file-name "input.txt" dir)))
    (unwind-protect
        (progn
          (with-temp-file input
            (insert "[1 2]\n")
            (insert "[1\n2]\n")
            (insert "(+ 1 2) (+ 3 4)\n")
            (insert "(do (output \"a\") 1) (do (output \"b\") 2)\n"))
          (should
           (equal (shen-elisp-batch-test--run '("repl") input)
                  '(0 . "[1 2]\n[1 2]\n3\n7\na\n1\nb\n2\n"))))
      (delete-directory dir t))))

(ert-deftest shen-elisp-batch-eval-keeps-last-value ()
  (should
   (equal (shen-elisp-batch-test--run
           '("eval" "-e" "(+ 1 2) (+ 3 4)"))
          '(0 . "7\n"))))

;; ---------------------------------------------------------------------------
(provide 'shen-elisp-batch-test)

;;; shen-elisp-batch-test.el ends here
