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
;; Test shen nth
;;
;; Very surprisingly Shen nth uses a 1-based index, not a 0-based index
;; like other Lisp systems (Common Lisp, Emacs Lisp...)
;;
;;
(ert-deftest shen-elisp-batch-nth-one-based ()
  "Test Shen nth indexing and errors."
  ;; Valid indices include an element that is itself the empty list.
  (dolist (case '(("(nth 1 [a b c])" . "a\n")
                  ("(nth 2 [a b c])" . "b\n")
                  ("(nth 3 [a b c])" . "c\n")
                  ("(nth 1 [[] b])" . "[]\n")))
    (let ((result (shen-elisp-batch-test--run
                   (list "eval" "-e" (car case)))))
      (should (= (car result) 0))
      (should (equal (cdr result) (cdr case)))))

  ;; Invalid indices and an empty list must signal an error.
  (dolist (expression '("(nth 0 [a b])"
                        "(nth -1 [a b])"
                        "(nth 3 [a b])"
                        "(nth 1 [])"))
    (let ((result (shen-elisp-batch-test--run-full
                   (list "eval" "-e" expression))))
      (should (= (nth 0 result) 1))
      (should (equal (nth 1 result) ""))
      (should (string-match-p "nth applied to" (nth 2 result))))))
;; ---------------------------------------------------------------------------
;; Test rlwrap use over the headless shen-elisp repl.

(defun shen-elisp-batch-test--wait-for (process regexp start)
  "Wait for REGEXP in PROCESS output after START.
Return the position after the match, or fail after 30 seconds."
  (let ((deadline (+ (float-time) 30))
        found)
    (while (and (not found)
                (process-live-p process)
                (< (float-time) deadline))
      (setq found
            (with-current-buffer (process-buffer process)
              (save-excursion
                (goto-char start)
                (when (re-search-forward regexp nil t)
                  (point)))))
      (unless found
        (accept-process-output process 0.1)))
    ;; Check once more in case the process exited after producing output.
    (unless found
      (setq found
            (with-current-buffer (process-buffer process)
              (save-excursion
                (goto-char start)
                (when (re-search-forward regexp nil t)
                  (point))))))
    (unless found
      (ert-fail
       (format "Did not find %S in process output:\n%s"
               regexp
               (with-current-buffer (process-buffer process)
                 (buffer-string)))))
    found))

(ert-deftest shen-elisp-batch-rlwrap-repl ()
  "Test Readline editing and Shen history through rlwrap."
  (skip-unless (executable-find "rlwrap"))
  (let* ((home (make-temp-file "shen-rlwrap-home-" t))
         (inputrc (expand-file-name "inputrc" home))
         (buffer (generate-new-buffer " *shen-rlwrap-test*"))
         (default-directory shen-elisp-batch-test--root)
         (process-environment (copy-sequence process-environment))
         (process nil))
    (unwind-protect
        (progn
          ;; Avoid the user's Readline configuration and history files.
          (with-temp-file inputrc
            (insert "set editing-mode emacs\n"
                    "\"\\C-b\": backward-char\n"
                    "\"\\C-?\": backward-delete-char\n"))
          (setenv "HOME" home)
          (setenv "XDG_CONFIG_HOME" home)
          (setenv "XDG_DATA_HOME" home)
          (setenv "INPUTRC" inputrc)
          (setenv "TERM" "xterm")
          (setenv "LC_ALL" "C")
          (setenv "INSIDE_EMACS" nil)

          (setq process
                (make-process
                 :name "shen-rlwrap-test"
                 :buffer buffer
                 :command (list "/bin/sh" "-c"
                                "stty rows 24 cols 80 || exit 1; exec \"$@\""
                                "shen-pty-test"
                                shen-elisp-batch-test--cli "-e" "repl")
                 :connection-type 'pty
                 :coding 'utf-8-unix
                 :noquery t
                 :sentinel #'ignore))
          ;; Do not silently test a pipe if a PTY was not allocated.
          (should (process-tty-name process))

          (let ((position
                 (shen-elisp-batch-test--wait-for
                  process (regexp-quote "(0-) ") 1)))
            ;; Move before the closing parenthesis, delete 3, and insert 2.
            (process-send-string process "(+ 1 3)\C-b\1772\n")
            (setq position
                  (shen-elisp-batch-test--wait-for
                   process "\\(?:\\`\\|[^0-9.-]\\)3[\r\n]+" position))
            (setq position
                  (shen-elisp-batch-test--wait-for
                   process (regexp-quote "(1-) ") position))

            ;; Check Shen's history, independently of Readline history.
            (process-send-string process "%0\n")
            (setq position
                  (shen-elisp-batch-test--wait-for
                   process (regexp-quote "(+ 1 2)") position))
            (shen-elisp-batch-test--wait-for
             process (regexp-quote "(1-) ") position))

          ;; Send EOF at an empty prompt and require a clean exit.
          (process-send-eof process)
          (let ((deadline (+ (float-time) 30)))
            (while (and (process-live-p process)
                        (< (float-time) deadline))
              (accept-process-output process 0.1)))
          (should-not (process-live-p process))
          (should (eq (process-status process) 'exit))
          (should (= (process-exit-status process) 0)))
      (when (and process (process-live-p process))
        (delete-process process))
      (when (buffer-live-p buffer)
        (kill-buffer buffer))
      (delete-directory home t))))

(ert-deftest shen-elisp-batch-no-arguments-unprompted-on-tty ()
  "The no-argument batch path must not print prompts on a terminal."
  (let* ((buffer (generate-new-buffer " *shen-batch-tty-test*"))
         (default-directory shen-elisp-batch-test--root)
         (process-environment (copy-sequence process-environment))
         (process nil))
    (unwind-protect
        (progn
          ;; Use the libraries in this repository.
          (setenv "SHEN_ELISP_DIR" nil)
          (setenv "SHEN_ELISP_INIT" nil)
          (setq process
                (make-process
                 :name "shen-batch-tty-test"
                 :buffer buffer
                 :command
                 (list "/bin/sh" "-c"
                       "stty -echo || exit 1; printf 'READY\\n'; exec \"$@\""
                       "shen-pty-test"
                       shen-elisp-batch-test--cli)
                 :connection-type 'pty
                 :coding 'utf-8-unix
                 :noquery t
                 :sentinel #'ignore))
          (should (process-tty-name process))

          ;; Disable terminal echo before sending input.
          (let ((position
                 (shen-elisp-batch-test--wait-for
                  process "READY[\r\n]+" 1)))
            (process-send-string process "(+ 1 2)\n(+ 2 2)\n")
            (shen-elisp-batch-test--wait-for
             process "4[\r\n]+" position))

          (process-send-eof process)
          (let ((deadline (+ (float-time) 30)))
            (while (and (process-live-p process)
                        (< (float-time) deadline))
              (accept-process-output process 0.1)))
          (should-not (process-live-p process))
          (should (eq (process-status process) 'exit))
          (should (= (process-exit-status process) 0))
          (should
           (equal (with-current-buffer buffer
                    (replace-regexp-in-string "\r" "" (buffer-string)))
                  "READY\n3\n4\n")))
      (when (and process (process-live-p process))
        (delete-process process))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(defun shen-elisp-batch-test--question-before-answer (wrapped)
  "Check nested question output in a terminal REPL.
When WRAPPED is non-nil, use rlwrap."
  (let* ((home (make-temp-file "shen-question-test-" t))
         (inputrc (expand-file-name "inputrc" home))
         (buffer (generate-new-buffer " *shen-question-test*"))
         (default-directory shen-elisp-batch-test--root)
         (process-environment (copy-sequence process-environment))
         (process nil))
    (unwind-protect
        (progn
          (with-temp-file inputrc
            (insert "set editing-mode emacs\n"))
          (setenv "HOME" home)
          (setenv "XDG_CONFIG_HOME" home)
          (setenv "XDG_DATA_HOME" home)
          (setenv "INPUTRC" inputrc)
          (setenv "TERM" "xterm")
          (setenv "LC_ALL" "C")
          (setenv "INSIDE_EMACS" nil)
          (setenv "SHEN_ELISP_DIR" nil)
          (setenv "SHEN_ELISP_INIT" nil)

          (setq process
                (make-process
                 :name "shen-question-test"
                 :buffer buffer
                 :command
                 (append
                  (list "/bin/sh" "-c"
                        "stty rows 24 cols 80 -echo || exit 1; exec \"$@\""
                        "shen-pty-test"
                        shen-elisp-batch-test--cli)
                  (if wrapped '("-e" "repl") '("repl")))
                 :connection-type 'pty
                 :coding 'utf-8-unix
                 :noquery t
                 :sentinel #'ignore))
          (should (process-tty-name process))

          (let ((position
                 (shen-elisp-batch-test--wait-for
                  process (regexp-quote "(0-) ") 1)))
            ;; Split the question in the expression so that echoed input
            ;; cannot satisfy the question-output assertion.
            (process-send-string
             process "(y-or-n? (cn \"Con\" \"tinue?\"))\n")

            ;; Do not send an answer until the question and prompt appear.
            (setq position
                  (shen-elisp-batch-test--wait-for
                   process (regexp-quote "Continue?") position))
            (setq position
                  (shen-elisp-batch-test--wait-for
                   process (regexp-quote " (y/n) ") position))

            ;; An invalid answer must show the question again before waiting.
            (process-send-string process "x\n")
            (setq position
                  (shen-elisp-batch-test--wait-for
                   process (regexp-quote "Continue?") position))
            (setq position
                  (shen-elisp-batch-test--wait-for
                   process (regexp-quote " (y/n) ") position))

            (process-send-string process "y\n")
            (setq position
                  (shen-elisp-batch-test--wait-for
                   process (regexp-quote "true") position))
            (shen-elisp-batch-test--wait-for
             process (regexp-quote "(1-) ") position))

          (process-send-eof process)
          (let ((deadline (+ (float-time) 30)))
            (while (and (process-live-p process)
                        (< (float-time) deadline))
              (accept-process-output process 0.1)))
          (should-not (process-live-p process))
          (should (eq (process-status process) 'exit))
          (should (= (process-exit-status process) 0)))
      (when (and process (process-live-p process))
        (delete-process process))
      (when (buffer-live-p buffer)
        (kill-buffer buffer))
      (delete-directory home t))))

(ert-deftest shen-elisp-batch-question-before-answer ()
  (skip-unless (executable-find "stty"))
  (shen-elisp-batch-test--question-before-answer nil))

(ert-deftest shen-elisp-batch-rlwrap-question-before-answer ()
  (skip-unless (executable-find "stty"))
  (skip-unless (executable-find "rlwrap"))
  (shen-elisp-batch-test--question-before-answer t))


;; ---------------------------------------------------------------------------
(ert-deftest shen-elisp-batch-nth-returns-input-stream ()
  "Return a stream selected by Shen nth."
  (let ((process-environment (copy-sequence process-environment)))
    (setenv "SHEN_ELISP_DIR" nil)
    (setenv "SHEN_ELISP_INIT" nil)
    (dolist (expression
             '("(= (stinput) (nth 1 (cons (stinput) (cons (stinput) []))))"
               "(= (stinput) (nth 2 (cons 42 (cons (stinput) []))))"))
      (should
       (equal (shen-elisp-batch-test--run
               (list "eval" "-e" expression))
              '(0 . "true\n"))))))

;; ---------------------------------------------------------------------------
(provide 'shen-elisp-batch-test)

;;; shen-elisp-batch-test.el ends here
