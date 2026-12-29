;;; shen-elisp-batch.el --- Headless command-line interface for shen-elisp -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Pierre Rouleau, Reuben Brooks

;; Author: Pierre Rouleau <prouleau001@gmail.com>
;; URL: https://github.com/pierre-rouleau/shen-elisp
;; Keywords: languages, shen, elisp
;; Package-Requires: ((emacs "25.1"))
;; SPDX-License-Identifier: BSD-3-Clause

;;; Commentary:

;; Run Shen from the command line without an interactive Emacs session.
;; Used by `bin/shen-elisp' and by tools that drive a Shen port over stdio.
;;
;; Usage (normally via `bin/shen-elisp'):
;;
;;   shen-elisp eval [-q] [-l FILE]... [-e EXPR | EXPR]...
;;   shen-elisp run FILE
;;   shen-elisp repl
;;   shen-elisp --version
;;
;; `eval' reads and evaluates Shen source in order, forwards anything written to
;; `*stoutput*' to stdout, and prints the value of the last `-e' expression.
;; `-q' sets Shen's `*hush*' flag so that `*stoutput*' output is suppressed
;; (file output is unaffected); the final expression value is still printed.
;; `run' evaluates a file without echoing the value of the last form.
;; `repl' reads expressions from stdin until EOF and prints each value; on EOF
;; it exits cleanly with status 0.
;;
;;; Code:

(require 'subr-x)
(require 'shen-elisp-primitives)
(require 'shen-elisp)

(defvar shen/batch--output-buffer nil
  "Buffer collecting characters written by Shen to `*stoutput*'.")

(defvar shen/batch--last-value nil
  "Value of the last Shen form evaluated by the batch interface.")

(defvar shen/batch--had-forms nil
  "Non-nil when the most recent evaluated source contained at least one form.")

(defvar shen/batch--error nil
  "Non-nil when a Shen evaluation failed.")

(defvar shen/batch--needs-newline nil
  "Non-nil when the last flushed `*stoutput*' did not end in a newline.")

(defun shen/batch--stoutput (char)
  "Collect CHAR (a character code) into `shen/batch--output-buffer'."
  (when (and shen/batch--output-buffer
             (integerp char)
             (>= char 0))
    (with-current-buffer shen/batch--output-buffer
      (insert (char-to-string char)))))

(defun shen/batch--init (&optional hush)
  "Initialize Shen streams for headless evaluation.
When HUSH is non-nil, set Shen's `*hush*' flag to `true', else `false'."
  (setq shen/batch--output-buffer (generate-new-buffer " *shen-batch-output*")
        shen/batch--last-value nil
        shen/batch--had-forms nil
        shen/batch--error nil
        shen/batch--needs-newline nil)
  (shen/set '*home-directory* default-directory)
  (shen/set '*stinput* (vector nil))
  (shen/set '*stoutput* #'shen/batch--stoutput)
  (shen/set '*hush* (if hush 'true 'false)))

(defun shen/batch--flush-output ()
  "Write collected `*stoutput*' characters to stdout and empty the buffer."
  (when shen/batch--output-buffer
    (with-current-buffer shen/batch--output-buffer
      (let ((text (buffer-string)))
        (when (> (length text) 0)
          (princ text)
          (setq shen/batch--needs-newline
                (not (string-suffix-p "\n" text)))))
      (erase-buffer))))

(defun shen/batch--cleanup ()
  "Release the batch output buffer."
  (when (buffer-live-p shen/batch--output-buffer)
    (kill-buffer shen/batch--output-buffer))
  (setq shen/batch--output-buffer nil))

(defun shen/batch--eval-typed-form (form expected-type)
  "Type-check FORM against EXPECTED-TYPE, then evaluate and return its value."
  (let ((types (shen/shen.typetable form)))
    (condition-case err
        (progn
          (shen/shen.assumetypes types)
          (when (eq (shen/shen.typecheck form expected-type) 'false)
            (shen/shen.type-error))
          (shen/eval-kl (shen/shen.shen->kl form)))
      (error
       (shen/shen.unwind-types err types)))))

(defun shen/batch-eval-source (source &optional print-values)
  "Evaluate Shen source string SOURCE and return the last value.
Uses Shen's own reader and compiler so macros, type declarations and
`define' forms behave as they do in the REPL.  When `shen.*tc*' is `true',
type-check each form before evaluation.  When PRINT-VALUES is non-nil,
print each form's value after its output."
  (let ((forms (shen/read-from-string source)))
    (setq shen/batch--had-forms (consp forms))
    (while forms
      (let* ((form (pop forms))
             (checking (eq (shen/value 'shen.*tc*) 'true))
             (expected-type 'A))
        (when (and checking
                   (consp forms)
                   (consp (cdr forms))
                   (eq (car forms) (shen/intern ":")))
          (setq expected-type (cadr forms)
                forms (cddr forms)))
        (setq shen/batch--last-value
              (if checking
                  (shen/batch--eval-typed-form form expected-type)
                (shen/eval-kl (shen/shen.shen->kl form))))
        (when print-values
          (shen/batch--flush-output)
          (shen/batch--print-value shen/batch--last-value)))))
  shen/batch--last-value)

(defun shen/batch--princ-stderr (text)
  "Write TEXT to standard error without trailing newlines.
In batch mode `message' writes to stderr; in an interactive session it
writes to the echo area."
  (message "%s" (replace-regexp-in-string "\n+\\'" "" text)))

(defun shen/batch--eval-source (source &optional print-values)
  "Evaluate SOURCE, recording any error in `shen/batch--error'.
When PRINT-VALUES is non-nil, print each successful form's value."
  (condition-case err
      (shen/batch-eval-source source print-values)
    (error
     (setq shen/batch--error err)
     (shen/batch--flush-output)
     (let ((msg (string-trim (error-message-string err))))
       (shen/batch--princ-stderr
        (if (string-prefix-p "Shen error:" msg)
            msg
          (format "Shen error: %s" msg))))
     nil)))

(defun shen/batch--read-file (path)
  "Return the contents of PATH as a string."
  (with-temp-buffer
    (insert-file-contents path)
    (buffer-string)))

(defun shen/batch--format-value (value)
  "Format VALUE the way Shen's REPL prints it (unquoted strings)."
  (shen/shen.insert value "~A"))

(defun shen/batch--print-value (value)
  "Print VALUE on its own line, separating it from any prior `*stoutput*'."
  (when shen/batch--needs-newline
    (terpri)
    (setq shen/batch--needs-newline nil))
  (princ (format "%s\n" (shen/batch--format-value value))))

(defun shen/batch--input-incomplete-p (input)
  "Return non-nil if INPUT has an unfinished delimiter, string or comment."
  (let ((len (length input))
        (i 0)
        (stack nil)
        (comment-depth 0)
        (in-string nil)
        (invalid nil))
    (while (and (< i len) (not invalid))
      (let ((ch (aref input i))
            (next (and (< (1+ i) len) (aref input (1+ i)))))
        (cond
         ;; Shen strings end at the next double quote.
         (in-string
          (when (= ch ?\")
            (setq in-string nil)))
         ;; A block comment ends with *\.
         ((and (> comment-depth 0) (= ch ?*) (eq next ?\\))
          (setq comment-depth (1- comment-depth)
                i (1+ i)))
         ;; A line comment ends at a tab, newline or carriage return.
         ((and (= ch ?\\) (eq next ?\\))
          (while (and (< i len)
                      (not (memq (aref input i) '(?\t ?\n ?\r))))
            (setq i (1+ i))))
         ;; Block comments can be nested
         ((and (= ch ?\\) (eq next ?*))
          (setq comment-depth (1+ comment-depth)
                i (1+ i)))
         ((> comment-depth 0) nil)
         ((= ch ?\") (setq in-string t))
         ((memq ch '(?\( ?\[))
          (push ch stack))
         ((memq ch '(?\) ?\]))
          (if (eq (car stack) (if (= ch ?\)) ?\( ?\[))
              (pop stack)
            ;; Submit mismatches to the reader.
            (setq invalid t)))))
      (setq i (1+ i)))
    (and (not invalid)
         (or stack in-string (> comment-depth 0))
         t)))

(defun shen/batch--parse-args (args)
  "Parse ARGS for the `eval' command.
Return a plist (:hush :steps).  Steps preserve the order of `-l FILE',
`-e EXPR' and bare expression arguments.  `-q' sets hush."
  (let ((hush nil)
        (steps nil))
    (while args
      (let ((arg (pop args)))
        (cond
         ((string= arg "-q") (setq hush t))
         ((string= arg "-l")
          (unless args (user-error "Missing file argument for -l"))
          (push (cons 'load (pop args)) steps))
         ((string= arg "-e")
          (unless args (user-error "Missing expression argument for -e"))
          (push (cons 'expr (pop args)) steps))
         ((string-prefix-p "-" arg)
          (user-error "Unknown option: %s" arg))
         (t (push (cons 'expr arg) steps)))))
    (list :hush hush
          :steps (nreverse steps))))

(defun shen/batch-eval (args)
  "Run the `eval' command with ARGS."
  (let* ((opts (shen/batch--parse-args args))
         (hush (plist-get opts :hush))
         (print-value nil)
         (last-expr-value nil))
    (shen/batch--init hush)
    (catch 'shen/batch-stop
      (dolist (step (plist-get opts :steps))
        (shen/batch--eval-source
         (if (eq (car step) 'load)
             (shen/batch--read-file (cdr step))
           (cdr step)))
        (shen/batch--flush-output)
        (when shen/batch--error
          (throw 'shen/batch-stop nil))
        (when (eq (car step) 'expr)
          (setq print-value shen/batch--had-forms
                last-expr-value shen/batch--last-value))))
    (when (and print-value (not shen/batch--error))
      (shen/batch--print-value last-expr-value))
    (shen/batch--cleanup)
    (if shen/batch--error 1 0)))

(defun shen/batch-run (args)
  "Run the `run' command with ARGS (a single Shen source file)."
  (unless (= (length args) 1)
    (user-error "Usage: shen-elisp run FILE"))
  (shen/batch--init nil)
  (shen/batch--eval-source (shen/batch--read-file (car args)))
  (shen/batch--flush-output)
  (shen/batch--cleanup)
  (if shen/batch--error 1 0))


(defun shen/batch--prompt (pending)
  "Return a terminal prompt for PENDING input, or an empty string."
  (if (not (equal (getenv "SHEN_ELISP_REPL_TTY") "1"))
      ""
    (if (not (string= pending ""))
        "    "
      (format "(%d%s) "
              (shen/length (shen/value 'shen.*history*))
              (if (shen/internal/shen->predicate (shen/value 'shen.*tc*))
                  "+"
                "-")))))

(defun shen/batch--read-line (&optional prompt)
  "Read one line from stdin, or return nil at EOF."
  (condition-case err
      (read-from-minibuffer (or prompt ""))
    (end-of-file nil)
    ;; Supports Emacs < 28: Emacs changed the signal to end-of-file in Emacs 28.
    ;; See: https://lists.libreplanet.org/archive/html/emacs-diffs/2020-08/msg00549.html
    (error
     (if (and noninteractive
              (eq (car err) 'error)
              (equal (cdr err) '("Error reading from stdin")))
         nil
       (signal (car err) (cdr err))))))

(defun shen/batch-repl ()
  "Read Shen expressions from stdin until EOF and print their values.
Accumulates lines while parentheses or strings remain open, and exits
cleanly with status 0 on EOF."
  (shen/batch--init nil)
  (let ((pending ""))
    (catch 'eof
      (while t
        (let ((line (shen/batch--read-line)))
          (unless line
            (unless (string= (string-trim-right pending) "")
              (shen/batch--eval-source pending t)
              (shen/batch--flush-output))
            (throw 'eof nil))
          (setq pending (if (string= pending "") line (concat pending "\n" line)))
          (cond
           ((string= (string-trim-right pending) "")
            (setq pending ""))
           ((not (shen/batch--input-incomplete-p pending))
            (shen/batch--eval-source pending t)
            (setq pending "")
            (shen/batch--flush-output)
            (when shen/batch--error
              (throw 'eof t))))))))
  (shen/batch--cleanup)
  (if shen/batch--error 1 0))

(defun shen/batch--interactive-eval (input)
  "Evaluate INPUT through Shen's normal REPL evaluator."
  (let ((previous-input (shen/value '*stinput*))
        (diagnostic nil))
    (unwind-protect
        (condition-case err
            (progn
              (shen/shen.initialise_environment)
              (shen/set '*stinput* (vector (append input '(10))))
              (let ((original-read-from-minibuffer
                     (symbol-function 'read-from-minibuffer)))
                (cl-letf (((symbol-function 'read-from-minibuffer)
                           (lambda (&rest args)
                             (shen/batch--flush-output)
                             (apply original-read-from-minibuffer args))))
                  (shen/shen.read-evaluate-print))))
          ;; History inspection, such as %0, uses an empty Shen error
          ;; to return to the prompt.
          (shen/error
           (setq diagnostic (nth 1 err)))
          (quit
           (setq diagnostic "Interrupted"))
          (error
           (setq diagnostic (error-message-string err))))
      (shen/set '*stinput* previous-input)
      (shen/batch--flush-output))

    (when shen/batch--needs-newline
      (terpri)
      (setq shen/batch--needs-newline nil))
    (when (and (stringp diagnostic)
               (not (string= diagnostic "")))
      (princ (concat diagnostic "\n")))))

(defun shen/batch-interactive-repl ()
  "Run a terminal REPL using Shen's normal history handling."
  ;; This also loads the overlays used by `shen/repl'.
  (require 'shen-elisp-repl)            ; use `shen/repl-input-incomplete-p'
  (declare-function shen/repl-input-incomplete-p "shen-elisp-repl")
  (shen/batch--init nil)
  (unwind-protect
      (progn
        (shen/set 'shen.*history* nil)
        (shen/set 'shen.*tc* 'false)
        (let ((pending "")
              line)
          (while (setq line
                       (shen/batch--read-line
                        (shen/batch--prompt pending)))
            (setq pending
                  (if (string= pending "")
                      line
                    (concat pending "\n" line)))
            (cond
             ((string= (string-trim-right pending) "")
              (setq pending ""))
             ((not (shen/repl-input-incomplete-p pending))
              (shen/batch--interactive-eval pending)
              (setq pending ""))))
          (unless (string= (string-trim-right pending) "")
            (shen/batch--interactive-eval pending)))
        0)
    (shen/batch--cleanup)))

(defun shen/batch-main ()
  "Dispatch the command line in `command-line-args-left' and exit."
  (let ((args command-line-args-left))
    (setq command-line-args-left nil)
    ;; Emacs keeps the option terminator `--' in the left-over arguments.
    (when (equal (car args) "--")
      (setq args (cdr args)))
    (condition-case err
        (cond
         ;;
         ((and (equal args '("repl"))
               (equal (getenv "SHEN_ELISP_REPL_TTY") "1"))
          (kill-emacs (shen/batch-interactive-repl)))
         ;;
         ((or (null args) (equal (car args) "repl"))
          (kill-emacs (shen/batch-repl)))
         ;;
         ((member (car args) '("--version" "-V" "version"))
          (princ (format "%s\n" (shen/batch--format-value
                                 (shen/batch-eval-source "(version)"))))
          (kill-emacs 0))
         ;;
         ((string= (car args) "eval")
          (kill-emacs (shen/batch-eval (cdr args))))
         ;;
         ((string= (car args) "run")
          (kill-emacs (shen/batch-run (cdr args))))
         ;;
         (t
          (shen/batch--princ-stderr (format "Unknown command: %s" (car args)))
          (kill-emacs 1)))
      ((user-error file-error)
       (shen/batch--princ-stderr (error-message-string err))
       (shen/batch--cleanup)
       (kill-emacs 1)))))

;; ---------------------------------------------------------------------------
(provide 'shen-elisp-batch)

;;; shen-elisp-batch.el ends here
