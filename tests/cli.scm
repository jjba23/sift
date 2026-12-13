;; sift --- command line tests
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; The command line is run as a subprocess, not as a procedure call, because
;; what is being tested is the contract a shell sees: the exit status, what
;; went to stdout, and what went to stderr.  A run that touches the file
;; system does so inside a fresh temporary directory.

(define-module (tests cli)
  #:declarative? #t
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:use-module (ice-9 format)
  #:use-module (veritas veritas)
  #:use-module (sift compiler)
  #:use-module (tests helpers)
  #:export (spec))

(define* (assert-status #:key expect got
                        (name "the exit status is right"))
  (assert-equal #:expect expect #:got (car got)
    #:name (if (= expect (car got))
             name
             (format #f "~a [stderr: ~a]" name (caddr got)))))

(define (occurrences needle haystack)
  "Return how many times @var{needle} appears in @var{haystack}.

A format that is one document per run is asserted by counting what a document
has exactly one of, which is a question `assert-contains' cannot ask."
  (let loop ((start 0) (count 0))
    (let ((at (string-contains haystack needle start)))
      (if at
        (loop (+ at (string-length needle)) (+ count 1))
        count))))

(define (spec)
  ;; serial: every test here starts a process, and a dozen of them at once
  ;; turns a timing accident into a flaky suite
  (list
   (suite "cli"
     #:concurrent? #f

     (test "version prints the version and succeeds"
       (let ((result (run-sift '("version"))))
         (assert-status #:expect 0 #:got result)
         (assert-contains #:expect (cadr result) #:got "sift ")))

     (test "format writes the formatted source to stdout"
       (let* ((result (run-sift '("format" "tests/fixtures/scheme/community/input/messy.scm")))
              (expected (slurp (fixture "scheme" "community" "expected" "messy.scm"))))
         (assert-status #:expect 0 #:got result)
         (assert-same-text #:expect expected #:got (cadr result))))

     (test "check reports a difference with status 1"
       (let ((result (run-sift '("check" "tests/fixtures/scheme/community/input/messy.scm"))))
         (assert-status #:expect 1 #:got result)
         (assert-contains #:expect (cadr result) #:got "@@ ")))

     (test "check on an already formatted file succeeds"
       (let ((result (run-sift '("check" "tests/fixtures/scheme/community/expected/messy.scm"))))
         (assert-status #:expect 0 #:got result)
         (assert-same-text #:expect "" #:got (cadr result))))

     (test "format --write rewrites the file in place"
       (with-temp-directory
         (lambda (directory)
           (let ((path (string-append directory "/messy.scm")))
             (spit path "(define (f x)\n(+ x 1))\n")
             (let ((result (run-sift (list "format" "--write" path))))
               (assert-status #:expect 0 #:got result)
               (assert-same-text
                #:expect "(define (f x)\n  (+ x 1))\n"
                #:got (slurp path)))))))

     (test "format --write keeps the characters that are not ASCII"
       ;; The process locale is C here, not UTF-8: the formatter reads and
       ;; writes text, and a port that takes the process encoding turns the ©
       ;; of a copyright line and a string literal into ??.  The launcher is
       ;; asked under `env' so the encoding is a fact about this test and not
       ;; about whichever locale the suite happens to run in.
       (with-temp-directory
         (lambda (directory)
           (let ((path (string-append directory "/utf8.scm")))
             (spit path ";; Copyright © 2026\n(define (f) \"π\")\n")
             (assert-equal #:expect 0
               #:got (system* "env" "LC_ALL=C"
                              (string-append (test-root) "/bin/sift")
                              "format" "--write" path))
             (assert-contains #:expect (slurp path) #:got "©")
             (assert-contains #:expect (slurp path) #:got "π")))))

     (test "format --write --sort puts the definitions in order"
       (with-temp-directory
         (lambda (directory)
           (let ((path (string-append directory "/out-of-order.scm")))
             (spit path "(define (zeta) 1)\n\n(define (alpha) 2)\n")
             (let ((result (run-sift (list "format" "--write"
                                           "--alphabetical-sort" path))))
               (assert-status #:expect 0 #:got result)
               (assert-same-text
                #:expect "(define (alpha) 2)\n\n(define (zeta) 1)\n"
                #:got (slurp path)))))))

     (test "--sort without --write is a usage error"
       (let ((result (run-sift '("format" "--sort"
                                 "tests/fixtures/lint/clean.scm"))))
         (assert-status #:expect 2 #:got result)
         (assert-contains #:expect (caddr result) #:got "needs --write")))

     (test "lint reports findings with status 1"
       (let ((result (run-sift '("lint" "tests/fixtures/lint/dirty.scm"))))
         (assert-status #:expect 1 #:got result)
         (assert-contains #:expect (cadr result) #:got "[trailing-whitespace]")))

     (test "lint on a clean file succeeds and prints a summary"
       (let ((result (run-sift '("lint" "tests/fixtures/lint/clean.scm"))))
         (assert-status #:expect 0 #:got result)
         (assert-contains #:expect (cadr result) #:got "1 file checked")))

     (test "lint --quiet keeps the findings and drops the summary"
       (let ((result (run-sift '("lint" "--quiet" "tests/fixtures/lint/dirty.scm"))))
         (assert-status #:expect 1 #:got result)
         (assert-contains #:expect (cadr result) #:got "[trailing-whitespace]")
         (assert-not-contains #:expect (cadr result) #:got "file checked")))

     (test "lint --format=json emits one array for the run"
       (let* ((result (run-sift '("lint" "--format=json" "tests/fixtures/lint/dirty.scm")))
              (output (cadr result)))
         (assert-status #:expect 1 #:got result)
         (assert-true (string-prefix? "[" output) #:name "it starts with an array")
         (assert-contains #:expect output #:got "\"severity\"")
         (assert-contains #:expect output #:got "\"checker\"")
         (assert-contains #:expect output #:got "\"line\"")))

     (test "lint --format=null says nothing at all"
       (let ((result (run-sift '("lint" "--format=null" "tests/fixtures/lint/dirty.scm"))))
         (assert-status #:expect 1 #:got result)
         (assert-same-text #:expect "" #:got (cadr result))))

     (test "lint --format=json carries the rule code"
       (let* ((result (run-sift '("lint" "--format=json" "tests/fixtures/lint/dirty.scm")))
              (output (cadr result)))
         (assert-contains #:expect output #:got "\"code\"")
         (assert-contains #:expect output #:got "SIFT001")))

     (test "list-checkers prints each rule's code"
       (let ((result (run-sift '("list-checkers"))))
         (assert-contains #:expect (cadr result) #:got "SIFT001")
         (assert-contains #:expect (cadr result) #:got "CODE")))

     (test "explain leads with the rule's code"
       (let ((result (run-sift '("explain" "if-without-else"))))
         (assert-contains #:expect (cadr result) #:got "SIFT012")))

     (test "indent-rules prints the dialect's table"
       (let ((result (run-sift '("indent-rules" "--dialect=scheme"))))
         (assert-status #:expect 0 #:got result)
         (assert-contains #:expect (cadr result) #:got "if 2")))

     (test "indent-rules --emacs emits the properties that make Emacs agree"
       (let ((result (run-sift '("indent-rules" "--emacs"))))
         (assert-status #:expect 0 #:got result)
         (assert-contains #:expect (cadr result)
           #:got "(put 'if 'scheme-indent-function 1)"))
       (let ((result (run-sift '("indent-rules" "--emacs" "--dialect=cl"))))
         (assert-status #:expect 0 #:got result)
         (assert-contains #:expect (cadr result)
           #:got "(put 'if 'common-lisp-indent-function 1)")))

     (test "lint --checker runs only the checker it names"
       (let* ((result (run-sift '("lint" "--format=json" "--checker=line-length"
                                  "tests/fixtures/lint/dirty.scm")))
              (output (cadr result)))
         (assert-status #:expect 0 #:got result)
         (assert-not-contains #:expect output #:got "trailing-whitespace")))

     (test "lint --exclude-checker skips the checker it names"
       (let* ((result (run-sift '("lint" "--format=json" "--exclude-checker=trailing-whitespace"
                                  "tests/fixtures/lint/dirty.scm")))
              (output (cadr result)))
         (assert-not-contains #:expect output #:got "trailing-whitespace")))

     (test "lint --fix rewrites the file and reports what is left"
       (with-temp-directory
         (lambda (directory)
           (let ((path (string-append directory "/dirty.scm")))
             (spit path "(if (ready?) (go))   \n")
             (let ((result (run-sift (list "lint" "--fix" path))))
               (assert-status #:expect 0 #:got result)
               (assert-same-text #:expect "(when (ready?) (go))\n"
                                 #:got (slurp path)))))))

     (test "format --diff prints a patch and exits 1"
       (let ((result (run-sift '("format" "--diff"
                                 "tests/fixtures/scheme/community/input/messy.scm"))))
         (assert-status #:expect 1 #:got result)
         (assert-contains #:expect (cadr result) #:got "@@ ")
         (assert-contains #:expect (cadr result) #:got "-")))

     (test "format --diff on a formatted file prints nothing and exits 0"
       (let ((result (run-sift '("format" "--diff"
                                 "tests/fixtures/scheme/community/expected/messy.scm"))))
         (assert-status #:expect 0 #:got result)
         (assert-same-text #:expect "" #:got (cadr result))))

     (test "--version prints the version without a subcommand"
       (let ((result (run-sift '("--version"))))
         (assert-status #:expect 0 #:got result)
         (assert-contains #:expect (cadr result) #:got "sift ")))

     (test "fix is lint --fix"
       (with-temp-directory
         (lambda (directory)
           (let ((path (string-append directory "/fixme.scm")))
             (spit path "(if (ready?) (go))   \n")
             (let ((result (run-sift (list "fix" path))))
               (assert-status #:expect 0 #:got result)
               (assert-same-text #:expect "(when (ready?) (go))\n" #:got (slurp path)))))))

     (test "lint --fix --stdin prints the fixed source to stdout"
       (let ((result (run-sift '("lint" "--fix" "--stdin" "--dialect=scheme")
                               #:stdin "(if (ready?) (go))   \n")))
         (assert-status #:expect 0 #:got result)
         (assert-same-text #:expect "(when (ready?) (go))\n" #:got (cadr result))))

     (test "fix sorts imports by default"
       (with-temp-directory
         (lambda (directory)
           (let ((path (string-append directory "/imports.scm")))
             (spit path "(import (srfi 1) (scheme base))\n(display 1)\n")
             (let ((result (run-sift (list "fix" path))))
               (assert-status #:expect 0 #:got result)
               (assert-same-text #:expect "(import (scheme base) (srfi 1))\n(display 1)\n"
                                 #:got (slurp path)))))))

     (test "fix sorts the use-module clauses of a define-module"
       (with-temp-directory
         (lambda (directory)
           (let ((path (string-append directory "/module.scm")))
             (spit path (string-append
                         "(define-module (app util)\n"
                         "  #:use-module (srfi srfi-1)\n"
                         "  #:use-module (ice-9 format)\n"
                         "  #:export (f))\n"))
             (let ((result (run-sift (list "fix" path))))
               (assert-status #:expect 0 #:got result)
               (assert-same-text
                #:expect (string-append
                          "(define-module (app util)\n"
                          "  #:use-module (ice-9 format)\n"
                          "  #:use-module (srfi srfi-1)\n"
                          "  #:export (f))\n")
                #:got (slurp path)))))))

     (test "fix removes an unused import by default"
       (with-temp-directory
         (lambda (directory)
           (let ((path (string-append directory "/imports.scm")))
             (spit path "(import (scheme base) (only (srfi 1) car))\n(display 1)\n")
             (let ((result (run-sift (list "fix" path))))
               (assert-status #:expect 0 #:got result)
               (assert-same-text #:expect "(import (scheme base))\n(display 1)\n"
                                 #:got (slurp path)))))))

     (test "a project can turn import sorting off"
       (with-temp-directory
         (lambda (directory)
           (spit (string-append directory "/sift.yaml") "sort-imports: false\n")
           (let ((path (string-append directory "/imports.scm")))
             (spit path "(import (srfi 1) (scheme base))\n(display 1)\n")
             (let ((result (run-sift (list "fix" path) #:directory directory)))
               (assert-status #:expect 0 #:got result)
               (assert-same-text #:expect "(import (srfi 1) (scheme base))\n(display 1)\n"
                                 #:got (slurp path)))))))

     (test "--label names the source in diagnostics"
       (let ((result (run-sift '("lint" "--stdin" "--dialect=scheme"
                                 "--label=my-buffer.scm" "--format=human")
                               #:stdin "(if (ready?) (go))\n")))
         (assert-status #:expect 1 #:got result)
         (assert-contains #:expect (cadr result) #:got "my-buffer.scm")))

     (test "--brackets=parens overrides the Scheme default"
       (let ((result (run-sift '("format" "--stdin" "--dialect=scheme"
                                 "--brackets=parens")
                               #:stdin "(cond ((< n 0) 1)\n      (else 2))\n")))
         (assert-status #:expect 0 #:got result)
         (assert-contains #:expect (cadr result) #:got "(cond ((< n 0) 1)")))

     ;; `--name value' and `--name=value' have to mean the same thing for every
     ;; option that takes a value, and the list of those options is read off the
     ;; specification rather than kept beside it.  This is the test that would
     ;; have caught `--brackets square' and `--label x' being rejected: the two
     ;; spellings were written by hand in a list that drifted.
     (test "every option that takes a value accepts both spellings"
       (let* ((pairs '(("--dialect" . "scheme")
                       ("--severity" . "warning")
                       ("--format" . "null")
                       ("--style" . "community")
                       ("--line-length" . "90")
                       ("--indent" . "4")
                       ("--indent-char" . "tab")
                       ("--brackets" . "square")
                       ("--label" . "spelled.scm")))
              (source "(define (f x)\n(+ x 1))\n")
              (run (lambda (args)
                     (run-sift (append '("format" "--stdin" "--dialect=scheme") args)
                               #:stdin source)))
              (given (map (lambda (pair)
                            (list (car pair)
                                  (run (list (car pair) (cdr pair)))
                                  (run (list (string-append (car pair) "=" (cdr pair))))))
                          pairs)))
         (for-each
          (lambda (entry)
            (let ((space (cadr entry))
                  (equals (caddr entry)))
              (assert-status #:expect 0 #:got space
                             #:name (format #f "~a value is accepted" (car entry)))
              (assert-same-text #:expect (cadr equals) #:got (cadr space)
                                #:name (format #f "~a spells the same both ways" (car entry)))))
          given)))


     (test "an unknown bracket style is a usage error"
       (let ((result (run-sift '("format" "--brackets=curly"
                                 "tests/fixtures/lint/clean.scm"))))
         (assert-status #:expect 2 #:got result)
         (assert-contains #:expect (caddr result) #:got "unknown bracket style")))

     (test "--stdin and --stdout work as a filter"
       (let ((result (run-sift '("format" "--stdin" "--stdout" "--dialect=scheme")
                               #:stdin "(define (f x)\n(+ x 1))\n")))
         (assert-status #:expect 0 #:got result)
         (assert-same-text #:expect "(define (f x)\n  (+ x 1))\n"
                           #:got (cadr result))))

     (test "--indent-char tab writes a tab at eight columns"
       (let ((result (run-sift '("format" "--stdin" "--dialect=scheme"
                                 "--indent-char=tab")
                               #:stdin "(define (f)\n (let ((a 1))\n (let ((b 2))\n (when a\n (list a b)))))\n")))
         (assert-status #:expect 0 #:got result)
         (assert-same-text
          #:expect "(define (f)\n  (let ((a 1))\n    (let ((b 2))\n      (when a\n\t(list a b)))))\n"
          #:got (cadr result))))

     (test "an unknown indentation character is a usage error"
       (let ((result (run-sift '("format" "--indent-char=dot"
                                 "tests/fixtures/lint/clean.scm"))))
         (assert-status #:expect 2 #:got result)
         (assert-contains #:expect (caddr result) #:got "unknown indentation character")))

     (test "a parse error is a refusal, with status 2"
       (with-temp-directory
         (lambda (directory)
           (let ((path (string-append directory "/broken.scm")))
             (spit path "(define (f x)\n  (a b\n")
             (let ((result (run-sift (list "format" path))))
               (assert-status #:expect 2 #:got result)
               (assert-contains #:expect (caddr result) #:got "parse error"))))))

     (test "--force formats what can be read"
       (with-temp-directory
         (lambda (directory)
           (let ((path (string-append directory "/broken.scm")))
             (spit path "(define (f x)\n  (a b\n")
             (let ((result (run-sift (list "format" "--force" path))))
               (assert-status #:expect 0 #:got result))))))

     (test "an unknown command is a usage error, with status 2"
       (let ((result (run-sift '("frobnicate"))))
         (assert-status #:expect 2 #:got result)
         (assert-contains #:expect (caddr result) #:got "Usage:")))

     (test "an unknown dialect is a usage error"
       (let ((result (run-sift '("lint" "--dialect=pascal" "tests/fixtures/lint/clean.scm"))))
         (assert-status #:expect 2 #:got result)
         (assert-contains #:expect (caddr result) #:got "unknown dialect")))

     (test "--write with --stdout is a usage error"
       (let ((result (run-sift '("format" "--write" "--stdout"
                                 "tests/fixtures/lint/clean.scm"))))
         (assert-status #:expect 2 #:got result)
         (assert-contains #:expect (caddr result) #:got "cannot be used together")))

     (test "an unknown checker is a usage error"
       (let ((result (run-sift '("lint" "--checker=nope" "tests/fixtures/lint/clean.scm"))))
         (assert-status #:expect 2 #:got result)
         (assert-contains #:expect (caddr result) #:got "unknown checker")))

     ;; `--stdin' reads one source.  A second operand used to be accepted
     ;; and silently ignored, which turned `--label' into a claim about a
     ;; file that was never opened -- and a linter that answers about some
     ;; other file is worse than one that refuses.
     (test "--stdin with more than one file is a usage error"
       (let ((result (run-sift
                      '("lint" "--stdin" "--dialect=scheme" "a.scm" "b.scm")
                      #:stdin "(define x 1)\n")))
         (assert-status #:expect 2 #:got result)
         (assert-contains #:expect (caddr result) #:got "at most one file")))

     (test "--stdin with one file is the label, and is not a usage error"
       (let ((result (run-sift
                      '("lint" "--stdin" "--dialect=scheme" "my-buffer.scm")
                      #:stdin "(define x 1)\n")))
         (assert-status #:expect 0 #:got result)))

     ;; The label is the *name of the source*, not decoration.  A caller that has
     ;; the text on standard input still knows which file it was reading, and
     ;; that name is the only thing that can pick the dialect -- which is what
     ;; makes sift a formatter plugin for a tool that runs one process per file
     ;; and hands it the text: dprint's exec plugin, with `{{file_path}}'.
     (test "the label picks the dialect, as the file's name would"
       (let ((operand (run-sift '("format" "--stdin" "buffer.el")
                                #:stdin "(defun f ()\n    x)\n"))
             (racket (run-sift '("format" "--stdin" "--label=buffer.rkt")
                               #:stdin "(define (f x)\n(+ x 1))\n"))
             (common-lisp (run-sift '("format" "--stdin" "--label=buffer.lisp")
                                    #:stdin "(defun f ()\n    x)\n")))
         (assert-status #:expect 0 #:got operand)
         (assert-same-text #:expect "(defun f ()\n  x)\n" #:got (cadr operand)
                           #:name "an operand that names an Emacs Lisp file is read as one")
         (assert-status #:expect 0 #:got racket)
         (assert-same-text #:expect "(define (f x)\n  (+ x 1))\n" #:got (cadr racket)
                           #:name "so is a --label that names Racket")
         (assert-status #:expect 0 #:got common-lisp)
         (assert-same-text #:expect "(defun f ()\n  x)\n" #:got (cadr common-lisp)
                           #:name "and one that names Common Lisp")))

     (test "a label sift cannot place is a question, not a guess"
       (let ((result (run-sift '("format" "--stdin" "--label=buffer.txt")
                               #:stdin "(define (f x)\n(+ x 1))\n")))
         (assert-status #:expect 2 #:got result)
         (assert-contains #:expect (caddr result) #:got "buffer.txt")
         (assert-contains #:expect (caddr result) #:got "--dialect")))

     (test "the command line dprint builds formats one file"
       ;; The exec plugin runs one process per file, with the text on stdin, and
       ;; substitutes `{{file_path}}', `{{line_width}}' and `{{indent_width}}'
       ;; into the command it was configured with.  This is that command with
       ;; the three substituted, and the answer it has to give: the formatted
       ;; text, and nothing else on standard output.
       (with-temp-directory
         (lambda (directory)
           (let ((path (string-append directory "/buffer.el")))
             (let ((result (run-sift (list "format" "--stdin"
                                           (string-append "--label=" path)
                                           "--line-length" "80" "--indent" "2")
                                     #:stdin "(defun f ()\n    x)\n")))
               (assert-status #:expect 0 #:got result)
               (assert-same-text #:expect "(defun f ()\n  x)\n"
                                 #:got (cadr result)))))))

     (test "a parse error names the label, and writes nothing"
       ;; A plugin's caller shows what the command said and leaves the file as
       ;; it was, so the message is the whole of what a person reads -- and
       ;; `<stdin>' names none of the fifty files a run covers.
       (let ((result (run-sift '("format" "--stdin" "--label=buffer.el")
                               #:stdin "(defun f (\n")))
         (assert-status #:expect 2 #:got result)
         (assert-same-text #:expect "" #:got (cadr result)
                           #:name "nothing is written, so the caller's file is not clobbered")
         (assert-contains #:expect (caddr result) #:got "buffer.el:1:")
         (assert-contains #:expect (caddr result) #:got "parse error")))

     (test "an unreadable file is a usage error"
       (let ((result (run-sift '("format" "tests/fixtures/no-such-file.scm"))))
         (assert-status #:expect 2 #:got result)
         (assert-contains #:expect (caddr result) #:got "cannot read")))

     ;; Guile hands a `system-error' over with a format string where a
     ;; message would be, so printing it used to tell the user `~A: ~S'
     ;; instead of what went wrong with which file.
     (test "an unreadable file says why, in words"
       (let ((result (run-sift '("format" "tests/fixtures/no-such-file.scm"))))
         (assert-status #:expect 2 #:got result)
         (assert-contains #:expect (caddr result)
           #:got "no-such-file.scm")
         (assert-not-contains #:expect (caddr result) #:got "~A")))

     ;; A directory being walked is a directory being changed: a socket in a
     ;; temporary directory comes and goes, and a dangling symlink is a stat
     ;; that fails.  A linter pointed at a project must say nothing about
     ;; them rather than raise.
     (test "a directory operand skips entries it cannot ask about"
       (with-temp-directory
         (lambda (directory)
           (spit (string-append directory "/real.scm")
                 "(define (f x)   \n  x)\n")
           (symlink (string-append directory "/nowhere.scm")
                    (string-append directory "/ghost.scm"))
           (let ((result (run-sift (list "lint" directory)
                                   #:directory directory)))
             (assert-status #:expect 1 #:got result)
             (assert-contains #:expect (cadr result) #:got "real.scm"
               #:name "the file that could be read was read")))))

     ;; The tests below this line were written inside the test above for
     ;; as long as it was missing a closing parenthesis: they were built
     ;; when it ran, and never registered as tests of their own, so the
     ;; suite reported success for a quarter of itself.
     (test "fix refuses a file that does not parse, and says why"
       (with-temp-directory
         (lambda (directory)
           (let ((path (string-append directory "/broken.scm"))
                 (before "(define (f x)\n  (a b\n"))
             (spit path before)
             (let ((result (run-sift (list "fix" path))))
               (assert-status #:expect 2 #:got result)
               (assert-contains #:expect (caddr result) #:got "parse error")
               (assert-same-text #:expect before #:got (slurp path)
                                 #:name "the file is left exactly as it was"))))))

     (test "fix --force fixes what it can read"
       (with-temp-directory
         (lambda (directory)
           (let ((path (string-append directory "/broken.scm")))
             (spit path "(define (f x)   \n  (a b\n")
             (let ((result (run-sift (list "fix" "--force" path))))
               (assert-status #:expect 1 #:got result)
               (assert-contains #:expect (slurp path)
                 #:got "(define (f x)\n"
                 #:name "the trailing whitespace is gone"))))))

     (test "fix --stdin refuses a buffer that does not parse"
       (let ((result (run-sift '("fix" "--stdin" "--dialect=scheme")
                               #:stdin "(define (f x)\n  (a b\n")))
         (assert-status #:expect 2 #:got result)
         (assert-same-text #:expect "" #:got (cadr result)
                           #:name "no text is written to standard output")))

     (test "lint --format=github writes workflow commands"
       (let* ((result (run-sift '("lint" "--format=github"
                                  "tests/fixtures/lint/dirty.scm")))
              (output (cadr result)))
         (assert-status #:expect 1 #:got result)
         (assert-contains #:expect output #:got "::warning file=")
         (assert-contains #:expect output #:got "title=SIFT001 [trailing-whitespace]")))

     (test "lint --format=sarif writes a SARIF document"
       (let* ((result (run-sift '("lint" "--format=sarif"
                                  "tests/fixtures/lint/dirty.scm")))
              (output (cadr result)))
         (assert-status #:expect 1 #:got result)
         (assert-contains #:expect output #:got "\"version\":\"2.1.0\"")
         (assert-contains #:expect output #:got "\"rules\":")
         (assert-contains #:expect output #:got "\"ruleId\":\"SIFT001\"")
         (assert-contains #:expect output #:got "\"artifactLocation\"")))

     ;; SARIF is read by a service, not by a person, so a field it is
     ;; missing is a field nobody sees: a rule with no help, an artifact
     ;; every result names in full, a region that cannot say how long the
     ;; finding is, a result that cannot be matched with last week's.
     (test "lint --format=sarif describes the rules, the artifacts and the run"
       (let* ((result (run-sift '("lint" "--format=sarif"
                                  "tests/fixtures/lint/dirty.scm")))
              (output (cadr result)))
         (assert-status #:expect 1 #:got result)
         (for-each
          (lambda (field)
            (assert-contains #:expect output #:got field
              #:name (format #f "the document carries ~a" field)))
          '("\"fullDescription\":"
            "\"help\":{\"text\":"
            "\"helpUri\":"
            "\"shortDescription\":"
            "\"invocations\":[{\"executionSuccessful\":true}]"
            "\"artifacts\":[{\"location\":{\"uri\":\"tests/fixtures/lint/dirty.scm\"}"
            "\"roles\":[\"analysisTarget\"]"
            "\"index\":0"
            "\"columnKind\":\"unicodeCodePoints\""
            "\"partialFingerprints\":{\"siftFingerprint/v1\":"
            "\"charOffset\":"
            "\"charLength\":"
            "\"ruleIndex\":0"))
         (assert-contains #:expect output #:got "\"ruleId\":\"SIFT001\""
           #:name "the rule is named by its code")))

     (test "a document format writes one document for the whole run"
       (let* ((result (run-sift '("ci" "--format=sarif"
                                  "tests/fixtures/lint/dirty.scm"
                                  "tests/fixtures/scheme/community/input/messy.scm")))
              (output (cadr result)))
         (assert-status #:expect 1 #:got result)
         ;; two files, one document: a second `$schema' would be a second
         ;; document, which is what a code scanning service cannot read
         (assert-equal #:expect 1 #:got (occurrences "\"$schema\"" output)
           #:name "there is one document")
         (assert-equal #:expect 2 #:got (occurrences "\"analysisTarget\"" output)
           #:name "both files are artifacts")
         ;; a formatting difference is a finding of its own, with a rule of
         ;; its own, so that `ci --format=sarif' says everything `ci' says
         (assert-contains #:expect output #:got "\"ruleId\":\"format\"")
         (assert-contains #:expect output #:got "\"ruleId\":\"SIFT001\"")))

     (test "a document format answers a run of several files once"
       (let* ((result (run-sift '("lint" "--format=json"
                                  "tests/fixtures/lint/dirty.scm"
                                  "tests/fixtures/lint/dirty.scm")))
              (output (cadr result)))
         (assert-status #:expect 1 #:got result)
         (assert-true (string-prefix? "[" output) #:name "it is one array")
         (assert-equal #:expect 1 #:got (occurrences ",{\"file\"" output)
           #:name "one array holds them all")))

     (test "doctor says what ran and what it decided"
       (let ((result (run-sift '("doctor"))))
         (assert-status #:expect 0 #:got result)
         ;; the version is asserted by shape, so that bumping it is one edit
         ;; in one place rather than an edit here too
         (assert-contains #:expect (cadr result) #:got "sift "
           #:name "doctor starts with the version")
         (assert-contains #:expect (cadr result) #:got "rules")
         (assert-contains #:expect (cadr result) #:got "sift.yaml")
         (assert-contains #:expect (cadr result) #:got "Compilers")
         (assert-contains #:expect (cadr result) #:got "Sources")))

     ;; The launcher puts `bin/../src' on the load path, and doctor is
     ;; the command you run so that you do not have to work out where
     ;; the program came from.  Handing the arithmetic back to the
     ;; reader is the one thing that line must not do.
     (test "doctor names the library without a `..' in it"
       (let* ((result (run-sift '("doctor")))
              (line (find (lambda (candidate)
                            (string-contains candidate "library"))
                          (string-split (cadr result) #\newline))))
         (assert-status #:expect 0 #:got result)
         (assert-contains #:expect line #:got "/src"
           #:name "the library line is a directory under the checkout")
         (assert-not-contains #:expect line #:got "..")))

     (test "ci passes on a clean file"
       (let ((result (run-sift '("ci" "tests/fixtures/lint/clean.scm"))))
         (assert-status #:expect 0 #:got result)))

     (test "ci fails when a file is not formatted"
       (let ((result (run-sift '("ci" "tests/fixtures/scheme/community/input/messy.scm"))))
         (assert-status #:expect 1 #:got result)
         (assert-contains #:expect (cadr result) #:got "@@ ")))

     (test "ci fails when the linter has something to say"
       (let ((result (run-sift '("ci" "tests/fixtures/lint/dirty.scm"))))
         (assert-status #:expect 1 #:got result)
         (assert-contains #:expect (cadr result) #:got "[trailing-whitespace]")))

     (test "ci does not write the file it is judging"
       (with-temp-directory
         (lambda (directory)
           (let ((path (string-append directory "/dirty.scm"))
                 (before "(define (f x)\n  (+ x 1))   \n"))
             (spit path before)
             (let ((result (run-sift (list "ci" path))))
               (assert-status #:expect 1 #:got result)
               (assert-same-text #:expect before #:got (slurp path)))))))

     (test "ci refuses to fix"
       (let ((result (run-sift '("ci" "--fix" "tests/fixtures/lint/clean.scm"))))
         (assert-status #:expect 2 #:got result)
         (assert-contains #:expect (caddr result) #:got "never fixes")))

     (test "ci --format=github turns formatting differences into annotations"
       (let ((result (run-sift '("ci" "--format=github"
                                 "tests/fixtures/scheme/community/input/messy.scm"))))
         (assert-status #:expect 1 #:got result)
         (assert-contains #:expect (cadr result) #:got "::error file=")))

     (test "install-hooks writes a pre-commit hook"
       (with-temp-directory
         (lambda (directory)
           (let ((git (string-append directory "/.git")))
             (mkdir git)
             (let ((result (run-sift '("install-hooks") #:directory directory)))
               (assert-status #:expect 0 #:got result)
               (let ((hook (string-append git "/hooks/pre-commit")))
                 (assert-true (file-exists? hook)
                   #:name "the hook was written")
                 (assert-contains #:expect (slurp hook) #:got "sift")))))))

     (test "install-hooks leaves an existing hook alone"
       (with-temp-directory
         (lambda (directory)
           (let ((git (string-append directory "/.git")))
             (spit (string-append git "/hooks/pre-commit") "#!/bin/sh\ntrue\n")
             (let ((result (run-sift '("install-hooks") #:directory directory)))
               (assert-status #:expect 2 #:got result)
               (assert-contains #:expect (caddr result) #:got "already exists"))))))

     (test "install-hooks --force replaces one"
       (with-temp-directory
         (lambda (directory)
           (let ((git (string-append directory "/.git")))
             (spit (string-append git "/hooks/pre-commit") "#!/bin/sh\ntrue\n")
             (let ((result (run-sift '("install-hooks" "--force")
                                     #:directory directory)))
               (assert-status #:expect 0 #:got result)
               (assert-contains #:expect
                 (slurp (string-append git "/hooks/pre-commit"))
                 #:got "sift"))))))

     (test "install-hooks outside a repository is a usage error"
       (with-temp-directory
         (lambda (directory)
           (let ((result (run-sift '("install-hooks") #:directory directory)))
             (assert-status #:expect 2 #:got result)
             (assert-contains #:expect (caddr result) #:got "no git repository")))))

     (test "list-checkers prints a table"
       (let ((result (run-sift '("list-checkers"))))
         (assert-status #:expect 0 #:got result)
         (assert-contains #:expect (cadr result) #:got "trailing-whitespace")
         (assert-contains #:expect (cadr result) #:got "SEVERITY")))

     (test "list-checkers --dialect filters to the dialect"
       (let ((result (run-sift '("list-checkers" "--dialect=elisp"))))
         (assert-status #:expect 0 #:got result)
         (assert-contains #:expect (cadr result) #:got "docstring-missing")
         (assert-not-contains #:expect (cadr result) #:got "internal-define")))

     (test "explain documents a checker"
       (let ((result (run-sift '("explain" "if-without-else"))))
         (assert-status #:expect 0 #:got result)
         (assert-contains #:expect (cadr result) #:got "DESCRIPTION")
         (assert-contains #:expect (cadr result) #:got "DIALECTS")))

     (test "explain answers 2 for a checker it does not know"
       (let ((result (run-sift '("explain" "no-such-checker"))))
         (assert-status #:expect 2 #:got result)
         (assert-contains #:expect (caddr result) #:got "unknown checker")))

     ;; A pseudo rule has a name and a meaning but no code and no rule page, so
     ;; `explain' has to answer it some other way than "it does not exist".
     (test "explain describes a finding that is not a rule"
       (let ((result (run-sift '("explain" "compiler"))))
         (assert-status #:expect 0 #:got result)
         (assert-contains #:expect (cadr result) #:got "DESCRIPTION")
         (assert-contains #:expect (cadr result)
           #:got "the dialect's own compiler")))

     ;; `--com' fits `--comment-align' and `--compiler'.  Picking one silently
     ;; would reformat a file the caller never asked about, so the run names
     ;; both candidates instead.
     (test "an abbreviation that fits two options is refused by name"
       (let ((result (run-sift '("format" "--com"
                                 "tests/fixtures/scheme/community/input/messy.scm"))))
         (assert-status #:expect 2 #:got result)
         (assert-contains #:expect (caddr result) #:got "ambiguous")
         (assert-contains #:expect (caddr result) #:got "--comment-align")
         (assert-contains #:expect (caddr result) #:got "--compiler")))

     (test "config show prints the effective configuration"
       (let ((result (run-sift '("config" "show"))))
         (assert-status #:expect 0 #:got result)
         (assert-contains #:expect (cadr result) #:got "line-length")
         (assert-contains #:expect (cadr result) #:got "style")))

     (test "config explain documents a key"
       (let ((result (run-sift '("config" "explain" "line-length"))))
         (assert-status #:expect 0 #:got result)
         (assert-contains #:expect (cadr result) #:got "--line-length"))))

   ;; ===== --compiler =====
   ;;
   ;; A suite of its own: a run has to ask a compiler to answer these, and the
   ;; tests above describe the rules alone.

   (suite "--compiler"
     #:concurrent? #f

     ;; The compiler's findings reach every path a rule's own findings reach:
     ;; the human report, the json and sarif documents, the severity threshold,
     ;; the exclusion list and the suppression comments.  Each test states one
     ;; of those, and each skips when `guild' is absent, as `tests/compiler.scm'
     ;; does.

     (test "--compiler adds the compiler's findings to a lint run"
       (if (not (compiler-available? 'scheme))
         (assert-true #t #:name "guild is not installed; skipped")
         (with-temp-directory
           (lambda (directory)
             (let ((source (string-append directory "/unbound.scm")))
               (spit source "(define (f x) (g x))\n(define (h) (f 1 2))\n")
               ;; `--severity warning' is stated rather than inherited: this
               ;; checkout's own sift.yaml raises the threshold, and a test that
               ;; leaned on it would be stating a property of the repository's
               ;; configuration instead of the flag's.
               (let ((result (run-sift (list "lint" "--compiler"
                                             "--severity" "warning" source))))
                 (assert-status #:expect 1 #:got result)
                 (assert-contains #:expect (cadr result) #:got "unbound variable")
                 (assert-contains #:expect (cadr result)
                   #:got "wrong number of arguments")))))))

     (test "without --compiler the rules alone say nothing about unbound names"
       (if (not (compiler-available? 'scheme))
         (assert-true #t #:name "guild is not installed; skipped")
         (with-temp-directory
           (lambda (directory)
             (let ((source (string-append directory "/unbound.scm")))
               ;; This text earns no finding from the rules at any threshold:
               ;; name resolution is the compiler's question, not theirs.  The
               ;; names are spelled out because a single-letter name is a
               ;; finding of its own and would state the wrong thing here.
               (spit source "(define (helper value) (missing-fn value))\n")
               (let ((result (run-sift (list "lint" "--severity" "info" source))))
                 (assert-status #:expect 0 #:got result)
                 (assert-equal #:expect 0
                   #:got (occurrences "[compiler]" (cadr result)))))))))

     (test "--compiler says nothing about a file that compiles"
       (if (not (compiler-available? 'scheme))
         (assert-true #t #:name "guild is not installed; skipped")
         (with-temp-directory
           (lambda (directory)
             (let ((source (string-append directory "/fine.scm")))
               (spit source "(define (f x) x)\n")
               (let ((result (run-sift (list "lint" "--compiler" source))))
                 (assert-status #:expect 0 #:got result)
                 (assert-equal #:expect 0
                   #:got (occurrences "[compiler]" (cadr result)))))))))

     ;; The format a pipeline consumes is the one a finding has to reach.  These
     ;; two are the regression the review found: the findings were appended on
     ;; the human path only, so a machine format answered `[]' with status 0.
     (test "--compiler reaches the json document"
       (if (not (compiler-available? 'scheme))
         (assert-true #t #:name "guild is not installed; skipped")
         (with-temp-directory
           (lambda (directory)
             (let ((source (string-append directory "/unbound.scm")))
               (spit source "(define (f x) (g x))\n(define (h) (f 1 2))\n")
               (let ((result (run-sift (list "lint" "--compiler"
                                             "--severity" "warning"
                                             "--format" "json" source))))
                 (assert-status #:expect 1 #:got result)
                 (assert-contains #:expect (cadr result)
                   #:got "\"checker\":\"compiler\"")
                 (assert-contains #:expect (cadr result)
                   #:got "wrong number of arguments")))))))

     (test "--compiler reaches the sarif document"
       (if (not (compiler-available? 'scheme))
         (assert-true #t #:name "guild is not installed; skipped")
         (with-temp-directory
           (lambda (directory)
             (let ((source (string-append directory "/unbound.scm")))
               (spit source "(define (f x) (g x))\n(define (h) (f 1 2))\n")
               (let ((result (run-sift (list "lint" "--compiler"
                                             "--severity" "warning"
                                             "--format" "sarif" source))))
                 (assert-status #:expect 1 #:got result)
                 (assert-contains #:expect (cadr result)
                   #:got "\"ruleId\":\"compiler\"")
                 ;; a pseudo rule has no rule page, so the document points at
                 ;; the tool's home rather than at an anchor nobody wrote
                 (assert-contains #:expect (cadr result)
                   #:got "https://github.com/jjba23/sift")))))))

     (test "the severity threshold filters a compiler finding"
       (if (not (compiler-available? 'scheme))
         (assert-true #t #:name "guild is not installed; skipped")
         (with-temp-directory
           (lambda (directory)
             (let ((source (string-append directory "/unbound.scm")))
               (spit source "(define (f x) (g x))\n")
               ;; every scheme compiler diagnostic is a warning, so a project
               ;; that reports only errors does not fail on one
               (let ((result (run-sift (list "lint" "--compiler"
                                             "--severity" "error" source))))
                 (assert-status #:expect 0 #:got result)
                 (assert-equal #:expect 0
                   #:got (occurrences "[compiler]" (cadr result)))))))))

     (test "--exclude-checker compiler removes the compiler's findings"
       (if (not (compiler-available? 'scheme))
         (assert-true #t #:name "guild is not installed; skipped")
         (with-temp-directory
           (lambda (directory)
             (let ((source (string-append directory "/unbound.scm")))
               (spit source "(define (f x) (g x))\n")
               (let ((result (run-sift (list "lint" "--compiler"
                                             "--severity" "warning"
                                             "--exclude-checker" "compiler"
                                             source))))
                 (assert-status #:expect 0 #:got result)
                 (assert-equal #:expect 0
                   #:got (occurrences "[compiler]" (cadr result)))))))))

     (test "a suppression comment silences a compiler finding"
       (if (not (compiler-available? 'scheme))
         (assert-true #t #:name "guild is not installed; skipped")
         (with-temp-directory
           (lambda (directory)
             (let ((source (string-append directory "/silenced.scm")))
               (spit source (string-append
                             ";; sift:disable-next-line compiler\n"
                             "(define (f x) (g x))\n"))
               (let ((result (run-sift (list "lint" "--compiler"
                                             "--severity" "warning" source))))
                 (assert-status #:expect 0 #:got result)
                 (assert-equal #:expect 0
                   #:got (occurrences "[compiler]" (cadr result)))))))))

     (test "a compiler finding about stdin names <stdin>, not the compiler"
       (if (not (compiler-available? 'scheme))
         (assert-true #t #:name "guild is not installed; skipped")
         (let ((result (run-sift (list "lint" "--compiler" "--stdin"
                                       "--dialect" "scheme"
                                       "--severity" "warning")
                                 #:stdin "(define (f x) (g x))\n")))
           (assert-status #:expect 1 #:got result)
           (assert-contains #:expect (cadr result) #:got "<stdin>:")
           (assert-equal #:expect 0
             #:got (occurrences "guild:1:" (cadr result))))))

     (test "the compiler is asked once per file"
       (if (not (compiler-available? 'scheme))
         (assert-true #t #:name "guild is not installed; skipped")
         (with-temp-directory
           (lambda (directory)
             ;; A `guild' on PATH that logs each invocation and runs the real
             ;; one: the count is the promise, and a shim is the only way to
             ;; observe it from outside the process.
             (let* ((shim-directory (string-append directory "/bin"))
                    (log (string-append directory "/calls.log"))
                    (real (search-path (string-split (getenv "PATH") #\:)
                                       "guild"))
                    (source (string-append directory "/unbound.scm"))
                    (previous-path (getenv "PATH")))
               (make-directories shim-directory)
               (spit (string-append shim-directory "/guild")
                     (format #f "#!/bin/sh\necho call >> ~a\nexec ~a \"$@\"\n"
                             log real))
               (chmod (string-append shim-directory "/guild") #o755)
               (spit source "(define (f x) (g x))\n(define (h) (f 1 2))\n")
               (dynamic-wind
                 (lambda ()
                   (setenv "PATH" (string-append shim-directory ":" previous-path)))
                 (lambda ()
                   (let ((result (run-sift (list "lint" "--compiler"
                                                 "--severity" "warning" source))))
                     (assert-status #:expect 1 #:got result)
                     (assert-equal #:expect 1
                       #:got (length (filter (lambda (line)
                                               (not (string-null? line)))
                                             (string-split (slurp log)
                                                           #\newline))))))
                 (lambda () (setenv "PATH" previous-path))))))))

     (test "--fix --compiler reports what the compiler says about the fixed text"
       (if (not (compiler-available? 'scheme))
         (assert-true #t #:name "guild is not installed; skipped")
         (with-temp-directory
           (lambda (directory)
             (let ((source (string-append directory "/fixable.scm")))
               (spit source "(define (helper value) (missing-fn value))\n")
               (let ((result (run-sift (list "lint" "--fix" "--compiler"
                                             "--severity" "warning" source))))
                 ;; the flag is not silently dropped: the finding survives the
                 ;; fix, because no fix can rewrite an unbound name.
                 (assert-status #:expect 1 #:got result)
                 (assert-contains #:expect (cadr result)
                   #:got "missing-fn"))))))))

   ;; The configuration a project can actually write in its own file.  These
   ;; are the two settings the README documents in YAML, and a YAML reader can
   ;; only give them if it reads a two-element list as a pair and an empty flow
   ;; sequence as an empty list.  Both were unreadable: `indent-rules' was
   ;; rejected as "not a list of pairs" however it was written, and `[]' became
   ;; a list holding one empty string.

   (suite "project configuration"
     #:concurrent? #f

     (test "indent-rules written as a YAML sequence indents the macro"
       (with-temp-directory
         (lambda (directory)
           (spit (string-append directory "/sift.yaml")
                 "indent-rules:\n  - [with-my-thing, 2]\n")
           (spit (string-append directory "/macro.scm")
                 "(with-my-thing\n(a)\n(b))\n")
           (let ((result (run-sift '("format" "macro.scm") #:directory directory)))
             (assert-status #:expect 0 #:got result)
             (assert-same-text #:expect "(with-my-thing\n  (a)\n  (b))\n"
                               #:got (cadr result))))))

     (test "an empty flow sequence is an empty list of names"
       (with-temp-directory
         (lambda (directory)
           (spit (string-append directory "/sift.yaml") "exclude-checkers: []\n")
           (let ((result (run-sift '("config" "show") #:directory directory)))
             (assert-status #:expect 0 #:got result)
             (assert-contains #:expect (cadr result)
               #:got "exclude-checkers: []")))))

     ;; `inlay-hints' is one setting with three shapes: off, on, and the list
     ;; of kinds.  A project writes it in its own file, so the YAML reader has
     ;; to give all three.
     (test "the inlay hints a project asks for are readable in YAML"
       (with-temp-directory
         (lambda (directory)
           (spit (string-append directory "/sift.yaml")
                 "inlay-hints: [parameters, types]\n")
           (let ((result (run-sift '("config" "show") #:directory directory)))
             (assert-status #:expect 0 #:got result)
             (assert-contains #:expect (cadr result)
               #:got "inlay-hints: [parameters, types]")))))

     (test "and off is a shape the setting accepts"
       (with-temp-directory
         (lambda (directory)
           (spit (string-append directory "/sift.yaml") "inlay-hints: false\n")
           (let ((result (run-sift '("config" "show") #:directory directory)))
             (assert-status #:expect 0 #:got result)
             (assert-contains #:expect (cadr result) #:got "inlay-hints: []")))))

     ;; --- --watch -------------------------------------------------------
     ;;
     ;; A watch is a promise about a process that does not exit, so the test is
     ;; a real one: start sift, read what it said, change the file it is
     ;; watching, and read what it says next.  Waiting for the text rather than
     ;; for a number of seconds is what keeps that from being a race.

     (test "--watch is refused by a command that reads no files"
       (let ((result (run-sift '("version" "--watch"))))
         (assert-status #:expect 2 #:got result)
         (assert-contains #:expect (caddr result)
           #:got "--watch re-runs a command that reads files")))

     (test "--watch and --stdin cannot be used together"
       (let ((result (run-sift '("lint" "--watch" "--stdin") #:stdin "(a)\n")))
         (assert-status #:expect 2 #:got result)
         (assert-contains #:expect (caddr result)
           #:got "--watch waits for files to change")))

     (test "--watch needs something to watch"
       (let ((result (run-sift '("lint" "--watch") #:stdin "")))
         (assert-status #:expect 2 #:got result)
         (assert-contains #:expect (caddr result)
           #:got "--watch needs a file or a directory to watch")))

     (test "lint --watch runs again when the file it is watching changes"
       (with-temp-directory
         (lambda (directory)
           (let* ((path (string-append directory "/watched.scm"))
                  (handle #f))
             (spit path "(define (f) 1)\n")
             (set! handle (start-sift '("lint" "--watch" "watched.scm")
                                      #:directory directory))
             (dynamic-wind
               (lambda () #f)
               (lambda ()
                 (assert-true
                   (if (wait-for-text (cadr handle) "1 file checked") #t #f)
                   #:name "the first run answers before anything changes")
                 (assert-contains #:expect (slurp (caddr handle))
                   #:got "1 file watched; waiting for a change")
                 (spit path "(define (f)\n  (if a b))\n")
                 (assert-true
                   (if (wait-for-text (cadr handle) "if-without-else") #t #f)
                   #:name "the run after the edit reports the new finding")
                 (assert-contains #:expect (slurp (cadr handle))
                   #:got "1 file checked, 0 warnings, 0 errors"))
               (lambda () (stop-sift handle)))))))

     (test "lint --watch notices a file that appears in the directory it watches"
       (with-temp-directory
         (lambda (directory)
           (let ((handle #f))
             (spit (string-append directory "/one.scm") "(define (f) 1)\n")
             (set! handle (start-sift '("lint" "--watch" ".") #:directory directory))
             (dynamic-wind
               (lambda () #f)
               (lambda ()
                 (assert-true
                   (if (wait-for-text (caddr handle) "1 file watched") #t #f)
                   #:name "it watches what the run read, not what it was given")
                 (spit (string-append directory "/two.scm")
                       "(define (g)\n  (if a b))\n")
                 (assert-true
                   (if (wait-for-text (cadr handle) "two.scm:2:4") #t #f)
                   #:name "the file that appeared is read, without being named")
                 (assert-contains #:expect (slurp (caddr handle))
                   #:got "2 files watched"))
               (lambda () (stop-sift handle))))))))))
