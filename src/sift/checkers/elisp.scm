;; sift --- Emacs Lisp checkers
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Emacs Lisp is the dialect with the most to say about how code is written
;; down.  The Emacs Lisp Reference Manual asks every command, function and
;; variable intended for users to carry a docstring, asks the first line of
;; that docstring to be a complete sentence that fits in 74 columns for
;; `apropos', asks continuation lines to start at column zero, and asks the
;; first sentence to be in the imperative -- "Return ...", not "Returns ...".
;; These checkers report what the manual asks for, each one separately, so a
;; project can take the ones it wants.

;;; Code:

(define-module (sift checkers elisp)
  #:declarative? #t
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:use-module (sift strings)
  #:use-module (ice-9 format)
  #:use-module (sift records)
  #:use-module (sift reader)
  #:use-module (sift check base)
  #:export (elisp-checkers
            docstring-missing-checker
            docstring-first-line-checker
            docstring-indent-checker
            lexical-binding-missing-checker
            interactive-without-docstring-checker
            checkdoc-style-verb-checker
            provide-missing-checker
            declare-indent-checker
            docstring-arguments-checker
            docstring-before-interactive-checker
            require-cl-checker
            save-excursion-set-buffer-checker
            interactive-without-arguments-checker
            commentary-missing-checker
            package-summary-checker
            package-url-checker
            package-version-checker
            package-keywords-checker
            package-requires-checker
            provide-mismatch-checker
            package-name-emacs-checker
            lexical-binding-first-line-checker
            reserved-keybindings-checker
            eval-after-load-checker
            literal-emacs-path-checker
            autoload-private-checker))

;;; ===== helpers =====

(define documented-heads
  '(defun defmacro defsubst defvar defcustom))

(define (string-value node)
  "Return the text a string node holds, without its quotes."
  (let ((value (node-value node)))
    (if (and (>= (string-length value) 2)
          (char=? (string-ref value 0) #\")
          (char=? (string-ref value (- (string-length value) 1)) #\"))
      (substring value 1 (- (string-length value) 1))
      value)))

(define (docstring-text node)
  "Return the text of a docstring node, without its quotes."
  (string-value node))

(define (docstring-first-line text)
  (let ((newline (string-index text #\newline)))
    (if newline (substring text 0 newline) text)))

;;; ===== docstring-missing =====

(define (docstring-missing-warnings ast source dialect)
  (let ((warnings '()))
    (for-each-form
     (lambda (node)
       (let ((head (and (node-list? node) (node-head-name node))))
         (when (and head
                 (memq head documented-heads)
                 (not (docstring-node node))
                 ;; a bare (defvar x) declares without defining, and needs
                 ;; no docstring
                 (>= (argument-count node) 2))
           (set! warnings
                 (cons (make-lint-warning
                        'docstring-missing 'warning
                        (format #f "`~a` form has no docstring" head)
                        (node-start node))
                       warnings)))))
     ast)
    (reverse warnings)))

(define docstring-missing-checker
  (checker 'docstring-missing
           "`defun`, `defmacro`, `defsubst`, `defvar` or `defcustom` without a docstring"
           '(elisp)
           docstring-missing-warnings
           #:severity 'warning
           #:example '((input . "(defun f (x) (+ x 1))")
                       (fix . "no automatic fix; write the docstring"))))

;;; ===== docstring-first-line =====

(define (docstring-first-line-warnings ast source dialect)
  (let ((warnings '()))
    (define (report node message)
      (set! warnings
            (cons (make-lint-warning 'docstring-first-line 'warning message
                                     (node-start node))
                  warnings)))
    (for-each-form
     (lambda (node)
       (when (node-list? node)
         (let ((doc (docstring-node node)))
           (when doc
             (let* ((text (docstring-text doc))
                    (first (docstring-first-line text)))
               (unless (string-null? first)
                 (when (> (string-length first) 74)
                   (report doc
                           (format #f "the first line is ~a columns long; the manual asks for 74"
                                   (string-length first))))
                 (let ((initial (car (string->list first))))
                   (when (and initial (char-lower-case? initial))
                     (report doc "the first line does not start with a capital letter")))
                 (let ((last (car (reverse (string->list (string-trim-right first))))))
                   (when (and last
                           (not (memv last '(#\. #\? #\! #\:))))
                     (report doc "the first line does not end with a period")))))))))
     ast)
    (reverse warnings)))

(define docstring-first-line-checker
  (checker 'docstring-first-line
           "The first line of a docstring is not a capitalised sentence ending in a period"
           '(elisp)
           docstring-first-line-warnings
           #:severity 'warning
           #:example '((input . "(defun f (x)\n  \"returns x.\"\n  x)")
                       (fix . "no automatic fix; rewrite the first line"))))

;;; ===== docstring-indent =====

(define (docstring-indent-warnings ast source dialect)
  (let ((warnings '()))
    (for-each-form
     (lambda (node)
       (when (node-list? node)
         (let ((doc (docstring-node node)))
           (when doc
             (let* ((text (docstring-text doc))
                    (lines (cdr (string-split text #\newline))))
               (when (any (lambda (line)
                            (and (not (string-null? line))
                              (memv (string-ref line 0) '(#\space #\tab))))
                          lines)
                 (set! warnings
                       (cons (make-lint-warning
                              'docstring-indent 'warning
                              "docstring continuation lines are indented; start them at column zero"
                              (node-start doc))
                             warnings))))))))
     ast)
    (reverse warnings)))

(define docstring-indent-checker
  (checker 'docstring-indent
           "Docstring continuation lines are indented instead of starting at column zero"
           '(elisp)
           docstring-indent-warnings
           #:severity 'warning
           #:example '((input . "(defun f (x)\n  \"Doc.\n    More.\"\n  x)")
                       (fix . "no automatic fix; unindent the continuation lines"))))

;;; ===== lexical-binding-missing =====

(define (first-lines source n)
  (take (string-split source #\newline) (min n (length (string-split source #\newline)))))

(define (lexical-binding-present? source)
  (any (lambda (line) (string-find line "lexical-binding: t"))
       (first-lines source 2)))

(define (lexical-binding-missing-warnings ast source dialect)
  (if (lexical-binding-present? source)
    '()
    (list (make-lint-warning/range
           'lexical-binding-missing 'warning
           "the file does not declare `lexical-binding: t'"
           (make-source-location #f 1 1 0 0)
           0 0
           (lambda (source start end)
             ";;; -*- lexical-binding: t; -*-\n")))))

(define lexical-binding-missing-checker
  (checker 'lexical-binding-missing
           "The file header lacks `-*- lexical-binding: t; -*-`"
           '(elisp)
           lexical-binding-missing-warnings
           #:severity 'warning
           #:example '((input . ";;; foo.el --- a package\n")
                       (fix . "insert \"-*- lexical-binding: t; -*-\" in the file header"))))

;;; ===== interactive-without-docstring =====

(define (interactive-without-docstring-warnings ast source dialect)
  (let ((warnings '()))
    (for-each-form
     (lambda (node)
       (let ((head (and (node-list? node) (node-head-name node))))
         (when (and head (memq head '(defun defmacro)))
           (let ((interactive (find (lambda (element)
                                      (list-headed-by? element 'interactive))
                                    (body-elements node 3))))
             (when (and interactive (not (docstring-node node)))
               (set! warnings
                     (cons (make-lint-warning
                            'interactive-without-docstring 'warning
                            "an interactive command without a docstring"
                            (node-start interactive))
                           warnings)))))))
     ast)
    (reverse warnings)))

(define interactive-without-docstring-checker
  (checker 'interactive-without-docstring
           "An `interactive` command without a docstring"
           '(elisp)
           interactive-without-docstring-warnings
           #:severity 'warning
           #:example '((input . "(defun my-command ()\n  (interactive)\n  (message \"hi\"))")
                       (fix . "no automatic fix; document the command"))))

;;; ===== checkdoc-style-verb =====

(define third-person-verbs
  '("Returns" "Calls" "Creates" "Sets" "Gets" "Checks" "Adds" "Removes"
    "Starts" "Stops" "Opens" "Closes" "Kills" "Sends" "Loads" "Builds"
    "Computes" "Converts" "Displays" "Draws" "Finds" "Formats" "Makes"
    "Moves" "Parses" "Prints" "Reads" "Runs" "Shows" "Sorts" "Toggles"
    "Updates" "Writes"))

(define (checkdoc-style-verb-warnings ast source dialect)
  (let ((warnings '()))
    (for-each-form
     (lambda (node)
       (when (node-list? node)
         (let ((doc (docstring-node node)))
           (when doc
             (let* ((first (docstring-first-line (docstring-text doc)))
                    (word (car (string-split first #\space))))
               (when (and word (member word third-person-verbs))
                 (set! warnings
                       (cons (make-lint-warning
                              'checkdoc-style-verb 'info
                              (format #f "the docstring opens with `~a`; use the imperative"
                                      word)
                              (node-start doc))
                             warnings))))))))
     ast)
    (reverse warnings)))

(define checkdoc-style-verb-checker
  (checker 'checkdoc-style-verb
           "Docstring first sentence uses the third person instead of the imperative"
           '(elisp)
           checkdoc-style-verb-warnings
           #:severity 'info
           #:example '((input . "(defun f (x)\n  \"Returns x.\"\n  x)")
                       (fix . "no automatic fix; write \"Return x.\""))))

;;; ===== provide-missing =====

(define (defines-something? ast)
  (let ((found #f))
    (for-each-top-level
     (lambda (node)
       (let ((head (and (node-list? node) (node-head-name node))))
         (when (and head (memq head '(defun defmacro defsubst defvar
                                            defcustom defface define-minor-mode)))
           (set! found #t))))
     ast)
    found))

(define (provide-missing-warnings ast source dialect)
  (if (or (not (defines-something? ast))
        (any (lambda (node) (list-headed-by? node 'provide))
             (filter node-data? ast)))
    '()
    (let* ((last-node (car (reverse (filter node-data? ast))))
           (index (if last-node (node-end-index last-node) 0))
           (line (if last-node (source-location-line (node-end last-node)) 1)))
      (list (make-lint-warning
             'provide-missing 'warning
             "the file defines a package but never calls `provide`"
             (make-source-location #f line 1 index index))))))

(define provide-missing-checker
  (checker 'provide-missing
           "The file defines a package but has no final `(provide 'feature)`"
           '(elisp)
           provide-missing-warnings
           #:severity 'warning
           #:example '((input . "(defun my-f ()\n  \"Do it.\"\n  nil)")
                       (fix . "no automatic fix; add (provide 'my-feature) at the end"))))

;;; ===== declare-indent =====

(define (declare-indent-warnings ast source dialect)
  (let ((warnings '()))
    (for-each-form
     (lambda (node)
       (when (and (node-list? node)
               (head-is-one-of? node '(defun defmacro defsubst
                                             cl-defun cl-defmacro)))
         (let ((open-column (node-column node)))
           (for-each
            (lambda (element)
              (when (list-headed-by? element 'declare)
                ;; node-column is 1-based, so the body's column is the
                ;; opener's column plus two, and it starts that many
                ;; characters in from the beginning of the line
                (let ((expected (+ open-column 2)))
                  (unless (= (node-column element) expected)
                    (let* ((previous (previous-element node element))
                           (start (if previous (node-end-index previous)
                                    (node-index element))))
                      (set! warnings
                            (cons (make-lint-warning/range
                                   'declare-indent 'info
                                   (format #f "`declare` should be indented ~a columns from `~a`"
                                           (- expected open-column)
                                           (node-head-name node))
                                   (node-start element)
                                   start (node-index element)
                                   (lambda (source s e)
                                     (string-append "\n"
                                                    (make-string (- expected 1)
                                                                 #\space))))
                                  warnings)))))))
            (body-elements node 3)))))
     ast)
    (reverse warnings)))

(define (previous-element node element)
  "Return the element of @var{node} before @var{element}, or @code{#f}."
  (let loop ((rest (node-elements node)) (previous #f))
    (cond [(null? rest) #f]
          [(eq? (car rest) element) previous]
          [else (loop (cdr rest) (car rest))])))

(define declare-indent-checker
  (checker 'declare-indent
           "`declare` not indented two columns from the enclosing `defun`"
           '(elisp)
           declare-indent-warnings
           #:severity 'info
           #:example '((input . "(defun f (x)\n    (declare (indent 1))\n  x)")
                       (fix . "indent the `declare` two columns from the `defun`"))))

;;; ===== docstring-before-interactive =====

(define (docstring-before-interactive-warnings ast source dialect)
  (let ((warnings '()))
    (define (displaced-docstring body)
      "Return a string literal among the first body forms, or @code{#f}."
      (let loop ((rest body) (n 0))
        (cond
          [(or (null? rest) (>= n 3)) #f]
          [(string-atom? (car rest)) (car rest)]
          [else (loop (cdr rest) (+ n 1))])))
    (for-each-form
     (lambda (node)
       (let ((head (and (node-list? node) (node-head-name node))))
         (when (and head (memq head '(defun defmacro defsubst cl-defun
                                            cl-defmacro)))
           ;; Emacs reads a docstring from the first form of the body only, so
           ;; a string after `interactive` or `declare` documents nothing
           (unless (docstring-node node)
             (let ((string (displaced-docstring (body-elements node 3))))
               (when string
                 (set! warnings
                       (cons (make-lint-warning 'docstring-before-interactive
                                                'warning
                                                "this string is in the body, not at its head"
                                                (node-start string))
                             warnings))))))))
     ast)
    (reverse warnings)))

(define docstring-before-interactive-checker
  (checker 'docstring-before-interactive
           "A docstring that is not the first form in the body, so Emacs never reads it"
           '(elisp)
           docstring-before-interactive-warnings
           #:severity 'warning
           #:example '((input . "(defun f ()\n  (interactive)\n  \"Say hi.\"\n  (message \"hi\"))")
                       (fix . "no automatic fix; move the docstring above `interactive`"))))

;;; ===== docstring-arguments =====

(define (parameter-names node)
  "Return the parameter names in the argument list of @var{node}.

Only plain names count: a parameter written as @code{(name default)} for an
optional argument contributes @code{name}, and a marker such as
@code{&optional} contributes nothing."
  ;; the first argument of a `defun` is the name; the second is the list of
  ;; parameters
  (let* ((arguments (form-arguments node))
         (formals (and (pair? arguments) (pair? (cdr arguments))
                    (cadr arguments))))
    (when (node-list? formals)
      (append-map
       (lambda (element)
         (cond
           [(node-atom? element)
            (let ((value (node-value element)))
              (if (or (member value '("&optional" "&rest" "&key" "&aux"
                                      "&allow-other-keys" "&body"))
                    (not value))
                '()
                (list value)))]
           [(node-list? element)
            (let ((head (node-head element)))
              (if (and head (node-atom? head)
                    (eq? (node-atom-type head) 'symbol))
                (list (node-value head))
                '()))]
           [else '()]))
       (node-elements formals)))))

(define (docstring-words text)
  "Return the words of a docstring, lower-cased.

Matching a parameter name as a substring would accept \"Add two numbers.\"
as mentioning the argument `a`; matching it as a word is what checkdoc
does, and what a reader does."
  (map string-downcase (string-words text)))

(define (docstring-arguments-warnings ast source dialect)
  (let ((warnings '()))
    (for-each-form
     (lambda (node)
       (let ((head (and (node-list? node) (node-head-name node))))
         (when (and head (memq head '(defun defmacro defsubst cl-defun
                                            cl-defmacro cl-defsubst)))
           (let ((doc (docstring-node node)))
             (when doc
               (let ((words (docstring-words (node-value doc))))
                 (for-each
                  (lambda (parameter)
                    (unless (member (string-downcase parameter) words)
                      (set! warnings
                            (cons (make-lint-warning 'docstring-arguments 'info
                                                     (format #f "the docstring does not mention the argument `~a`"
                                                             parameter)
                                                     (node-start doc))
                                  warnings))))
                  (parameter-names node))))))))
     ast)
    (reverse warnings)))

(define docstring-arguments-checker
  (checker 'docstring-arguments
           "An Emacs Lisp docstring that does not mention one of its arguments"
           '(elisp)
           docstring-arguments-warnings
           #:severity 'info
           #:example '((input . "(defun add (a b)\n  \"Add two numbers.\"\n  (+ a b))")
                       (fix . "(defun add (a b)\n  \"Add A and B.\"\n  (+ a b))"))))

;;; ===== require-cl =====
;;;
;;; The `cl' library is deprecated: the Emacs Lisp Coding Conventions ask for
;;; `cl-lib', whose names are prefixed so that they cannot collide with the
;;; function the file was going to call, and whose macros the compiler can
;;; inline.  Loading `cl' also defines the old unprefixed names for the whole
;;; session, which is the part that outlives the file.

(define legacy-cl-libraries '("cl" "cl-macs" "cl-seq" "cl-extra" "cl-19"))

(define (library-name node)
  "Return the library name @var{node} names, or @code{#f}."
  (cond
    [(node-atom? node)
     (and (memq (node-atom-type node) '(symbol string)) (node-value node))]
    [(node-prefix? node)
     (let ((child (node-child node)))
       (and child (node-atom? child) (node-value child)))]
    [else #f]))

(define (require-cl-warnings ast source dialect)
  (let ((warnings '()))
    (for-each-form
     (lambda (node)
       (when (list-headed-by? node 'require)
         (let ((library (and (pair? (form-arguments node))
                          (library-name (car (form-arguments node))))))
           (when (and library (member library legacy-cl-libraries))
             (set! warnings
                   (cons (make-lint-warning
                          'require-cl 'warning
                          (format #f "`~a` is the deprecated Common Lisp compatibility library; `cl-lib` is the one Emacs still ships"
                                  library)
                          (node-start node))
                         warnings))))))
     ast)
    (reverse warnings)))

(define require-cl-checker
  (checker 'require-cl
           "A `require` of the deprecated `cl` library instead of `cl-lib`"
           '(elisp)
           require-cl-warnings
           #:severity 'warning
           #:example '((input . "(require 'cl)")
                       (fix . "no automatic fix; `cl-lib` renames every symbol the file uses"))))

;;; ===== save-excursion-set-buffer =====
;;;
;;; `save-excursion` saves point for the buffer that was current when it
;;; started.  A `set-buffer` inside it changes which buffer `point' means, so
;;; what the end of the form restores is the point of the buffer the body left
;;; behind.  The byte compiler warns about exactly this shape, and
;;; `with-current-buffer` says which buffer the body is about.

(define (calls-somewhere? nodes name)
  "Return the first call to @var{name} among @var{nodes}, or @code{#f}."
  (let ((found #f))
    (for-each-node
     (lambda (node)
       (when (and (not found) (list-headed-by? node name)) (set! found node)))
     nodes)
    found))

(define (save-excursion-set-buffer-warnings ast source dialect)
  (let ((warnings '()))
    (for-each-form
     (lambda (node)
       (when (list-headed-by? node 'save-excursion)
         (let ((switch (calls-somewhere? (form-arguments node) 'set-buffer)))
           (when switch
             (set! warnings
                   (cons (make-lint-warning
                          'save-excursion-set-buffer 'warning
                          "`save-excursion` saves point for one buffer; `with-current-buffer` says which buffer this body is about"
                          (node-start switch))
                         warnings))))))
     ast)
    (reverse warnings)))

(define save-excursion-set-buffer-checker
  (checker 'save-excursion-set-buffer
           "A `set-buffer` inside `save-excursion`, where `with-current-buffer` belongs"
           '(elisp)
           save-excursion-set-buffer-warnings
           #:severity 'warning
           #:example '((input . "(save-excursion (set-buffer buffer) (goto-char (point-min))))")
                       (fix . "(with-current-buffer buffer (save-excursion (goto-char (point-min))))"))))

;;; ===== interactive-without-arguments =====
;;;
;;; A command whose argument list has required parameters has to be told what
;;; they are, and a bare `(interactive)' tells it nothing: Emacs calls the
;;; function with no arguments and gets `wrong-number-of-arguments'.  The spec
;;; either supplies them -- `"p"', `(list ...)' -- or the function should not
;;; be interactive.

(define (interactive-without-arguments-warnings ast source dialect)
  (let ((warnings '()))
    (for-each-form
     (lambda (node)
       (when (and (node-list? node) (memq (node-head-name node) '(defun cl-defun)))
         (let* ((formals (formal-elements node))
                (required (and formals (required-positional-formals formals)))
                (interactive (find (lambda (element)
                                     (list-headed-by? element 'interactive))
                                   (body-elements node 3))))
           (when (and interactive required (> required 0)
                   (= 0 (argument-count interactive)))
             (set! warnings
                   (cons (make-lint-warning
                          'interactive-without-arguments 'warning
                          (format #f "this command takes ~a argument~a but `(interactive)` supplies none, so calling it interactively fails"
                                  required (if (= required 1) "" "s"))
                          (node-start interactive))
                         warnings))))))
     ast)
    (reverse warnings)))

(define interactive-without-arguments-checker
  (checker 'interactive-without-arguments
           "A command with required parameters whose `interactive` form supplies none"
           '(elisp)
           interactive-without-arguments-warnings
           #:severity 'warning
           #:example '((input . "(defun my-command (arg)\n  \"Do ARG.\"\n  (interactive)\n  (message \"%s\" arg))")
                       (fix . "(defun my-command (arg)\n  \"Do ARG.\"\n  (interactive \"p\")\n  (message \"%s\" arg))"))))

;;; ===== the file's descriptor =====
;;;
;;; package.el reads a package's descriptor out of the comment block that opens
;;; the file: `;;; foo.el --- Summary' names the package and its summary, the
;;; `;; Key: value' lines carry the rest, and the first form ends the block.
;;; package-lint asks nine questions about that block, and so do the nine rules
;;; below.  They are answered from the text because a descriptor is comments,
;;; and a walk of the tree would never see one.

(define (first-non-blank text)
  "Return the index of the first character of TEXT that is not blank, or @code{#f}."
  (let loop ((i 0))
    (cond
      [(>= i (string-length text)) #f]
      [(memv (string-ref text i) '(#\space #\tab #\return)) (loop (+ i 1))]
      [else i])))

(define (blank-or-comment? text)
  "Return @code{#t} when TEXT says nothing, or says it in a comment."
  (let ((at (first-non-blank text)))
    (or (not at) (char=? (string-ref text at) #\;))))

(define (comment-body text)
  "Return what a comment line says, with its indentation and semicolons off."
  (let loop ((i 0))
    (cond
      [(>= i (string-length text)) ""]
      [(memv (string-ref text i) '(#\space #\tab #\; #\return)) (loop (+ i 1))]
      [else (substring text i)])))

(define (section-heading? text)
  "Return @code{#t} when TEXT opens a new section, as `;;; Code:' does."
  (let ((at (first-non-blank text)))
    (and at
      (<= (+ at 2) (- (string-length text) 1))
      (char=? (string-ref text at) #\;)
      (char=? (string-ref text (+ at 1)) #\;)
      (char=? (string-ref text (+ at 2)) #\;))))

(define (header-spans source)
  "Return the spans of the lines that make up the file's header.

A header is the run of blank and comment lines that opens a file: the first
line that is neither ends it, which is the rule package.el applies when it
reads a descriptor."
  (let loop ((spans (line-spans source)) (out '()))
    (if (or (null? spans)
          (not (blank-or-comment?
                (substring source (car (car spans)) (cdr (car spans))))))
      (reverse out)
      (loop (cdr spans) (cons (car spans) out)))))

(define (blank-character? c)
  "Return @code{#t} when C is blank: a space, a tab or a carriage return."
  (memv c '(#\space #\tab #\return)))

(define (first-of text predicate start)
  "Return the index of the first character of TEXT after START that PREDICATE accepts."
  (let loop ((i start))
    (cond
      [(>= i (string-length text)) #f]
      [(predicate (string-ref text i)) i]
      [else (loop (+ i 1))])))

(define (same-name? a b)
  "Return @code{#t} when two header names are the same word, whatever their case."
  (string=? (string-downcase a) (string-downcase b)))

(define (header-name? text)
  "Return @code{#t} when TEXT is a header's name: letters, digits and dashes."
  (and (not (string-null? text))
    (every (lambda (c)
             (or (char-alphabetic? c) (char-numeric? c) (char=? c #\-)))
           (string->list text))))

(define (header-field-of text)
  "Return @code{(name value offset)} when TEXT is a `;; Key: value' line.

A header is read by its colon rather than by a pattern: the name is the word
before it and the value is what follows, and a line that is not shaped that
way is not a header."
  (let* ((body (comment-body text))
         ;; the semicolons and indentation the body was read without, so that
         ;; the offset it answers is an offset into the line
         (shift (- (string-length text) (string-length body)))
         (colon (string-index body #\:)))
    (and colon
      (let ((name (string-trim-right (substring body 0 colon))))
        (and (header-name? name)
          (let ((at (or (first-of body (lambda (c) (not (blank-character? c)))
                                  (+ colon 1))
                      (string-length body))))
            (list name (string-trim-both (substring body (+ colon 1)))
                  (+ shift at))))))))

(define* (header-field source name)
  "Return @code{(offset . value)} of the header line named NAME, or @code{#f}.

The name is compared without case, which is how package.el compares it: a
header spelled `Package-Requires' or `package-requires' is one header."
  (let loop ((spans (header-spans source)))
    (if (null? spans)
      #f
      (let* ((span (car spans))
             (text (substring source (car span) (cdr span)))
             (field (header-field-of text)))
        (if (and field (same-name? (car field) name))
          (cons (+ (car span) (caddr field)) (cadr field))
          (loop (cdr spans)))))))

(define (summary-without-cookie text)
  "Return TEXT with a trailing `-*- ... -*-' declaration taken off.

The declaration is the file's list of local variables, not part of the summary
a package menu shows, and package.el cuts it off before it reads the summary."
  (let ((cookie (string-find text "-*-")))
    (if cookie (string-trim-right (substring text 0 cookie)) text)))

(define (package-line source)
  "Return @code{(line-start summary-offset name summary)}, or @code{#f}.

The line is `;;; foo.el --- Summary', and the name is the file's base name
without its `.el' -- the package's name, which is what `provide' has to repeat
and what a package menu lists."
  (let loop ((spans (header-spans source)))
    (if (null? spans)
      #f
      (let* ((span (car spans))
             (text (substring source (car span) (cdr span)))
             (separator (and (blank-or-comment? text) (string-find text "---"))))
        (if separator
          (let* ((name (string-trim-both
                        (comment-body (substring text 0 separator))))
                 (at (or (first-of text (lambda (c) (not (blank-character? c)))
                                   (+ separator 3))
                       (string-length text))))
            (if (and (not (string-null? name)) (string-suffix? ".el" name))
              (list (car span)
                    (+ (car span) at)
                    (drop-chars-right name 3)
                    (summary-without-cookie
                     (string-trim-both (substring text at))))
              (loop (cdr spans))))
          (loop (cdr spans)))))))

(define (version-number? text)
  "Return @code{#t} when TEXT is a version number, as `1', `24.3' or `2024.1.2'."
  (let loop ((chars (string->list text)) (digits 0) (after-dot? #t))
    (cond
      [(null? chars) (and (> digits 0) (not after-dot?))]
      [(char-numeric? (car chars)) (loop (cdr chars) (+ digits 1) #f)]
      [(and (char=? (car chars) #\.) (not after-dot?)) (loop (cdr chars) digits #t)]
      [else #f])))

;;; ===== commentary-missing =====

(define (commentary-heading? text)
  "Return @code{#t} when TEXT is the `;;; Commentary:' heading."
  (string=? (string-downcase (string-trim-right (comment-body text))) "commentary:"))

(define (commentary-empty? source spans)
  "Return @code{#t} when the lines in SPANS, after a heading, say nothing."
  (let loop ((rest spans))
    (cond
      [(null? rest) #t]
      [(section-heading? (substring source (car (car rest)) (cdr (car rest)))) #t]
      [(not (string-null?
             (comment-body (substring source (car (car rest)) (cdr (car rest))))))
       #f]
      [else (loop (cdr rest))])))

(define (commentary-missing-warnings ast source dialect)
  (let loop ((spans (header-spans source)))
    (cond
      [(null? spans)
       (list (make-lint-warning
              'commentary-missing 'error
              "the file has no `;;; Commentary:' section, which is the description package.el shows a reader"
              (location-at-index source 0)))]
      [(commentary-heading?
        (substring source (car (car spans)) (cdr (car spans))))
       (if (commentary-empty? source (cdr spans))
         (list (make-lint-warning
                'commentary-missing 'error
                "the `;;; Commentary:' section says nothing, so there is nothing to show"
                (location-at-index source (car (car spans)))))
         '())]
      [else (loop (cdr spans))])))

(define commentary-missing-checker
  (checker 'commentary-missing
           "A package file with no `;;; Commentary:` section, or one that says nothing"
           '(elisp)
           commentary-missing-warnings
           #:severity 'error
           #:example '((input . ";;; foo.el --- Summary\n\n;;; Code:\n\n(provide 'foo)\n")
                       (fix . "no automatic fix; say what the package is for under `;;; Commentary:'"))))

;;; ===== package-summary =====

(define (redundant-emacs? text)
  "Return @code{#t} when TEXT says Emacs without saying Emacs Lisp.

The search goes on by taking a substring rather than by passing a start
position: `string-contains` takes two arguments in every Scheme these rules
run under, and a rule that only answers in one of them is a rule half the
project does not have."
  (let ((lower (string-downcase text)))
    (let loop ((start 0))
      (let ((at (string-find (substring lower start) "emacs")))
        (cond
          [(not at) #f]
          [else
            (let* ((after (+ start at 5))
                   (rest (string-trim (substring lower after))))
              (if (string-prefix? "lisp" rest) (loop after) #t))])))))

(define (summary-findings source offset summary)
  "Return the findings the summary at OFFSET earns."
  (let ((where (location-at-index source offset))
        (findings '()))
    (define (report message)
      (set! findings
            (cons (make-lint-warning 'package-summary 'warning message where)
                  findings)))
    (let ((text (string-trim-both summary)))
      (if (string-null? text)
        (set! findings
              (cons (make-lint-warning
                     'package-summary 'error
                     "the summary after `---` is empty, and a package menu shows that column"
                     where)
                    findings))
        (begin
          (unless (or (char-upper-case? (string-ref text 0))
                    (char-numeric? (string-ref text 0)))
            (report "the summary starts in lower case; it is shown as the package's title"))
          (when (> (string-length text) 60)
            (report (format #f "the summary is ~a columns long, and the list of packages gives it 60"
                            (string-length text))))
          (when (char=? (string-ref text (- (string-length text) 1)) #\.)
            (report "the summary ends with a full stop, which the column it is shown in does not need"))
          (when (redundant-emacs? text)
            (report "the summary says Emacs; every package in an Emacs archive is an Emacs package")))))
    (reverse findings)))

(define (package-summary-warnings ast source dialect)
  (let ((line (package-line source)))
    (if (not line)
      (list (make-lint-warning
             'package-summary 'error
             "the file has no `;;; NAME.el --- SUMMARY` line, which is where package.el reads the name and the summary"
             (location-at-index source 0)))
      (summary-findings source (cadr line) (cadddr line)))))

(define package-summary-checker
  (checker 'package-summary
           "A package summary line that is missing, empty, long, lower case, full-stopped or redundant"
           '(elisp)
           package-summary-warnings
           #:severity 'warning
           #:example '((input . ";;; foo.el --- formats a buffer.\n\n(provide 'foo)\n")
                       (fix . ";;; foo.el --- Format a buffer\n\n(provide 'foo)\n"))))

;;; ===== package-url =====

(define (url? text)
  "Return @code{#t} when TEXT is one http or https address."
  (let ((scheme (cond [(string-prefix? "https://" text) "https://"]
                      [(string-prefix? "http://" text) "http://"]
                      [else #f])))
    (and scheme
      (> (string-length text) (string-length scheme))
      (not (string-index text (lambda (c) (memv c '(#\space #\tab))))))))

(define (package-url-warnings ast source dialect)
  (let ((field (or (header-field source "URL")
                 (header-field source "Homepage"))))
    (cond
      [(not field)
       (list (make-lint-warning
              'package-url 'error
              "the package has no `;; URL:` or `;; Homepage:` header, so the list of packages has nowhere to send a reader"
              (location-at-index source 0)))]
      [(url? (cdr field)) '()]
      [else
        (list (make-lint-warning
               'package-url 'error
               "the header is not one http or https address, which is what a reader can open"
               (location-at-index source (car field))))])))

(define package-url-checker
  (checker 'package-url
           "A package with no `URL:` header, or one that is not a single http or https URL"
           '(elisp)
           package-url-warnings
           #:severity 'error
           #:example '((input . ";;; foo.el --- Summary\n;; URL: example.org/foo\n")
                       (fix . ";;; foo.el --- Summary\n;; URL: https://example.org/foo\n"))))

;;; ===== package-version =====

(define (package-version-warnings ast source dialect)
  (let ((field (or (header-field source "Version")
                 (header-field source "Package-Version"))))
    (cond
      [(not field)
       (list (make-lint-warning
              'package-version 'warning
              "the file has no `;; Version:` header; MELPA writes one, and the other archives read the one in the file"
              (location-at-index source 0)))]
      [(version-number? (cdr field)) '()]
      [else
        (list (make-lint-warning
               'package-version 'warning
               (format #f "`~a` is not a version number, so nothing can tell whether this is newer than what it replaces"
                       (cdr field))
               (location-at-index source (car field))))])))

(define package-version-checker
  (checker 'package-version
           "A package with no `Version:` header, or one whose value is not a version number"
           '(elisp)
           package-version-warnings
           #:severity 'warning
           #:example '((input . ";;; foo.el --- Summary\n;; Version: latest\n")
                       (fix . ";;; foo.el --- Summary\n;; Version: 1.0\n"))))

;;; ===== package-keywords =====

;; `finder-known-keywords', from finder.el: the categories package.el files a
;; package under, and the only ones `M-x finder-list-keywords' can list it in.
(define finder-keywords
  '(abbrev bib c calendar comm convenience data docs emulations extensions
           faces files frames games hardware help hypermedia i18n internal languages
           lisp local maint mail matching mouse multimedia news outlines processes
           terminals tex tools unix vc wp))

(define (words-of text)
  "Return the words of TEXT, split on whitespace and on the commas between them."
  (let ((separator? (lambda (c)
                      (or (blank-character? c) (char=? c #\,) (char=? c #\;)))))
    (let loop ((at 0) (out '()))
      (let* ((rest (substring text at))
             (separator (string-index rest separator?)))
        (cond
          [(string-null? rest) (reverse out)]
          [(not separator) (reverse (cons rest out))]
          [(zero? separator) (loop (+ at 1) out)]
          [else
            (loop (+ at separator)
                  (cons (substring rest 0 separator) out))])))))

(define (keyword-words value)
  "Return the keywords a `;; Keywords:' header lists, as symbols."
  (map string->symbol (words-of value)))

(define (package-keywords-warnings ast source dialect)
  (let ((field (header-field source "Keywords")))
    (cond
      [(not field)
       (list (make-lint-warning
              'package-keywords 'warning
              "the file has no `;; Keywords:` header, so `finder` has no category to put the package in"
              (location-at-index source 0)))]
      [(any (lambda (word) (memq word finder-keywords)) (keyword-words (cdr field))) '()]
      [else
        (list (make-lint-warning
               'package-keywords 'warning
               "none of these is a keyword `finder-known-keywords` knows, so the package is filed under nothing"
               (location-at-index source (car field))))])))

(define package-keywords-checker
  (checker 'package-keywords
           "A package with no `Keywords:` header, or none that `finder-known-keywords` knows"
           '(elisp)
           package-keywords-warnings
           #:severity 'warning
           #:example '((input . ";;; foo.el --- Summary\n;; Keywords: formatting\n")
                       (fix . ";;; foo.el --- Summary\n;; Keywords: convenience, tools\n"))))

;;; ===== package-requires =====

(define (require-entry-ok? node)
  "Return @code{#t} when NODE is `(name \"version\")' or `(name)'."
  (and (node-list? node)
    (let ((elements (node-elements node)))
      (and (pair? elements)
        (<= (length elements) 2)
        (let ((name (car elements))
              (version (and (pair? (cdr elements)) (cadr elements))))
          (and (node-atom? name)
            (eq? (node-atom-type name) 'symbol)
            (or (not version)
              (and (node-string? version)
                (version-number? (string-value version))))))))))

(define (requires-complaint text)
  "Return a sentence about what is wrong with a `Package-Requires` value, or @code{#f}.

The value is read as Lisp rather than matched as text, because that is how
package.el reads it: a header it cannot read is a package whose dependencies
are silently none, and installation succeeds right up to the `require' that
fails."
  (call-with-values
    (lambda () (read-source #:source text #:dialect 'elisp))
    (lambda (ast errors)
      (let ((data (filter node-data? ast)))
        (cond
          [(pair? errors) "the header is not Lisp that reads"]
          [(not (= 1 (length data))) "the header is more than one expression"]
          [(not (node-list? (car data))) "the header is not a list of dependencies"]
          [(every require-entry-ok? (node-elements (car data))) #f]
          [else "each dependency is written `(name \"version\")'"])))))

(define (package-requires-warnings ast source dialect)
  (let ((field (header-field source "Package-Requires")))
    (if (not field)
      '()
      (let ((complaint (requires-complaint (cdr field))))
        (if (not complaint)
          '()
          (list (make-lint-warning
                 'package-requires 'error
                 (format #f "`Package-Requires` cannot be read: ~a" complaint)
                 (location-at-index source (car field)))))))))

(define package-requires-checker
  (checker 'package-requires
           "A `Package-Requires:` header that package.el cannot read as a list of dependencies"
           '(elisp)
           package-requires-warnings
           #:severity 'error
           #:example '((input . ";;; foo.el --- Summary\n;; Package-Requires: (emacs \"24.3\")\n")
                       (fix . ";;; foo.el --- Summary\n;; Package-Requires: ((emacs \"24.3\"))\n"))))

;;; ===== provide-mismatch =====

(define (quoted-symbol node)
  "Return the symbol NODE names, through a quote if it carries one."
  (cond
    [(node-prefix? node)
     (let ((child (node-child node)))
       (and child (node-atom? child) (string->symbol (node-value child))))]
    [(node-atom? node) (atom-symbol node)]
    [else #f]))

(define (package-name-of source)
  "Return the package name the summary line gives, or @code{#f}."
  (let ((line (package-line source)))
    (and line (caddr line))))

(define (reported-feature node)
  "Return the feature a `provide` or `provide-theme` form names, or @code{#f}."
  (let ((argument (and (pair? (form-arguments node)) (car (form-arguments node)))))
    (and argument (quoted-symbol argument))))

(define (provide-mismatch-warnings ast source dialect)
  (let* ((name (package-name-of source))
         (theme? (and name (string-suffix? "-theme" name)))
         (expected (and name (if theme? (drop-chars-right name 6) name)))
         (warnings '()))
    (if (not expected)
      '()
      (begin
        (for-each-form
         (lambda (node)
           (let ((head (and (node-list? node) (node-head-name node))))
             (when (and (eq? head (if theme? 'provide-theme 'provide))
                     (argument-count node))
               (let ((feature (reported-feature node)))
                 (when (and feature
                         (not (string=? (symbol->string feature) expected)))
                   (set! warnings
                         (cons (make-lint-warning
                                'provide-mismatch 'error
                                (format #f "the file provides `~a`, and its name says `~a`; `(require '~a)` is what a reader will type"
                                        feature expected expected)
                                (node-start node))
                               warnings)))))))
         ast)
        (reverse warnings)))))

(define provide-mismatch-checker
  (checker 'provide-mismatch
           "A `provide` whose feature is not the name the file's summary line gives"
           '(elisp)
           provide-mismatch-warnings
           #:severity 'error
           #:example '((input . ";;; foo.el --- Summary\n\n(provide 'bar)\n")
                       (fix . ";;; foo.el --- Summary\n\n(provide 'foo)\n"))))

;;; ===== package-name-emacs =====

(define (package-name-emacs-warnings ast source dialect)
  (let ((line (package-line source)))
    (if (and line (string-find (string-downcase (caddr line)) "emacs"))
      (list (make-lint-warning
             'package-name-emacs 'warning
             "the package's name says Emacs, and every package in an Emacs archive is one; the `emacs` keyword says it once"
             (location-at-index source (car line))))
      '())))

(define package-name-emacs-checker
  (checker 'package-name-emacs
           "A package whose name contains `emacs`"
           '(elisp)
           package-name-emacs-warnings
           #:severity 'warning
           #:example '((input . ";;; emacs-foo.el --- Summary\n\n(provide 'emacs-foo)\n")
                       (fix . ";;; foo.el --- Summary\n\n(provide 'foo)\n"))))

;;; ===== lexical-binding-first-line =====

(define (lexical-binding-first-line-warnings ast source dialect)
  (let loop ((spans (line-spans source)) (number 1))
    (if (null? spans)
      '()
      (let ((text (substring source (car (car spans)) (cdr (car spans)))))
        (if (and (> number 1)
              (blank-or-comment? text)
              (string-find text "lexical-binding:"))
          (list (make-lint-warning
                 'lexical-binding-first-line 'error
                 "`lexical-binding` is declared below the first line, where Emacs applies it only after the file has been read, if at all"
                 (location-at-index
                  source
                  (+ (car (car spans)) (string-find text "lexical-binding:")))))
          (loop (cdr spans) (+ number 1)))))))

(define lexical-binding-first-line-checker
  (checker 'lexical-binding-first-line
           "A `lexical-binding` declaration that is not on the file's first line"
           '(elisp)
           lexical-binding-first-line-warnings
           #:severity 'error
           #:example '((input . ";;; foo.el --- Summary\n;; -*- lexical-binding: t; -*-\n")
                       (fix . ";;; foo.el --- Summary  -*- lexical-binding: t; -*-\n"))))

;;; ===== reserved-keybindings =====
;;;
;;; The Emacs Lisp manual reserves part of the key space: `C-c' and a letter
;;; belongs to the user, `C-h' and `C-g' are how a user asks and stops, `ESC'
;;; alone is Emacs's, and F5 to F9 are spoken for as well.  A package that binds
;;; one of them takes a key its reader was promised.

(define reserved-function-keys '("f5" "f6" "f7" "f8" "f9"))

(define (key-sequence node)
  "Return the key sequence NODE names, or @code{#f}.

A sequence is a string -- `\"C-c a\"' -- or a `kbd' form around one, which is
the same string with the angle-bracket names understood."
  (cond
    [(and node (node-string? node)) (string-value node)]
    [(and (list-headed-by? node 'kbd) (pair? (form-arguments node)))
     (key-sequence (car (form-arguments node)))]
    [else #f]))

(define (sequence-parts sequence)
  "Return the events of SEQUENCE, one word each, angle brackets taken off."
  (map (lambda (part)
         (if (and (string-prefix? "<" part) (string-suffix? ">" part))
           (substring part 1 (- (string-length part) 1))
           part))
       (words-of sequence)))

(define (reserved-reason sequence)
  "Return why SEQUENCE is a key a package may not take, or @code{#f}."
  (let* ((parts (sequence-parts sequence))
         (last (and (pair? parts) (car (reverse parts))))
         (before-last (and (pair? parts) (> (length parts) 1)
                        (list-ref parts (- (length parts) 2)))))
    (cond
      [(not last) #f]
      [(any (lambda (part) (member part reserved-function-keys)) parts)
       "F5 to F9 are reserved by the manual for the user's own use"]
      [(and (> (length parts) 1) (same-name? last "C-g"))
       "a sequence ending in `C-g` is how a user stops one"]
      [(same-name? last "C-h")
       "`C-h` is how a user asks for help"]
      [(and (same-name? last "ESC") (not (and before-last (same-name? before-last "ESC"))))
       "`ESC` alone is Emacs's"]
      [(and (same-name? (car parts) "C-c")
         (> (length parts) 1)
         (let ((letter (cadr parts)))
           (and (= 1 (string-length letter))
             (char-alphabetic? (string-ref letter 0)))))
       "`C-c` and a letter belongs to the user, who is owed it by the manual"]
      [else #f])))

(define (binding-key-argument node)
  "Return the argument of NODE that names the key sequence, or @code{#f}."
  (let ((arguments (form-arguments node)))
    (cond
      [(eq? (node-head-name node) 'define-key)
       (and (> (length arguments) 1) (cadr arguments))]
      [(memq (node-head-name node) '(global-set-key local-set-key))
       (and (pair? arguments) (car arguments))]
      [else #f])))

(define (reserved-keybindings-warnings ast source dialect)
  (let ((warnings '()))
    (for-each-form
     (lambda (node)
       (when (and (node-list? node)
               (memq (node-head-name node)
                     '(define-key global-set-key local-set-key)))
         (let* ((sequence (key-sequence (binding-key-argument node)))
                (reason (and sequence (reserved-reason sequence))))
           (when reason
             (set! warnings
                   (cons (make-lint-warning
                          'reserved-keybindings 'error
                          (format #f "`~a` is a key a package may not take: ~a" sequence reason)
                          (node-start node))
                         warnings))))))
     ast)
    (reverse warnings)))

(define reserved-keybindings-checker
  (checker 'reserved-keybindings
           "A key binding on a sequence the Emacs Lisp manual reserves"
           '(elisp)
           reserved-keybindings-warnings
           #:severity 'error
           #:example '((input . "(define-key map (kbd \"C-c a\") #'foo)\n")
                       (fix . "(define-key map (kbd \"C-c f a\") #'foo)\n"))))

;;; ===== eval-after-load =====
;;;
;;; `eval-after-load` is how a user's init file arranges work for a library it
;;; has not loaded yet.  A package that ships one either wants a hook on the
;;; library's own hook or wants the work done when its file is loaded anyway,
;;; which is why package-lint warns: the form is the shape of a configuration
;;; file that ended up in a package.

(define (eval-after-load-warnings ast source dialect)
  (let ((warnings '()))
    (for-each-form
     (lambda (node)
       (let ((head (and (node-list? node) (node-head-name node))))
         (when (memq head '(eval-after-load with-eval-after-load))
           (set! warnings
                 (cons (make-lint-warning
                        'eval-after-load 'warning
                        (format #f "`~a` belongs in a user's configuration; a package wants a hook or its own load" head)
                        (node-start node))
                       warnings)))))
     ast)
    (reverse warnings)))

(define eval-after-load-checker
  (checker 'eval-after-load
           "An `eval-after-load` in a package, where a hook or the library's own hook belongs"
           '(elisp)
           eval-after-load-warnings
           #:severity 'warning
           #:example '((input . "(eval-after-load 'foo '(setq foo-enabled t))\n")
                       (fix . "no automatic fix; `add-hook` on the library's hook, or let the file that loads it do the work"))))

;;; ===== literal-emacs-path =====
;;;
;;; A package that writes `~/.emacs.d/foo` into its code has decided where the
;;; reader's configuration lives, and it is wrong on every machine that moved
;;; it and on the Emacs that reads `XDG_CONFIG_HOME`.  `user-emacs-directory`
;;; and `locate-user-emacs-file` are the two answers the manual gives.

(define (docstring-ranges ast)
  "Return the ranges of the strings that are docstrings rather than data."
  (let ((ranges '()))
    (for-each-form
     (lambda (node)
       (let ((doc (docstring-node node)))
         (when doc
           (set! ranges (cons (cons (node-index doc) (node-end-index doc)) ranges)))))
     ast)
    ranges))

(define (literal-emacs-path-warnings ast source dialect)
  (let ((docstrings (docstring-ranges ast))
        (warnings '()))
    (for-each
     (lambda (span)
       (let* ((start (car span))
              (text (substring source start (cdr span)))
              (at (string-find text ".emacs.d")))
         (when (and at
                 (not (blank-or-comment? text))
                 ;; a path a comment mentions is a comment, and a docstring
                 ;; is documentation rather than a path the code uses
                 (let ((comment (string-index text #\;)))
                   (or (not comment) (< at comment)))
                 (not (index-in-ranges? (+ start at) docstrings)))
           (set! warnings
                 (cons (make-lint-warning
                        'literal-emacs-path 'warning
                        "the file names `.emacs.d` itself; `user-emacs-directory` and `locate-user-emacs-file` say where the reader put it"
                        (location-at-index source start))
                       warnings)))))
     (line-spans source))
    (reverse warnings)))

(define literal-emacs-path-checker
  (checker 'literal-emacs-path
           "A literal `.emacs.d` path in code, where `user-emacs-directory` belongs"
           '(elisp)
           literal-emacs-path-warnings
           #:severity 'warning
           #:example '((input . "(setq foo-file \"~/.emacs.d/foo\")\n")
                       (fix . "(setq foo-file (locate-user-emacs-file \"foo\"))\n"))))

;;; ===== autoload-private =====
;;;
;;; An autoload cookie makes a definition part of a package's public surface,
;;; and the `--` in a name is this community's way of saying the opposite.  A
;;; cookie above such a definition publishes what the name says is not
;;; published.

(define autoload-cookie ";;;###autoload")

(define (line-start-of source index)
  "Return the offset at which the line holding INDEX starts."
  (let loop ((i index))
    (if (or (<= i 0) (char=? (string-ref source (- i 1)) #\newline))
      i
      (loop (- i 1)))))

(define (previous-line source index)
  "Return the text of the line before the one INDEX is in, or @code{#f}.

The previous line ends at the newline that starts this one, and begins after
the newline before that -- which is what makes a blank line between them an
empty string rather than its neighbour's text."
  (let ((start (line-start-of source index)))
    (and (> start 0)
      (let ((end (- start 1)))
        (let loop ((i end))
          (if (or (<= i 0) (char=? (string-ref source (- i 1)) #\newline))
            (substring source i end)
            (loop (- i 1))))))))

(define (private-definition node)
  "Return the name of NODE's definition when that name is private, else @code{#f}."
  (let ((head (and (node-list? node) (node-head-name node))))
    (and (memq head '(defun defmacro defsubst defvar defcustom defalias
                            define-minor-mode define-globalized-minor-mode
                            define-derived-mode))
      (let ((name (and (pair? (form-arguments node))
                    (quoted-symbol (car (form-arguments node))))))
        (and name
          (string-find (symbol->string name) "--")
          name)))))

(define (autoload-private-warnings ast source dialect)
  (let ((warnings '()))
    (for-each-form
     (lambda (node)
       (let ((name (private-definition node)))
         (when name
           (let* ((before (previous-line source (node-index node)))
                  (at (and before (first-non-blank before)))
                  (trimmed (and at (substring before at))))
             (when (and trimmed
                     (string-prefix? autoload-cookie trimmed))
               (set! warnings
                     (cons (make-lint-warning
                            'autoload-private 'warning
                            (format #f "`~a` is private by its name, and the autoload cookie above it publishes it" name)
                            (node-start node))
                           warnings)))))))
     ast)
    (reverse warnings)))

(define autoload-private-checker
  (checker 'autoload-private
           "An autoload cookie above a definition whose name says it is private"
           '(elisp)
           autoload-private-warnings
           #:severity 'warning
           #:example '((input . ";;;###autoload\n(defun foo--helper () nil)\n")
                       (fix . "no automatic fix; drop the cookie, or name the function for calling"))))

;;; ===== The list =====

(define elisp-checkers
  (list docstring-missing-checker
        docstring-first-line-checker
        docstring-indent-checker
        lexical-binding-missing-checker
        interactive-without-docstring-checker
        checkdoc-style-verb-checker
        provide-missing-checker
        declare-indent-checker
        docstring-arguments-checker
        docstring-before-interactive-checker
        require-cl-checker
        save-excursion-set-buffer-checker
        interactive-without-arguments-checker
        commentary-missing-checker
        package-summary-checker
        package-url-checker
        package-version-checker
        package-keywords-checker
        package-requires-checker
        provide-mismatch-checker
        package-name-emacs-checker
        lexical-binding-first-line-checker
        reserved-keybindings-checker
        eval-after-load-checker
        literal-emacs-path-checker
        autoload-private-checker))
