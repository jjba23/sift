;; sift --- command line interface
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; The command line is parsed with SRFI-37 `args-fold', which is what makes
;; abbreviated long options and a `--' that stops parsing work the way a
;; Unix user expects, without the bookkeeping `getopt-long' needs for
;; optional arguments.
;;
;; Two promises are kept here and nowhere else:
;;
;;   * nothing is written to disk unless `--write' asks for it, and
;;   * the exit status is 0 for clean, 1 for findings or formatting
;;     differences, and 2 for a usage error, an unreadable file or a file
;;     that cannot be parsed at all.
;;
;; The status is the same whether the run is a person typing or a Makefile
;; calling, which is what makes sift usable in CI and in an editor's
;; format-on-save hook without special cases.

;;; Code:

(define-module (sift cli)
  #:declarative? #t
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:use-module (srfi srfi-37)
  #:use-module (rnrs bytevectors)
  #:use-module (ice-9 format)
  #:use-module (ice-9 rdelim)
  #:use-module (ice-9 ftw)
  #:use-module (ice-9 match)
  #:use-module (ice-9 textual-ports)
  #:use-module (sift records)
  #:use-module (sift reader)
  #:use-module (sift pool)
  #:use-module (sift format)
  #:use-module (sift lint)
  #:use-module (sift lsp)
  #:use-module (sift stdlib)
  #:use-module (sift sources)
  #:use-module (sift compiler)
  #:use-module (sift render)
  #:use-module (sift config)
  #:use-module (sift files)
  #:use-module (sift watch)
  ;; `sift-version' lives in (sift records); re-exporting it is how the
  ;; executable and the library agree about which version this is
  #:re-export (sift-version)
  #:export (sift-main
            usage-text
            parse-options
            build-overrides
            expand-operands))

(define usage-text
  "Usage:
  sift format [OPTIONS] [FILE...]
  sift lint [OPTIONS] [FILE...]
  sift check [OPTIONS] [FILE...]
  sift fix [OPTIONS] [FILE...]        # lint --fix
  sift ci [OPTIONS] [FILE-OR-DIR...]  # format check + lint; exits 1 if either fails
  sift install-hooks [--force]        # a pre-commit hook that runs `sift ci`
  sift doctor                         # what ran, what it read, what it decided
  sift lsp                            # a language server on stdin and stdout
  sift list-checkers [--dialect DIALECT]
  sift indent-rules [--dialect DIALECT] [--emacs]
  sift explain CHECKER-NAME
  sift config show|explain|trust ...
  sift version

Options common to the commands: --dialect, --brackets, --blank-lines,
--line-length, --style, --severity, --format, --color/--no-color,
--file-filter/-p, --verbose, --config, --watch.

`--compiler' asks the dialect's own compiler what it makes of a file, and adds
what it says to the findings.  It is off by default: the rules answer without
running another program, and a compiler that is not installed is a deployment
fact rather than a finding.

`--watch' re-runs format, lint, check, fix or ci whenever the files the run
read change, until the process is interrupted.

Run `sift COMMAND --help' for the options of a command.
")

;;; ===== Usage errors =====

(define (usage-error template . args)
  (throw 'sift-usage-error (apply format #f template args)))

;;; ===== Option parsing =====

(define option-specification
  (list
   (option '(#\w "write") #f #f
           (lambda (opt name arg state) (acons 'write #t state)))
   (option '("sort" "alphabetical-sort") #f #f
           (lambda (opt name arg state) (acons 'sort #t state)))
   (option '(#\c "check") #f #f
           (lambda (opt name arg state) (acons 'check #t state)))
   (option '("stdin") #f #f
           (lambda (opt name arg state) (acons 'stdin #t state)))
   (option '("watch") #f #f
           (lambda (opt name arg state) (acons 'watch #t state)))
   (option '("stdout") #f #f
           (lambda (opt name arg state) (acons 'stdout #t state)))
   (option '("fix") #f #f
           (lambda (opt name arg state) (acons 'fix #t state)))
   (option '("diff") #f #f
           (lambda (opt name arg state) (acons 'diff #t state)))
   (option '("label") #t #f
           (lambda (opt name arg state) (acons 'label arg state)))
   (option '("emacs") #f #f
           (lambda (opt name arg state) (acons 'emacs #t state)))
   (option '("brackets") #t #f
           (lambda (opt name arg state) (acons 'brackets arg state)))
   (option '("blank-lines") #t #f
           (lambda (opt name arg state) (acons 'blank-lines arg state)))
   (option '("indent-char") #t #f
           (lambda (opt name arg state) (acons 'indent-char arg state)))
   (option '(#\V "version") #f #f
           (lambda (opt name arg state) (acons 'version #t state)))
   (option '("comment-align") #f #f
           (lambda (opt name arg state) (acons 'comment-align #t state)))
   (option '("no-color") #f #f
           (lambda (opt name arg state) (acons 'color 'never state)))
   (option '("force") #f #f
           (lambda (opt name arg state) (acons 'force #t state)))
   (option '("trust-config") #f #f
           (lambda (opt name arg state) (acons 'trust-config #t state)))
   (option '(#\q "quiet") #f #f
           (lambda (opt name arg state) (acons 'quiet #t state)))
   (option '(#\v "verbose") #f #f
           (lambda (opt name arg state) (acons 'verbose #t state)))
   (option '("help") #f #f
           (lambda (opt name arg state) (acons 'help #t state)))
   (option '("dialect") #t #f
           (lambda (opt name arg state) (acons 'dialect arg state)))
   (option '("severity") #t #f
           (lambda (opt name arg state) (acons 'severity arg state)))
   (option '("format") #t #f
           (lambda (opt name arg state) (acons 'format arg state)))
   (option '("style") #t #f
           (lambda (opt name arg state) (acons 'style arg state)))
   (option '("line-length") #t #f
           (lambda (opt name arg state) (acons 'line-length arg state)))
   (option '("indent") #t #f
           (lambda (opt name arg state) (acons 'indent arg state)))
   (option '("config") #t #f
           (lambda (opt name arg state) (acons 'config arg state)))
   (option '("checker") #t #f
           (lambda (opt name arg state)
             (acons 'checkers (cons arg (or (assq-ref state 'checkers) '())) state)))
   (option '("exclude-checker") #t #f
           (lambda (opt name arg state)
             (acons 'exclude-checkers
                    (cons arg (or (assq-ref state 'exclude-checkers) '()))
                    state)))
   (option '(#\p "file-filter") #t #f
           (lambda (opt name arg state)
             (acons 'file-filter (cons arg (or (assq-ref state 'file-filter) '()))
                    state)))
   ;; Ask the dialect's own compiler what it makes of the file.  Off by default:
   ;; the rules answer without running another program.
   (option '("compiler") #f #f
           (lambda (opt name arg state) (acons 'compiler #t state)))))

(define (long-names option)
  "Return the long names of @var{option}: every name that is a string."
  (filter string? (option-names option)))

;;; The two lists below are read off the specification above rather than
;;; written out again, because a list written out again is a list that drifts.
;;; `--brackets square' and `--label x' were rejected as unrecognized options
;;; for as long as they were missing from a copy of this list, and no test
;;; could tell that they had ever been there.

;; Every long spelling of an option; abbreviations are resolved against these.
(define long-option-names
  (append-map long-names option-specification))

;; The long options that take an argument on the command line.
(define long-options-with-values
  (append-map long-names
              (filter option-required-arg? option-specification)))

(define (resolve-long-name name)
  "Return the full long option @var{name} abbreviates, or @code{#f}.

Abbreviation is resolved here because the SRFI-37 implementation Guile
ships matches long names exactly; doing it in one place keeps `--dial',
`--line-len' and the full spellings interchangeable.

An abbreviation that fits more than one option is a usage error rather than a
guess: `--com' fits both `--comment-align' and `--compiler', and a run that
silently picked one of them would tidy a file the caller did not ask about."
  (cond
    [(member name long-option-names) name]
    [else
      (let ((matches (filter (lambda (candidate)
                               (string-prefix? name candidate))
                             long-option-names)))
        (cond
          [(= 1 (length matches)) (car matches)]
          [(null? matches) #f]
          [else
            (usage-error "`--~a' is ambiguous; it fits ~a"
                         name (string-join (map (lambda (match)
                                                  (string-append "--" match))
                                                matches)
                                           " and "))]))]))

(define (normalise-long-options args)
  "Rewrite `--name value' into `--name=value' and expand abbreviations.

The SRFI-37 reference implementation reads a long option's argument only
when it follows an `=', and matches long names exactly.  Normalising first
keeps the natural spelling and the abbreviation working while leaving
`args-fold' in charge of `--', the short flags and the fold itself -- and
it is the only place that knows which options take a value, so that list
cannot drift from the specification above it."
  (let loop ((rest args) (out '()))
    (cond
      [(null? rest) (reverse out)]
      [(string=? (car rest) "--") (append (reverse out) rest)]
      [(not (string-prefix? "--" (car rest)))
       (loop (cdr rest) (cons (car rest) out))]
      [else
        (let* ((arg (car rest))
               (equal-at (string-index arg #\=))
               (name (substring arg 2 (or equal-at (string-length arg))))
               (full (resolve-long-name name)))
          (cond
            [(not full) (loop (cdr rest) (cons arg out))]
            [(and (not equal-at)
               (member full long-options-with-values)
               (pair? (cdr rest)))
             (loop (cddr rest) (cons (string-append "--" full "=" (cadr rest)) out))]
            [(and (not equal-at) (not (member full long-options-with-values)))
             (loop (cdr rest) (cons (string-append "--" full) out))]
            [else
              (loop (cdr rest)
                    (cons (string-append "--" full
                                         (if equal-at (substring arg equal-at) ""))
                          out))]))])))

(define* (parse-options args)
  "Parse @var{args} and return @var{state}, the alist of what was said.

The operands are in it, in the order they were written.  A `--' stops option
parsing, so a file whose name begins with a dash can still be named.

`--stdin' is checked here rather than in each command, because \"at most one
file may be named beside it\" is a property of the flag and not of what the
command does with the source: a second operand would be silently ignored, and
a label that stands for nothing is exactly the kind of quiet lie the rest of
this program refuses to tell."
  (let* ((state (args-fold (normalise-long-options args)
                           option-specification
                           (lambda (opt name arg state)
                             (usage-error "unrecognized option `~a'" name)
                             state)
                           (lambda (operand state) (acons 'operand operand state))
                           '()))
         (files (filter-map (lambda (entry)
                              (and (eq? (car entry) 'operand) (cdr entry)))
                            state)))
    (when (and (assq 'stdin state) (> (length files) 1))
      (usage-error "--stdin reads one source; at most one file may be named, as a label"))
    state))

;;; ===== Turning the command line into configuration =====

(define (checker-name-list value what)
  (map (lambda (part)
         (let ((trimmed (string-trim-both part)))
           (when (string-null? trimmed)
             (usage-error "~a needs a checker name" what))
           (string->symbol trimmed)))
       (append-map (lambda (piece) (string-split piece #\,))
                   (string-split value #\space))))

;;; Each procedure below reads one option's argument and answers with the
;;; value to override, or raises a usage error naming the option, what it
;;; takes and what it got.  They are procedures of the value alone, because
;;; that is what makes the table under them a table: adding an option is one
;;; procedure and one entry, not another twelve lines in the middle of a
;;; `let'.

(define (dialect-option value)
  (or (string->dialect value)
    (usage-error "unknown dialect `~a'; supported dialects are scheme, racket, elisp and cl"
                 value)))

(define (style-option value)
  (or (string->style value)
    (usage-error "unknown style `~a'; supported styles are community and dangling"
                 value)))

(define (severity-option value)
  (or (string->severity value)
    (usage-error "unknown severity `~a'; sift knows error, warning and info"
                 value)))

(define (brackets-option value)
  (or (string->brackets value)
    (usage-error "unknown bracket style `~a'; sift knows square, parens and preserve"
                 value)))

(define (blank-lines-option value)
  (or (string->blank-lines value)
    (usage-error "unknown blank-line style `~a'; sift knows preserve and one"
                 value)))

(define (indent-char-option value)
  (or (string->indent-char value)
    (usage-error "unknown indentation character `~a'; sift knows space and tab"
                 value)))

(define (format-option value)
  (let ((format (string->symbol value)))
    (if (memq format '(human json null github sarif))
      format
      (usage-error "unknown format `~a'; sift knows human, json, null, github and sarif"
                   value))))

(define (positive-integer-option what)
  "Return a reader that accepts a positive integer, or reports @var{what}."
  (lambda (value)
    (let ((n (string->number value)))
      (if (and n (integer? n) (> n 0))
        n
        (usage-error "~a must be a positive integer, got `~a'" what value)))))

;; The options whose argument is a single value, in the order they are read.
(define option-readers
  `((dialect . ,dialect-option)
    (style . ,style-option)
    (severity . ,severity-option)
    (format . ,format-option)
    (brackets . ,brackets-option)
    (blank-lines . ,blank-lines-option)
    (indent-char . ,indent-char-option)
    (line-length . ,(positive-integer-option "--line-length"))
    (indent . ,(positive-integer-option "--indent"))))

;; The options that are a switch on the command line and a setting in the
;; configuration.
(define option-flags
  '(comment-align quiet verbose force))

(define (checker-override state key what)
  "Return the reading of the repeated option @var{key}, or @code{#f}.

`--checker' may be given more than once, and the names inside one giving may
be separated by commas or spaces, so the state holds a list of spellings
that has to be flattened, split, trimmed and de-duplicated before it is a
setting."
  (let ((given (assq-ref state key)))
    (and given
      (cons key
            (delete-duplicates
             (append-map (lambda (item) (checker-name-list item what))
                         (reverse given)))))))

(define (file-filter-override state)
  "Return the `--file-filter' patterns written on the command line, or #f.

The option may be given more than once, and one giving may hold several
patterns separated by commas, so the state holds a list of spellings that has
to be flattened before it is a setting.  Patterns are kept in the order they
were written, because the last one that matches a file is the one that
decides."
  (let ((given (assq-ref state 'file-filter)))
    (and given
      (cons 'file-filter
            (delete-duplicates
             (append-map (lambda (item)
                           (filter (lambda (pattern)
                                     (not (string-null? pattern)))
                                   (map string-trim-both (string-split item #\,))))
                         (reverse given))
             string=?)))))

(define* (build-overrides state)
  "Return the alist of settings the command line overrides.

Invalid values are usage errors, not silent fallbacks: a `--line-length' of
`abc' means the run is wrong, and saying so is the only useful answer."
  (define (read-option key reader)
    (let ((given (assq-ref state key)))
      (and given (cons key (reader given)))))
  (filter identity
          (append
           (map (lambda (entry) (read-option (car entry) (cdr entry)))
                option-readers)
           (map (lambda (key) (and (assq key state) (cons key #t))) option-flags)
           (list (read-option 'color string->symbol)
                 (checker-override state 'checkers "--checker")
                 (checker-override state 'exclude-checkers "--exclude-checker")
                 (file-filter-override state)))))

(define (entry-type path)
  "Return the type of @var{path}, or @code{#f} when it cannot be asked.

A directory being walked is a directory that is being changed: a socket in
/tmp comes and goes between the listing and the question, and a linter that
raises on that is a linter nobody can point at a home directory."
  (catch #t
         (lambda () (stat:type (stat path)))
         (lambda (key . args) #f)))

(define (directory-names directory)
  "Return the entries of @var{directory}, sorted, or @code{()} when unreadable.

`scandir' answers @code{#f} for a directory it may not read, and a walk that
hands @code{#f} to the next step is a walk that raises instead of saying what
it skipped."
  (catch #t
         (lambda ()
           (or (scandir directory (lambda (name)
                                    (not (member name '("." ".." ".git")))))
             '()))
         (lambda (key . args) '())))

(define* (directory-files* directory patterns #:optional (root directory))
  "Return the files of @var{directory} that @var{patterns} keep, sorted.

Hidden directories and the usual build droppings are skipped, so
`sift ci .` in a project does what the person typing it meant.  With no
patterns the extension list decides; with them, a file with an extension sift
has never heard of can still be one of the project's."
  (append-map
   (lambda (name)
     (cond
       [(member name '("." ".." ".git" ".hg" ".svn" "vendor" "node_modules"
                       ".cache" ".tox" "dist" "build"))
        '()]
       [else
         (let* ((path (string-append (string-trim-right directory #\/)
                                     "/" name))
                (type (entry-type path)))
           (cond
             [(not type) '()]
             [(eq? type 'directory) (directory-files* path patterns root)]
             [(file-included? patterns path root) (list path)]
             [else '()]))]))
   (sort (directory-names directory) string<?)))

(define* (expand-operands files #:optional (patterns #f))
  "Turn directory operands into the Lisp files they hold, in sorted order.

A linter is pointed at a project, not at a list: `sift ci .` and
`sift format --write src/` are what people type, so a directory is read as
\"every Lisp file under here\".

@var{patterns} is the project's `file-filter'.  It decides what a *directory*
holds and never what a person named: `sift lint notes.txt' reads the file it
was given, because naming a file is the most specific thing anyone can say."
  (append-map
   (lambda (path)
     (cond
       [(not (file-exists? path)) (list path)]
       [(eq? (stat:type (stat path)) 'directory)
        (directory-files* path patterns)]
       [else (list path)]))
   files))

(define (operands state)
  (reverse (filter-map (lambda (entry)
                         (and (eq? (car entry) 'operand) (cdr entry)))
                       state)))

;;; ===== What `--watch' polls =====
;;;
;;; A watched run is the same run as an unwatched one: `dispatch' is called
;;; again, so the command, the configuration, the dialect detection and the
;;; file filter are the ones that ran rather than a second copy of them.
;;;
;;; What the watcher needs from that run is the list of files it read, and the
;;; only place that knows how an operand becomes a list is
;;; `expand-operands'.  So the run records its operands and the filter they were
;;; expanded with, and the watcher re-expands them on every look -- which is
;;; also how a file that did not exist at the first run is noticed.

(define watched-run #f)

(define (remember-run! operands filter)
  "Remember what a run reads, so `--watch' can expand it again."
  (set! watched-run (cons operands filter)))

(define (next-watched-files)
  "Return the files a run of the command being watched would read now."
  (if watched-run
    (expand-operands (car watched-run) (cdr watched-run))
    '()))

(define watched-commands '(format lint check fix ci))

(define (asked-to-watch? args)
  "Return the parsed options of @var{args} when it asks to watch, or #f."
  (and (pair? args)
    (assq 'watch (parse-options (cdr args)))))

;;; ===== Shared helpers =====

(define* (emit-verbose config fmt . args)
  (when (config-ref config 'verbose)
    (apply format (current-error-port) (string-append "sift: " fmt "~%") args)))

(define (errno-in thing)
  "Return the error number in @var{thing}, a Guile system-error argument.

Guile hands a `system-error' over as @code{(subroutine format-string
irritants errno)}, and the error number arrives either bare or wrapped in a
one-element list depending on which layer threw it, so both shapes are read."
  (cond
    [(integer? thing) thing]
    [(and (pair? thing) (integer? (car thing)) (null? (cdr thing))) (car thing)]
    [else #f]))

(define (unreadable-file path condition)
  "Say that @var{path} could not be read, in the words the system used.

A `system-error' carries a *format string* where a message would be, so
printing the second element of it is how a program ends up telling a user
`~A: ~S' instead of which file it could not open and why.  The error number
is turned into a sentence, and the number is the one thing about the failure
that reads the same in every language."
  (let* ((numbers (filter-map errno-in
                              (if (pair? condition) condition '())))
         (reason (if (pair? numbers)
                   (strerror (car numbers))
                   (format #f "~a" condition))))
    (format (current-error-port) "sift: cannot read ~a: ~a~%" path reason)
    2))

(define* (safe-read-file path)
  "Read @var{path}; return @code{(values text #f)} or @code{(values #f status)}.

A source file is UTF-8 text, and the port says so by name: a Guile whose locale
did not install otherwise takes the © of a copyright line for two bytes and
writes it back as ??, which is a formatter changing what the program says."
  (catch #t
         (lambda ()
           (values (call-with-input-file path
                                         (lambda (port)
                                           (set-port-encoding! port "UTF-8")
                                           (get-string-all port)))
                   #f))
         (lambda (key . args) (values #f (unreadable-file path args)))))

(define* (dialect-for config path source #:key (label #f))
  "Return the dialect to read @var{source} as, or a usage error.

The order is the documented one: `--dialect', then the extension, then the
shebang, then a marker in the file.  When none of them answers, sift asks
rather than guesses, and says which dialects it knows.

@var{label} is the name of the file a piped source came from, and it is used
where @var{path} would be: a caller that has the text on standard input still
knows which file it was reading, and `dprint', an editor and `xargs' all pass
that name and nothing else."
  (let ((named (or path label)))
    (or (config-ref config 'dialect)
      (and named (detect-dialect #:file named #:source source))
      (and source (detect-dialect #:source source))
      (usage-error "cannot tell the dialect of ~a; pass --dialect scheme|racket|elisp|cl"
                   (or named "the input")))))

(define (error-findings warnings)
  "Return the findings that say the file is not a program.

An error is either the reader saying it could not finish the file or a rule
saying the parentheses do not pair up: both mean the spans a fix would rewrite
are not to be trusted."
  (filter (lambda (warning)
            (eq? (lint-warning-severity warning) 'error))
          warnings))

(define (print-error-findings warnings)
  "Write every finding of @var{warnings} that is an error, one per line."
  (for-each (lambda (warning)
              (format (current-error-port) "~a~%" (lint-warning->string warning)))
            (error-findings warnings)))

(define (print-parse-errors warnings)
  (for-each (lambda (warning)
              (format (current-error-port) "~a~%"
                      (lint-warning->string warning)))
            (filter (lambda (warning)
                      (and (eq? (lint-warning-checker warning) 'reader)
                        (eq? (lint-warning-severity warning) 'error)))
                    warnings)))

(define (deny-on-parse-errors config path source dialect)
  "Return the status 2 when @var{source} cannot be parsed and --force is off.

Formatting a file with a broken form would mean guessing where the missing
delimiter goes, and sift does not guess."
  (if (config-ref config 'force)
    #f
    (call-with-values (lambda () (read-source #:source source #:dialect dialect
                                              #:file path))
      (lambda (ast errors)
        (let ((errors (filter (lambda (warning)
                                (eq? (lint-warning-severity warning) 'error))
                              errors)))
          (if (null? errors)
            #f
            (begin
              (print-parse-errors errors)
              (format (current-error-port)
                      "sift: ~a has parse errors; nothing was written (see --force)~%"
                      (or path "<stdin>"))
              2)))))))

(define (make-directories path)
  "Create @var{path} and every missing parent, like `mkdir -p'."
  (unless (or (file-exists? path) (string=? path "/") (string-null? path))
    (make-directories (dirname path))
    (catch 'system-error
           (lambda () (mkdir path))
           (lambda (key . args)
             (unless (file-exists? path) (apply throw key args))))))

(define (write-string-to path text)
  "Write @var{text} to @var{path} as UTF-8.

The reader in `safe-read-file' names its encoding, and this is the other half:
a formatter that decoded a character correctly and wrote it back as ?? would
still have changed the file."
  (call-with-output-file path
                         (lambda (port)
                           (set-port-encoding! port "UTF-8")
                           (display text port))))

;;; ===== format =====

(define* (format-with config dialect path source #:key (sort? #f))
  "Return @code{(values text errors)} for @var{source} under @var{config}.

One place decides which settings of the configuration the formatter is given,
so that `format', `check' and `ci' cannot disagree about what the formatted
text means.  @var{sort?} is not one of those settings: it comes from the
command line, and only a run that writes its result to a file passes it."
  (format-source source #:dialect dialect #:file path
                 #:style (config-ref config 'style)
                 #:indent (config-ref config 'indent)
                 #:indent-char (config-ref config 'indent-char)
                 #:comment-align (config-ref config 'comment-align)
                 #:brackets (config-ref config 'brackets)
                 #:blank-lines (config-ref config 'blank-lines)
                 #:indent-rules (config-ref config 'indent-rules)
                 #:sort sort?))

(define* (format-one config path source #:key (write? #f) (check? #f)
                     (label #f) (diff? #f) (sort? #f))
  "Format one source, returning the exit status for it.

@var{path} is @code{#f} for standard input, and @var{label} is the name of the
file the source came from when there is one: a caller that has the text on
standard input still knows which file it was reading.  The label is what a
message and a parse error name -- `<stdin>:3:1' tells a person nothing when the
caller passed fifty files -- and it is why the dialect can be detected at all.

Nothing is written unless @var{write?} asks for it; without it the formatted
text goes to stdout, so `format' is a filter."
  (let* ((named (or path label))
         (dialect (dialect-for config named source)))
    (emit-verbose config "formatting ~a (~a, ~a)"
                  (or named "<stdin>") dialect (config-ref config 'style))
    (let ((denied (deny-on-parse-errors config named source dialect)))
      (if denied
        denied
        (call-with-values
          (lambda () (format-with config dialect named source #:sort? sort?))
          (lambda (formatted errors)
            (cond
              [check?
                (if (string=? formatted source)
                  (begin (emit-verbose config "~a is already formatted"
                                       (or named "<stdin>"))
                    0)
                  (begin
                    (case [config-ref config 'format]
                      [(json)
                       (format #t "[{\"file\":~a,\"changed\":true}]~%"
                               (json-escape (or named "<stdin>")))]
                      [(null) *unspecified*]
                      [(github)
                       (let ((name (or named "<stdin>")))
                         (format #t
                                 "::error file=~a,line=1,title=sift format::~a would be reformatted~%"
                                 name name))]
                      [else
                        (let ((color?
                               (color-enabled?
                                #:no-color
                                (eq? (config-ref config 'color) 'never))))
                          (display (unified-diff source formatted
                                                 #:path (or named "<stdin>")
                                                 #:color? color?)
                                   (current-output-port)))])
                    1))]
              [write?
                (write-string-to path formatted)
                (emit-verbose config "wrote ~a" path)
                0]
              [diff?
                ;; `format --diff' is the review-friendly form of `check':
                ;; the same question, answered with the patch it would make.
                (display (unified-diff source formatted
                                       #:path (or named "<stdin>")
                                       #:color? (color-enabled?
                                                 #:no-color (eq? (config-ref config 'color)
                                                                 'never)))
                         (current-output-port))
                (if (string=? formatted source) 0 1)]
              [else
                (display formatted (current-output-port))
                0])))))))

(define (command-format args)
  (let* ((state (parse-options args)))
    (when (assq 'help state)
      (display usage-text)
      (exit 0))
    (when (and (assq 'write state) (assq 'stdout state))
      (usage-error "--write and --stdout cannot be used together"))
    (when (and (assq 'sort state) (not (assq 'write state)))
      (usage-error "--sort moves a file's forms; it needs --write"))
    (let ((overrides (build-overrides state)))
      (with-config-and-files overrides state
                             (lambda (config files)
                               (if (and (assq 'check state)
                                     (machine-format? (config-ref config 'format)))
                                 (document-status config files
                                                  #:stdin? (reads-stdin? state files)
                                                  #:label (or (assq-ref state 'label) (and (pair? files) (car files)))
                                                  #:formatting? #t #:lint? #f)
                                 (if (assq 'check state)
                                   (run-check config files)
                                   (run-format config files state))))))))

(define (load-effective-config overrides state)
  "Return the effective <config>, or #f when a configuration file is wrong.

The error has already been printed by the time #f comes back, so the caller
only has to answer with the usage status."
  (with-config-error-handler
    (lambda ()
      (call-with-values
        (lambda ()
          (load-config #:cli overrides
                       #:config-file (assq-ref state 'config)
                       #:trust (and (assq 'trust-config state) #t)))
        (lambda (config layers) config)))))

(define* (with-config-and-files overrides state thunk)
  "Run @var{thunk} on the configuration and the files its filter keeps.

The files are expanded *after* the configuration is read, because
`file-filter' lives there: a walk that decided before reading the project's
own settings would be a filter nobody could set.

The operands and the filter are also remembered, because `--watch' re-expands
them on every look: what a watched command reads is decided here and nowhere
else, and a watcher with its own idea of the file list is a watcher that
watches something other than what ran."
  (with-config overrides state
               (lambda (config)
                 (let ((operands (operands state))
                       (filter (config-ref config 'file-filter)))
                   (remember-run! operands filter)
                   (thunk config (expand-operands operands filter))))))

(define* (with-config overrides state thunk)
  "Run @var{thunk} on the effective configuration, or answer the status 2."
  (let ((config (load-effective-config overrides state)))
    (if config (thunk config) 2)))

;;; ===== Many files =====
;;;
;;; Every command that takes more than one file does the same thing to each of
;;; them, and nothing it does to one file is anything another file can see.
;;; That is the whole reason these three commands go through one function: it is
;;; the only place that decides whether a run is spread over the processors, and
;;; the only place that decides what "in order" means for the bytes it prints.
;;;
;;; A run that writes to the files it reads is the exception.  Such a run stops
;;; at the first file it cannot read, because a formatter asked to write a tree
;;; must not half-rewrite one and then explain itself: the files it has already
;;; written are files the caller has to find and undo.  A run that only reads is
;;; free to read everything at once and answer in file order.

(define* (run-files files work #:key (parallel? #t))
  "Apply @var{work} to every path of @var{files} and write what each of them said.

@var{work} answers the exit status for that file, and may write to the current
output and error ports.  Whatever it writes is written out here, in file order:
a run over twelve processors prints the bytes a run over one processor prints.

When @var{parallel?} is false the files are taken one at a time and the run
stops at the first status 2 -- which is what a run that writes the files it
reads asks for."
  (cond
    [(or (not parallel?) (null? files) (null? (cdr files)))
     (let loop ((rest files) (status 0))
       (cond
         [(or (null? rest) (= status 2)) status]
         [else (loop (cdr rest) (max status (work (car rest))))]))]
    [else
      (let ((results
             (map-ordered
              (lambda (path)
                (let ((out (open-output-string))
                      (err (open-output-string)))
                  (let ((status (parameterize ((current-output-port out)
                                               (current-error-port err))
                                  (work path))))
                    (list status (get-output-string out) (get-output-string err)))))
              files)))
        (for-each (lambda (result)
                    (display (second result) (current-output-port))
                    (display (third result) (current-error-port)))
                  results)
        (fold (lambda (result status) (max status (first result))) 0 results))]))

(define (run-format config files state)
  (cond
    [(assq 'stdin state)
     (let ((source (get-string-all (current-input-port)))
           (label (or (assq-ref state 'label) (and (pair? files) (car files)))))
       (if (assq 'write state)
         (if (null? files)
           (usage-error "--write with --stdin needs a real file path to write")
           (format-one config (car files) source #:write? #t
                       #:sort? (and (assq 'sort state) #t)))
         (format-one config #f source #:label label
                     #:diff? (and (assq 'diff state) #t))))]
    [(null? files)
     ;; No files and no --stdin: read standard input, as every Unix filter does.
     (format-one config #f (get-string-all (current-input-port)))]
    [else
      (let ((write? (and (assq 'write state) #t))
            (sort? (and (assq 'sort state) #t))
            (diff? (and (assq 'diff state) #t)))
        (run-files files
                   (lambda (path)
                     (call-with-values (lambda () (safe-read-file path))
                       (lambda (source failure)
                         (if failure
                           failure
                           (format-one config path source
                                       #:write? write? #:sort? sort?
                                       #:diff? diff?)))))
                   #:parallel? (not write?)))]))

;;; ===== check =====

;;; ===== One document per run =====
;;;
;;; `human', `github' and `null' are formats a line at a time can carry: the
;;; first is read by a person, the second turns each finding into an
;;; annotation, and the third says nothing.  `json' and `sarif' are documents,
;;; and a run of two files that wrote two documents would write something no
;;; consumer can read.  For those two the whole run is asked first and
;;; answered once -- which is also why `check' stops answering with a diff
;;; there: a machine wants the finding, and a diff is the human form of the
;;; same answer.

(define (machine-format? format*)
  "Return @code{#t} for a format that is one document per run."
  (memq format* '(json sarif)))

(define (reads-stdin? state files)
  "Return @code{#t} when this run reads its source from standard input.

No files and no `--stdin' means standard input, as it does for every Unix
filter: naming no file is not the empty run, it is the piped one."
  (and (or (assq 'stdin state) (null? files)) #t))

(define (formatting-finding path)
  "Return the finding that says @var{path} is not formatted."
  (make-lint-warning 'format 'error
                     "the file is not formatted the way sift would format it"
                     (make-source-location* path 1 1 0 0)))

(define* (read-sources files #:key (stdin? #f) (label #f))
  "Return @code{(values pairs status)}: one @code{(path . source)} per file.

Standard input is one pair whose path is the label, which is how an editor
names the buffer it piped in."
  (if stdin?
    (values (list (cons label (get-string-all (current-input-port)))) 0)
    (let loop ((rest files) (pairs '()) (status 0))
      (cond
        [(or (null? rest) (= status 2)) (values (reverse pairs) status)]
        [else
          (call-with-values (lambda () (safe-read-file (car rest)))
            (lambda (source failure)
              (if failure
                (values (reverse pairs) failure)
                (loop (cdr rest) (cons (cons (car rest) source) pairs) status))))]))))

(define* (formatting-findings config pairs)
  "Return one finding per source in @var{pairs} that would be formatted differently.

A source sift could not read is not a formatting finding: the reader says what
is wrong with it, and a diff of a file with a missing parenthesis would be a
guess at where the parenthesis goes.  The sources are asked about in parallel:
two of them have nothing to say to each other."
  (apply append
         (map-ordered
          (lambda (pair)
            (let ((path (car pair))
                  (source (cdr pair)))
              (call-with-values
                (lambda ()
                  (format-with config (dialect-for config path source) path source))
                (lambda (formatted errors)
                  (if (or (pair? errors) (string=? formatted source))
                    '()
                    (list (formatting-finding path)))))))
          pairs)))

(define* (lint-findings config pairs #:key (compiler? #f))
  "Return every lint finding of every source in @var{pairs}."
  (apply append
         (map-ordered
          (lambda (pair)
            (call-with-values
              (lambda () (lint-text config (cdr pair) #:path (car pair)
                                    #:compiler? compiler?))
              (lambda (warnings dialect status) warnings)))
          pairs)))

(define* (report-findings config pairs #:key (lint? #f) (formatting? #t)
                          (compiler? #f))
  "Render the findings of the whole run once, and answer the exit status.

@var{lint?} and @var{formatting?} say which of the two questions to ask;
`check' asks the second, `lint' the first, and `ci' both -- which is what
makes `ci --format=sarif' one document that holds both answers.
@var{compiler?} adds the dialect's compiler to the lint question, so that a
document names the same findings the human report would."
  (let* ((warnings (append (or (and lint? (lint-findings config pairs
                                                         #:compiler? compiler?))
                             '())
                           (or (and formatting? (formatting-findings config pairs))
                             '())))
         (sorted (sort warnings lint-warning<?)))
    (render-warnings sorted #:format (config-ref config 'format))
    (if (null? sorted) 0 1)))

(define* (document-status config files #:key (stdin? #f) (label #f)
                          (lint? #f) (formatting? #t) (compiler? #f))
  "Answer a run of @var{files} in a format that is one document per run."
  (call-with-values
    (lambda () (read-sources files #:stdin? stdin? #:label label))
    (lambda (pairs status)
      (max status (report-findings config pairs #:lint? lint?
                                   #:formatting? formatting?
                                   #:compiler? compiler?)))))

(define* (run-check config files #:key (stdin? #f) (label #f))
  (if (or stdin? (null? files))
    (let ((source (get-string-all (current-input-port))))
      (format-one config #f source #:check? #t #:label label))
    (run-files
     files
     (lambda (path)
       (call-with-values (lambda () (safe-read-file path))
         (lambda (source failure)
           (if failure
             failure
             (format-one config path source #:check? #t))))))))

(define (command-check args)
  (let* ((state (parse-options args)))
    (when (assq 'help state)
      (display usage-text)
      (exit 0))
    (let ((overrides (build-overrides state)))
      (with-config-and-files overrides state
                             (lambda (config files)
                               (let ((stdin? (and (assq 'stdin state) #t))
                                     (label (assq-ref state 'label)))
                                 (if (machine-format? (config-ref config 'format))
                                   (document-status config files
                                                    #:stdin? (or stdin? (null? files)) #:label label
                                                    #:formatting? #t #:lint? #f)
                                   (run-check config files #:stdin? stdin? #:label label))))))))

;;; ===== lint =====

(define (validate-checker-names! overrides)
  "Reject a name that is neither a checker nor a finding sift reports.

A pseudo rule -- `reader', `format', `compiler' -- is a finding a run can
select and a comment can silence, so a name that reaches here is only wrong
when nothing at all would answer to it."
  (for-each
   (lambda (key)
     (for-each (lambda (name)
                 (unless (or (find-checker name) (pseudo-rule? name))
                   (usage-error "unknown checker `~a'; run `sift list-checkers' to see them all"
                                name)))
               (or (assq-ref overrides key) '())))
   '(checkers exclude-checkers)))

(define (lint-options config)
  (list (cons 'line-length (config-ref config 'line-length))
        (cons 'indent (config-ref config 'indent))
        (cons 'loop-keywords (config-ref config 'loop-keywords))
        (cons 'brackets (config-ref config 'brackets))
        (cons 'blank-lines (config-ref config 'blank-lines))
        (cons 'single-letter-names (config-ref config 'single-letter-names))
        (cons 'max-depth (config-ref config 'max-depth))
        (cons 'max-elements (config-ref config 'max-elements))
        (cons 'max-positional (config-ref config 'max-positional))
        (cons 'max-definition-depth (config-ref config 'max-definition-depth))
        (cons 'max-cognitive-complexity (config-ref config 'max-cognitive-complexity))
        (cons 'max-cyclomatic-complexity (config-ref config 'max-cyclomatic-complexity))))

(define* (lint-text config source #:key (path #f) (label #f) (severity #f)
                    (compiler? #f))
  "Lint one source, returning @code{(values warnings dialect status)}.

@var{severity} overrides the project's threshold, and is what the fixing
commands pass: a fixer fixes everything it can, because `severity' is a
statement about what a *report* is worth reading rather than about what a
rewrite is worth making.  A project that says `severity: warning' has said that
its informational findings are not worth failing a build over, not that they are
not worth tidying up when someone asks for a tidy-up.

@var{compiler?} asks the dialect's own compiler for its opinion as well, and
its findings join the rules' in @code{lint-source} -- so every path that prints
a finding (human, json, sarif, github) and every mechanism that filters one
(@var{severity}, @code{--exclude-checker}, @code{sift:disable-next-line}) treats
a compiler finding as any other.  This is the one place the compiler is run:
asking it here rather than at each call site is what keeps a run to one
compile per file."
  (let* ((dialect (dialect-for config path source #:label label))
         (warnings (lint-source source #:dialect dialect #:file path
                                #:checkers (config-ref config 'checkers)
                                #:exclude-checkers (config-ref config 'exclude-checkers)
                                #:severity (or severity (config-ref config 'severity))
                                #:extra-warnings (if compiler?
                                                   (compiler-warnings
                                                    source #:path path
                                                    #:dialect dialect)
                                                   '())
                                #:options (lint-options config))))
    (values warnings dialect 0)))

(define* (report-warnings config warnings #:key (files 1))
  "Write @var{warnings} in the configured format, and the summary line."
  (let* ((color? (case [config-ref config 'color]
                   [(always) #t]
                   [(never) #f]
                   [else (color-enabled?)]))
         (format* (config-ref config 'format)))
    (render-warnings warnings #:format format* #:color? color? #:quiet #t)
    (when (and (not (config-ref config 'quiet))
            (memq format* '(human)))
      (let ((errors (count (lambda (warning)
                             (eq? (lint-warning-severity warning) 'error))
                           warnings))
            (warnings-count (count (lambda (warning)
                                     (eq? (lint-warning-severity warning) 'warning))
                                   warnings)))
        (render-summary files warnings-count errors 0 #:color? color?)))))

(define (findings? warnings)
  (pair? warnings))

;;; ===== the dialect's compiler =====
;;;
;;; The rules answer what they can read; the compiler answers what the language
;;; makes of it -- a name nothing binds, an argument count that does not fit.
;;; `compile-text/status' already exists for the language server, so the work
;;; here is turning its diagnostics into the findings the rest of the program
;;; prints, not writing a second analyzer.

(define (line-column->index source line column)
  "Return the 0-based character index of @var{column} on @var{line} of @var{source}.

@var{line} and @var{column} are 0-based, as the compiler protocol states them.
The index is what the suppression comments and the fixing procedures measure
in, and a location that leaves it at 0 is a finding no directive can silence
and no fix can reach -- which is exactly what a compiler diagnostic arrives
with.  A position past the end of the text is the end of the text, because a
compiler counting a final newline reports one more line than the text has."
  (let loop ((index 0) (remaining-line line) (remaining-column column))
    (cond
      [(>= index (string-length source)) (string-length source)]
      [(and (zero? remaining-line) (zero? remaining-column)) index]
      [(zero? remaining-line)
       (loop (+ index 1) 0 (- remaining-column 1))]
      [(char=? (string-ref source index) #\newline)
       (loop (+ index 1) (- remaining-line 1) column)]
      [else (loop (+ index 1) remaining-line remaining-column)])))

(define (compiler-diagnostic->warning diagnostic source path)
  "Return the lint warning @var{diagnostic} about @var{source} is.

The diagnostic's position is zero-based and protocol-shaped; a source location
is one-based, like every other location this program prints, and carries both
the character index and the byte offset the rest of the program measures in.

@var{path} is @code{#f} for standard input.  It is passed through as it is
rather than replaced by the compiler's name: a report that says
`guild:1:15: warning: ...' invites a reader to open a file called `guild',
where every other finding in the same run says `&lt;stdin&gt;'."
  (let* ((line (+ 1 (compiler-diagnostic-line diagnostic)))
         (column (+ 1 (compiler-diagnostic-column diagnostic)))
         (index (line-column->index source
                                    (compiler-diagnostic-line diagnostic)
                                    (compiler-diagnostic-column diagnostic)))
         (offset (bytevector-length (string->utf8 (substring source 0 index)))))
    (make-lint-warning
     'compiler
     (compiler-diagnostic-severity diagnostic)
     (format #f "~a: ~a"
             (compiler-diagnostic-tool diagnostic)
             (compiler-diagnostic-message diagnostic))
     (make-source-location* path line column offset index)
     #f
     #f)))

(define* (compiler-warnings source #:key (path #f) (dialect 'scheme))
  "Return the findings @var{dialect}'s compiler makes about @var{source}.

An empty list is an answer -- the compiler ran and found nothing.  A compiler
that stopped before it could read the file is left to the reader's own errors,
which are already reported, so its diagnostics are not added twice."
  (let ((status+diagnostics (compile-text/status source #:dialect dialect
                                                 #:file path)))
    (if (eq? (car status+diagnostics) 'ok)
      (map (lambda (diagnostic)
             (compiler-diagnostic->warning diagnostic source path))
           (cdr status+diagnostics))
      '())))

(define* (run-lint config files state)
  (let ((fix? (assq 'fix state))
        ;; The compiler's findings are answers, not rewrites: none of them
        ;; carries a fix.  A run that fixes asks the compiler after the fix,
        ;; so what it reports as left over is what the compiler says about the
        ;; text the fix produced -- and `--fix --compiler' is not a flag the
        ;; report silently ignores.
        (compiler? (and (assq 'compiler state) #t)))
    (if (or (assq 'stdin state) (null? files))
      (let* ((label (or (assq-ref state 'label) (and (pair? files) (car files))))
             (source (get-string-all (current-input-port))))
        (call-with-values (lambda ()
                            (lint-text config source #:path label
                                       ;; a fixer fixes what it can find
                                       #:severity (and fix? 'info)
                                       ;; the first pass of a fixing run asks
                                       ;; only for what it can rewrite
                                       #:compiler? (and compiler? (not fix?))))
          (lambda (warnings dialect status)
            (cond
              ;; A buffer that is not a program is left alone: the refusal has
              ;; been explained on stderr, and the status is the answer.
              [(and fix? (fix-refused config label warnings)) 2]
              ;; `--fix' with `--stdin' has nowhere to write but stdout: the
              ;; fixed text goes there, and what is left is reported on stderr
              ;; so that an editor can take the buffer and a human can still
              ;; read the reason.
              [fix?
                (let* ((applicable (if (config-ref config 'optimize-imports)
                                     warnings
                                     (remove (lambda (warning)
                                               (eq? (lint-warning-checker warning)
                                                    'unused-import))
                                             warnings)))
                       (fixed (apply-fixes source applicable))
                       (fixed (if (config-ref config 'sort-imports)
                                (organize-imports-text fixed dialect)
                                fixed))
                       (remaining (call-with-values
                                    (lambda ()
                                      (lint-text config fixed #:path label
                                                 #:compiler? compiler?))
                                    (lambda (left dialect status) left))))
                  (display fixed (current-output-port))
                  (render-warnings remaining #:format (config-ref config 'format)
                                   #:quiet #t #:port (current-error-port))
                  (if (findings? remaining) 1 0))]
              [else
                (report-warnings config warnings #:files 1)
                (max status (if (findings? warnings) 1 0))]))))
      ;; the status of the *run* is the worst status any file produced, so
      ;; the accumulator is what carries it from one file to the next
      (run-files
       files
       (lambda (path)
         (call-with-values (lambda () (safe-read-file path))
           (lambda (source failure)
             (if failure
               failure
               (call-with-values
                 (lambda ()
                   (lint-text config source #:path path
                              ;; a fixer fixes what it can find
                              #:severity (and fix? 'info)
                              ;; the first pass of a fixing run asks only for
                              ;; what it can rewrite; the compiler is asked
                              ;; again below, about the text the fix left
                              #:compiler? (and compiler? (not fix?))))
                 (lambda (warnings dialect file-status)
                   (cond
                     [fix?
                       (lint-with-fixes config path source warnings dialect
                                        #:compiler? compiler?)]
                     [else
                       (report-warnings config warnings #:files 1)
                       (max file-status
                            (if (findings? warnings) 1 0))])))))))
       ;; a run that fixes the files it reads stops at the first one it cannot
       ;; read, for the reason `run-format' gives
       #:parallel? (not fix?)))))

(define (fix-refused config path warnings)
  "Return @code{#t} when @var{warnings} say @var{path} is not a program.

The refusal is printed here, once, so that both the file path and the standard
input path answer the same way: a file the reader could not finish is a file
whose spans are not to be trusted, and a fixer that rewrites around a missing
parenthesis is guessing at where it goes.  `--force' is how a caller that
knows better says so."
  (if (and (not (config-ref config 'force))
        (pair? (error-findings warnings)))
    (begin
      (print-error-findings warnings)
      (format (current-error-port)
              "sift: ~a has parse errors; nothing was written (see --force)~%"
              (or path "<stdin>"))
      #t)
    #f))

(define* (lint-with-fixes config path source warnings dialect
                          #:key (compiler? #f))
  "Apply the fixes in @var{warnings} to @var{source}, then lint once more.

A second pass is the whole of the fix loop: after applying the fixes, what
is left is reported, and sift does not try again.  A fixer that keeps
finding work is a bug, not a queue.

The imports are the one thing a fix does beyond a rule's own replacement:
`optimize-imports' drops the unused ones and `sort-imports' puts the rest in
order, both on unless the project says otherwise.  A fix that reordered a
file's imports without its author asking is exactly the kind of change a
formatter must not make; a fix command that leaves the imports a reader has
to tidy by hand is the one kind of work it is for.

A file the reader could not finish is a file whose spans are not to be
trusted: the fix refuses with the status 2 that `format' refuses with, unless
`--force' says otherwise.  A half-written buffer is a normal thing to have in
an editor, and a fixer that rewrites around a missing parenthesis is guessing
at where it goes -- which is the one thing sift does not do."
  (if (fix-refused config path warnings)
    2
    (let* ((applicable (if (config-ref config 'optimize-imports)
                         warnings
                         (remove (lambda (warning)
                                   (eq? (lint-warning-checker warning)
                                        'unused-import))
                                 warnings)))
           (fixed (apply-fixes source applicable))
           (fixed (if (config-ref config 'sort-imports)
                    (organize-imports-text fixed dialect)
                    fixed))
           (changed? (not (string=? fixed source))))
      (when changed?
        (write-string-to path fixed)
        (emit-verbose config "applied fixes to ~a" path))
      (call-with-values (lambda ()
                          (lint-text config fixed #:path path
                                     #:compiler? compiler?))
        (lambda (remaining dialect status)
          (report-warnings config remaining #:files 1)
          ;; A run that fixed everything it found is a clean run: what is left
          ;; is what the exit status talks about, so `lint --fix' can sit at the
          ;; head of a pipeline without failing it.
          (if (findings? remaining) 1 0))))))

(define (command-lint args)
  (let* ((state (parse-options args)))
    (when (assq 'help state)
      (display usage-text)
      (exit 0))
    (let ((overrides (build-overrides state)))
      (with-config-and-files overrides state
                             (lambda (config files)
                               (validate-checker-names!
                                (list (cons 'checkers (config-ref config 'checkers))
                                      (cons 'exclude-checkers
                                            (config-ref config 'exclude-checkers))))
                               ;; `--fix' writes to the files it judges, so it stays on the path
                               ;; that reports as it goes; a format that is one document per run
                               ;; would have to hold what it found before the second pass.
                               (if (and (machine-format? (config-ref config 'format))
                                     (not (assq 'fix state)))
                                 (document-status config files
                                                  #:stdin? (reads-stdin? state files)
                                                  #:label (or (assq-ref state 'label) (and (pair? files) (car files)))
                                                  #:lint? #t #:formatting? #f
                                                  #:compiler? (and (assq 'compiler state) #t))
                                 (run-lint config files state)))))))

;;; ===== ci =====

(define (command-ci args)
  "Check the formatting and lint every file, and say whether the tree is clean.

This is the one command a pipeline needs: it asks both questions, prints
both answers in the chosen format and exits 1 if either of them found
something.  It never writes and never fixes, because a CI job that edits
the tree it is judging is a CI job nobody trusts."
  (let* ((state (parse-options args)))
    (when (assq 'help state)
      (display usage-text)
      (exit 0))
    (when (assq 'fix state)
      (usage-error "ci never fixes; run `sift fix' and commit the result"))
    (when (assq 'write state)
      (usage-error "ci never writes; run `sift format --write' and commit the result"))
    (let ((overrides (build-overrides state)))
      (with-config-and-files overrides state
                             (lambda (config files)
                               (let* ((stdin? (and (assq 'stdin state) #t))
                                      (label (assq-ref state 'label))
                                      (status
                                       (if (machine-format? (config-ref config 'format))
                                         (document-status config files
                                                          #:stdin? (or stdin? (null? files)) #:label label
                                                          #:lint? #t #:formatting? #t
                                                          #:compiler? (and (assq 'compiler state) #t))
                                         (let ((check-status (run-check config files #:stdin? stdin?
                                                                        #:label label))
                                               (lint-status (run-lint config files state)))
                                           (cond
                                             [(or (= check-status 2) (= lint-status 2)) 2]
                                             [(or (= check-status 1) (= lint-status 1)) 1]
                                             [else
                                               (when (and (not (config-ref config 'quiet))
                                                       (eq? (config-ref config 'format) 'human))
                                                 (format (current-error-port)
                                                         "sift: formatting and lint are clean~%"))
                                               0])))))
                                 status))))))

;;; ===== lsp =====

(define (command-lsp args)
  "Serve an editor over standard input and output.

The configuration is the one every other command uses -- the project's own
`sift.yaml`, the user's, and `--severity' and the rest on top -- so the
findings an editor shows are the findings a pipeline would report.  Nothing is
written to stdout but protocol: an editor reading a stray line of prose as a
message would stop speaking to the server."
  (let* ((state (parse-options args))
         (overrides (build-overrides state)))
    (when (assq 'help state)
      (display usage-text)
      (exit 0))
    (with-config overrides state
                 (lambda (config)
                   ;; The server can be told, mid-session, that the project's
                   ;; settings changed -- and it is the same configuration
                   ;; every other command reads, so it is read the same way.
                   (lsp-serve config
                              #:reload (lambda ()
                                         (load-effective-config overrides state)))))))

;;; ===== install-hooks =====

(define (parent-directory directory)
  "Return the parent of @var{directory}, or @code{#f} at the root."
  (let ((parent (dirname directory)))
    (if (string=? parent directory) #f parent)))

(define* (find-git-hooks-directory #:optional (directory (getcwd)))
  "Return the hooks directory of the repository containing @var{directory}.

A worktree has a `.git' *file* holding `gitdir: <path>', so both shapes are
followed; nothing is assumed about where the repository lives."
  (let loop ((directory directory))
    (and directory
      (let ((dot-git (string-append directory "/.git")))
        (cond
          [(file-exists? dot-git)
           (if (eq? (stat:type (stat dot-git)) 'directory)
             (string-append dot-git "/hooks")
             (let ((line (call-with-input-file dot-git read-line)))
               (and (string-prefix? "gitdir:" line)
                 (string-append (string-trim (substring line 7))
                                "/hooks"))))]
          [else (loop (parent-directory directory))])))))

(define hook-script
  (string-append
   "#!/bin/sh\n"
   "# installed by `sift install-hooks'; remove this file to stop it\n"
   "# running, or set SIFT to the program you want it to run.\n"
   "sift=${SIFT:-sift}\n"
   "exec \"$sift\" ci\n"))

(define (command-install-hooks args)
  "Install a pre-commit hook that runs `sift ci'."
  (let* ((state (parse-options args))
         (hooks (find-git-hooks-directory)))
    (unless hooks
      (usage-error "no git repository here; run this inside one"))
    (let ((path (string-append hooks "/pre-commit")))
      (when (and (file-exists? path) (not (assq 'force state)))
        (usage-error "~a already exists; move it away, or pass --force to replace it"
                     path))
      (unless (file-exists? hooks) (make-directories hooks))
      (call-with-output-file path
                             (lambda (port) (display hook-script port)))
      (chmod path #o755)
      (format #t "installed ~a~%" path)
      0)))

;;; ===== doctor =====

(define (library-directory)
  "Return the directory the sift modules were loaded from, if it can be told.

The answer is canonical, because the launcher puts `bin/../src' on the load
path: a path with a `..' in it is a path that makes a reader stop to work it
out, and this line exists to save them the work."
  (let ((found (find (lambda (directory)
                       (file-exists? (string-append directory "/sift/cli.scm")))
                     %load-path)))
    (if found (canonicalize-path found) "unknown")))

(define* (command-doctor args)
  "Say what sift this is, what it found to configure itself, and what it decided.

Adopting a tool is mostly asking why it is doing what it is doing: which
executable ran, which configuration files were found in which order, which
settings a layer won, and whether a Scheme configuration is sitting there
untrusted.  That is what this prints."
  (let* ((state (parse-options args))
         (overrides (build-overrides state)))
    (with-config overrides state
                 (lambda (config)
                   (let* ((layers (discover-config-files #:cwd (getcwd)))
                          (rules (all-checkers))
                          (changed (filter (lambda (entry)
                                             (not (equal? (cdr entry) "default")))
                                           (config-provenance->alist config))))
                     (format #t "sift ~a~%" sift-version)
                     (format #t "  guile       ~a~%" (version))
                     (format #t "  library     ~a~%" (library-directory))
                     (format #t "  rules       ~a~%" (length rules))
                     (format #t "  dialects    scheme, racket, elisp, cl~%")
                     (newline)
                     (format #t "Compilers~%")
                     (for-each
                      (lambda (dialect)
                        (format #t "  ~a ~a~%" dialect
                                (if (compiler-available? dialect)
                                  "available" "not found")))
                      '(scheme elisp cl))
                     (newline)
                     (format #t "Sources~%")
                     (let ((cache (source-cache-directory)))
                       (format #t "  cache       ~a~%" (or cache "none"))
                       (format #t "  downloaded  ~a~%"
                               (if cache (length (cached-sources cache)) 0))
                       (format #t "  tools       ~a~%"
                               (string-join
                                (filter-map
                                 (lambda (tool)
                                   (and (program-exists? tool) tool))
                                 '("curl" "tar"))
                                ", ")))
                     (newline)
                     (format #t "Configuration~%")
                     (if (null? layers)
                       (format #t "  no file found; the defaults are in effect~%")
                       (for-each (lambda (layer)
                                   (let* ((kind (car layer))
                                          (path (cdr layer))
                                          (trusted?
                                           (or (not (scheme-config? path))
                                             (trusted-config-file? path))))
                                     (format #t "  ~a  ~a~a~%" kind path
                                             (if trusted? "" "  (not trusted: not loaded)"))))
                                 layers))
                     (newline)
                     (format #t "Settings that are not the default~%")
                     (if (null? changed)
                       (format #t "  none~%")
                       (for-each (lambda (entry)
                                   (format #t "  ~a: ~s  # ~a~%"
                                           (car entry) (config-ref config (car entry))
                                           (cdr entry)))
                                 changed))
                     (newline)
                     (format #t "Try `sift ci .' to check a tree, or `sift explain RULE' to read a rule.~%")
                     0)))))

;;; ===== list-checkers, explain, version =====

(define (command-list-checkers args)
  (let* ((state (parse-options args))
         (dialect-name (assq-ref state 'dialect))
         (dialect (and dialect-name
                    (or (string->dialect dialect-name)
                      (usage-error "unknown dialect `~a'" dialect-name))))
         (checkers (if dialect
                     (checkers-for-dialect dialect)
                     (all-checkers))))
    (list-checkers-table checkers)
    0))

(define (command-explain args)
  (let ((state (parse-options args)))
    (match (operands state)
      (() (usage-error "explain needs a checker name"))
      ((name . _)
       (let ((checker (find-checker name)))
         (cond
           [checker (begin (explain-checker checker) 0)]
           ;; A pseudo rule is a finding with a name but no rule page; saying
           ;; what it means is more useful than denying it exists.
           [(pseudo-rule? name)
            (format #t "NAME~%~a~%~%DESCRIPTION~%~a~%~%"
                    name (pseudo-rule-description name))
            0]
           [else
             (format (current-error-port)
                     "sift: unknown checker `~a'; run `sift list-checkers' to see them all~%"
                     name)
             2]))))))

(define (command-version args)
  (format #t "sift ~a~%" sift-version)
  0)

;;; ===== indent-rules =====

(define (emacs-indent-property dialect)
  "Return the Emacs symbol property @var{dialect}'s mode reads."
  (case dialect
    [(elisp) "lisp-indent-function"]
    [(cl) "common-lisp-indent-function"]
    [(racket) "racket-indent-function"]
    [else "scheme-indent-function"]))

(define (command-indent-rules args)
  "Print the dialect's indentation table, or the Emacs properties for it.

`--emacs' is the reconciliation #28 asks for: sift's body is two columns, and
Emacs's property is one less than the column, so a spec of 1 reproduces
sift's `if' in scheme, Emacs Lisp and Common Lisp modes.  A project that
formats with sift pastes the result into its init file and TAB agrees."
  (let* ((state (parse-options args))
         (name (assq-ref state 'dialect))
         (dialect (if name
                    (or (string->dialect name)
                      (usage-error "unknown dialect `~a'" name))
                    'scheme))
         (table (sort (filter (lambda (entry) (integer? (cdr entry)))
                              (indent-rules dialect))
                      (lambda (a b)
                        (string<? (symbol->string (car a))
                                  (symbol->string (car b)))))))
    (if (assq 'emacs state)
      (begin
        (format #t ";; sift's ~a indentation, for Emacs~%" dialect)
        (for-each
         (lambda (entry)
           (format #t "(put '~a '~a ~a)~%"
                   (car entry) (emacs-indent-property dialect)
                   (max 0 (- (cdr entry) 1))))
         table))
      (for-each (lambda (entry) (format #t "~a ~a~%" (car entry) (cdr entry)))
                table))
    0))

;;; ===== config subcommand =====

(define (command-config args)
  (match args
    (() (usage-error "config needs a subcommand: show, explain or trust"))
    ((sub . rest)
     (let* ((state (parse-options rest))
            (files (operands state)))
       (case [string->symbol sub]
         [(show)
          (let* ((format-name (or (assq-ref state 'format) "yaml"))
                 (output-format (cond
                                  [(member format-name '("yaml" "yml")) 'yaml]
                                  [(string=? format-name "scheme") 'scheme]
                                  [else
                                    (usage-error
                                     "config show --format is yaml or scheme")]))
                 ;; `--format' means "how to render the configuration" for
                 ;; this subcommand, so it is taken out before the rest of
                 ;; the command line is turned into settings
                 (overrides (build-overrides
                             (remove (lambda (entry)
                                       (eq? (car entry) 'format))
                                     state))))
            (with-config overrides state
                         (lambda (config)
                           (config-show config #:output-format output-format
                                        #:source? (and (assq 'verbose state) #t)
                                        #:port (current-output-port))
                           0)))]
         [(explain)
          (match files
            (() (usage-error "config explain needs a key"))
            ((key . _)
             (if (config-explain (string->symbol key))
               0
               (begin
                 (format (current-error-port)
                         "sift: unknown configuration key `~a'~%" key)
                 2))))]
         [(trust)
          (match files
            (() (usage-error "config trust needs a file"))
            ((path . _)
             (if (file-exists? path)
               (begin (trust-config-file! path) 0)
               (begin
                 (format (current-error-port) "sift: no such file: ~a~%" path)
                 2))))]
         [else (usage-error "unknown config subcommand `~a'" sub)])))))

;;; ===== Dispatch =====

(define (dispatch args)
  (match args
    (() (usage-error "no command given"))
    ((command . rest)
     (case [string->symbol command]
       [(format) (command-format rest)]
       [(lint) (command-lint rest)]
       [(check) (command-check rest)]
       [(list-checkers) (command-list-checkers rest)]
       [(indent-rules) (command-indent-rules rest)]
       [(explain) (command-explain rest)]
       [(config) (command-config rest)]
       [(fix) (command-lint (cons "--fix" rest))]
       [(ci) (command-ci rest)]
       [(doctor) (command-doctor rest)]
       [(install-hooks) (command-install-hooks rest)]
       [(lsp) (command-lsp rest)]
       [(version --version -V) (command-version rest)]
       [(help --help -h) (display usage-text) 0]
       [else (usage-error "unknown command `~a'" command)]))))

(define (run-and-flush args)
  "Run @var{args}, and flush what it wrote.

A watched run does not exit, so nothing flushes its standard output: without
this, a run's findings sit in a block buffer while the person who asked for
them watches an empty terminal -- and a run piped into another program looks
like it said nothing at all."
  (let ((status (dispatch args)))
    (force-output (current-output-port))
    (force-output (current-error-port))
    status))

(define (dispatch-once-or-watch args)
  "Run @var{args}, and run them again whenever what they read changes.

A watcher is a run that repeats, so the first thing this does is the run the
caller asked for: its findings are on the screen before the watch says what it
is watching, and a tree that is already clean says so once rather than once per
keystroke.

A command with nothing to read is refused rather than watched -- `sift version
--watch' would be a flag that silently did nothing -- and `--stdin' is refused
for the same reason, since standard input is read once and a source that may
change has a file to change in."
  (cond
    [(not (asked-to-watch? args)) (dispatch args)]
    [(not (memq (string->symbol (car args)) watched-commands))
     (usage-error
      "--watch re-runs a command that reads files: format, lint, check, fix or ci")]
    [(assq 'stdin (parse-options (cdr args)))
     (usage-error
      "--watch waits for files to change; --stdin is read once")]
    [(null? (operands (parse-options (cdr args))))
     (usage-error "--watch needs a file or a directory to watch")]
    [else
      (let ((status (run-and-flush args)))
        ;; A run that never reached its file list -- a configuration that would
        ;; not load, a usage error -- has nothing to watch, and waiting forever
        ;; for a change would be a hang rather than a watch.
        (if (not watched-run)
          status
          (begin
            (watch-loop #:run (lambda () (run-and-flush args))
                        #:files next-watched-files)
            0)))]))

(define* (sift-main args)
  "Run sift with @var{args} and return the exit status.

The status is the contract: 0 clean, 1 findings or differences, 2 usage
error, unreadable file, or a file that cannot be parsed.  A run with `--watch'
does not return one, because it does not return: it repeats until the process
is interrupted, and Ctrl-C is how an editor-style watch is meant to end."
  (catch 'sift-usage-error
         (lambda () (dispatch-once-or-watch args))
         (lambda (key message)
           (format (current-error-port) "sift: ~a~%" message)
           (format (current-error-port) "~a" usage-text)
           2)))
