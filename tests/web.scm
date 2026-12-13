;; sift --- the browser facade's tests
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; `(sift web)' is one procedure of one JSON string to one JSON string, and
;; that is deliberate: it is the whole of what the browser build can do, so it
;; is the whole of what can be tested without a browser.  These tests drive it
;; under Guile, in the same process, and assert the answers -- the formatted
;; text, the findings, the fixes, and the answers to requests that should be
;; refused.
;;
;; The point of testing the facade rather than the editor is that the editor is
;; downstream of it: if `{"op":"lint"}' answers what the command line answers,
;; then a bug in the page is a bug in a page, and not in sift.
;;
;; The one thing these tests cannot check is the WebAssembly build itself.  That
;; needs Hoot and a Wasm runtime (see web/README.org), and what it would catch
;; is a difference between Guile and Hoot, not a difference between sift and
;; itself.

(define-module (tests web)
  #:declarative? #t
  #:use-module (srfi srfi-1)
  #:use-module (ice-9 format)
  #:use-module (ice-9 ftw)
  #:use-module (ice-9 match)
  #:use-module (ice-9 popen)
  #:use-module (ice-9 rdelim)
  #:use-module (ice-9 regex)
  #:use-module (veritas veritas)
  #:use-module (sift records)
  #:use-module (sift lint)
  #:use-module (sift json)
  #:use-module (sift web)
  #:use-module (tests helpers)
  #:export (spec))

(define guile-executable
  ;; Resolved once, at load: another suite prepends a shim directory to PATH,
  ;; and a subprocess that looked up "guile" later would be asking the same
  ;; question of a different environment.
  (let loop ((dirs (string-split (or (getenv "PATH") "") #\:)))
    (if (null? dirs)
        "guile"
        (let ((candidate (string-append
                          (if (string=? (car dirs) "") "." (car dirs))
                          "/guile")))
          (if (file-exists? candidate) candidate (loop (cdr dirs)))))))

(define (subprocess-command directory line out-file err-file)
  "Return a shell command that runs LINE from / with a private HOME and cache.

The suite is sequential, but it is long, and a test that leaves HOME or
XDG_CACHE_HOME pointing at a directory it then removes is a test that makes the
next subprocess fail for a reason of its own.  The interpreter is the one
resolved above, and the load paths are the ones LINE passes, not the parent's."
  (format #f "cd / && HOME=~a XDG_CACHE_HOME=~a GUILE_AUTO_COMPILE=0 LC_ALL=C.UTF-8 GUILE_LOAD_PATH= GUILE_LOAD_COMPILED_PATH= ~a > ~a 2> ~a; echo $?"
          directory directory line out-file err-file))

;;; ===== Asking, and reading the answer =====

(define (answer request)
  "Return the JSON answer to @var{request}, read back as sift's JSON values."
  (json-read (web-request (json-write request))))

(define (asked . fields)
  "Return a request object of @var{fields}, a list of @code{(name . value)}."
  (apply json-object fields))

(define (result-of request)
  "Return the result of @var{request}, or stop the test with its message."
  (let ((answer (answer request)))
    (if (eq? (json-ref answer "ok") json-true)
      (json-ref answer "result")
      (error "sift refused a request it should have answered"
             (json-ref (json-ref answer "error") "message")))))

(define (field-of object name)
  "Return the member @var{name} of the JSON @var{object}."
  (json-ref object name))

(define (warnings-of request)
  (vector->list (field-of (result-of request) "warnings")))

(define* (assert-refused #:key request kind (name "the request is refused"))
  "Assert that @var{request} comes back as an error of @var{kind}."
  (let* ((answer (answer request))
         (error (json-ref answer "error")))
    (assert-equal #:expect json-false #:got (json-ref answer "ok")
      #:name (format #f "~a: it is refused" name))
    (assert-equal #:expect kind #:got (json-ref error "kind")
      #:name (format #f "~a: as a ~a error" name kind))
    (assert-true (> (string-length (json-ref error "message")) 0)
      #:name (format #f "~a: with a sentence to read" name))))

;;; ===== The seam =====
;;;
;;; Everything above tests what the facade *answers*.  What follows tests what
;;; it is *allowed to be*: `src/sift/' is the library `bin/sift' installs, and
;;; it must not grow a single word about the browser -- no `hoot' feature, no
;;; `wasm', no comment explaining itself in terms of a tab.  A dependency that
;;; runs one way is a dependency a reader can trust, and these two tests are how
;;; the direction is kept rather than remembered.

(define browser-words
  '("hoot" "wasm" "webassembly" "browser"))

(define (browser-word-in text)
  "Return the first word in @var{browser-words} that @var{text} mentions, or #f."
  (let ((lower (string-downcase text)))
    (find (lambda (word) (string-contains lower word)) browser-words)))

(define (core-source-files directory)
  "Return every Scheme file under @var{directory}, recursively, sorted."
  (let loop ((pending (list directory)) (found '()))
    (if (null? pending)
      (sort found string<?)
      (let* ((here (car pending))
             (names (or (scandir here (lambda (name) (not (string-prefix? "." name))))
                      '()))
             (paths (map (lambda (name) (string-append here "/" name)) names)))
        (loop (append (filter (lambda (path) (eq? 'directory (stat:type (stat path))))
                              paths)
                      (cdr pending))
              (append (filter (lambda (path) (string-suffix? ".scm" path)) paths)
                      found))))))

(define (relative-to-root path)
  "Return @var{path} without the checkout's own prefix, for a readable failure."
  (let ((root (string-append (test-root) "/")))
    (if (string-prefix? root path) (substring path (string-length root)) path)))

(define (core-sources)
  "Return the files of the core library -- everything the CLI ships."
  (core-source-files (string-append (test-root) "/src/sift")))

(define (core-modules-used-by-facade)
  "Return the core modules @code{(sift web)} imports, as module names.

`(sift web)' is the whole of the browser's knowledge of sift, so this list is
the whole of the browser build's dependency on the core: six modules, and a
change to it is a change to what a Wasm build has to carry.  `(sift reader)`
is the sixth and it is there for one reason: `Format` asks the formatting
question and the lint question about one buffer, and asking them separately
reads that buffer twice.  The facade reads it once and hands the tree to both
halves, which is what `lint-ast` is for.  `(sift analysis)` is the last of
them, the buffer half of the language server, which is what lets a tab answer
a hover and a jump with the same code an editor beside a checkout gets."
  (filter (lambda (name) (eq? (car name) 'sift))
          (map module-name (module-uses (resolve-module '(sift web))))))

(define (module-name<? a b)
  (string<? (string-join (map symbol->string a) " ")
            (string-join (map symbol->string b) " ")))

;; The Guile libraries Hoot carries itself, so that a `(ice-9 ...)' import of
;; one of them needs no stand-in here.  Everything else the browser closure
;; imports has to appear in web/compat, which is what the test below says.
(define hoot-shipped-libraries
  '((ice-9 match) (ice-9 rdelim) (ice-9 regex) (ice-9 control) (ice-9 optargs)
    (ice-9 binary-ports) (ice-9 exceptions) (ice-9 i18n) (ice-9 atomic)))

(define (sift-modules-in-closure)
  "Return the names of the sift modules the browser build compiles.

`(sift web)' and everything it reaches through sift: the answer is walked by
name, so that a module reached twice is visited once and the walk never depends
on whether what a module exposes is a module object or an interface.

The walk stops at sift's own modules on purpose.  What `(guile)' imports for its
own implementation is Guile's business, and a list that included it would be
about the host rather than about sift."
  (let loop ((pending '((sift web))) (seen '()))
    (if (null? pending)
      (reverse seen)
      (let ((name (car pending)))
        (if (member name seen)
          (loop (cdr pending) seen)
          (loop (append (filter (lambda (used) (eq? (car used) 'sift))
                                (map module-name
                                     (module-uses (resolve-module name))))
                        (cdr pending))
                (cons name seen)))))))

(define (ice-9-libraries-in-closure)
  "Return the `(ice-9 ...)' libraries the browser build imports, once each.

This is the list web/compat has to answer for: every one of them is either a
library the target ships or a file in web/compat, and the test below fails by
name when a core module starts importing one that is neither."
  (delete-duplicates
   (sort (append-map (lambda (name)
                       (filter (lambda (used) (eq? (car used) 'ice-9))
                               (map module-name
                                    (module-uses (resolve-module name)))))
                     (sift-modules-in-closure))
         module-name<?)
   equal?))

(define (shimmed? name)
  "Return @code{#t} when web/compat carries a stand-in for the library @var{name}."
  (file-exists?
   (string-append (test-root) "/web/compat/"
                  (string-join (map symbol->string name) "/")
                  ".scm")))

;;; ===== The page, and the libraries a build finds =====
;;;
;;; Everything above tests what the facade *answers*.  What follows tests the
;;; three things around it that go wrong silently: a URL that points above the
;;; directory the page is served from, a URL that does not change when the build
;;; does, and a stand-in library that answers something other than the library
;;; it stands in for.

(define (web-file name)
  "Return the path of @var{name} in the browser directory."
  (string-append (test-root) "/web/" name))

(define (attribute-values attribute text)
  "Return every value of @var{attribute} in @var{text}, in the order written."
  (let ((pattern (make-regexp (string-append attribute "=\"([^\"]*)\""))))
    (let loop ((start 0) (found '()))
      (let ((match (regexp-exec pattern text start)))
        (if match
          (loop (match:end match 0) (cons (match:substring match 1) found))
          (reverse found))))))

(define (page-urls)
  "Return every URL the page names: a stylesheet, an icon, a script."
  (let ((text (slurp (web-file "index.html"))))
    (append (attribute-values "src" text) (attribute-values "href" text))))

(define (text-between text start-marker end-marker)
  "Return what @var{text} holds between @var{start-marker} and @var{end-marker}."
  (let* ((start (string-contains text start-marker))
         (end (and start
                (string-contains text end-marker
                                 (+ start (string-length start-marker))))))
    (and start end
      (substring text (+ start (string-length start-marker)) end))))

(define (page-dialects)
  "Return the dialects the page's selector offers, in the order it offers them."
  (attribute-values
   "value"
   (or (text-between (slurp (web-file "index.html"))
                     "<select id=\"dialect\"" "</select>")
     "")))

(define (matches pattern text)
  "Return every match of @var{pattern} in @var{text}, as strings."
  (let ((regexp (make-regexp pattern)))
    (let loop ((start 0) (found '()))
      (let ((match (regexp-exec regexp text start)))
        (if match
          (loop (match:end match 0) (cons (match:substring match 0) found))
          (reverse found))))))

(define (captures pattern text group)
  "Return group @var{group} of every match of @var{pattern} in @var{text}."
  (let ((regexp (make-regexp pattern)))
    (let loop ((start 0) (found '()))
      (let ((match (regexp-exec regexp text start)))
        (if match
          (loop (match:end match 0)
                (cons (or (match:substring match group) "") found))
          (reverse (filter (lambda (value) (not (string-null? value))) found)))))))

(define (facade-operations)
  "Return the operations @code{(sift web)} dispatches, read from its source.

Two shapes, because the facade answers two kinds of question: the operations
with a body of their own are a `(string=? op \"name\")' clause each, and the
buffer questions are the `question-ops' list."
  (let* ((text (slurp (string-append (test-root) "/web/sift/web.scm")))
         (direct (captures "\\(string=\\? op \"([A-Za-z]+)\"\\)" text 1))
         (questions (captures "\"([A-Za-z]+)\""
                              (or (text-between text "(define question-ops" ")")
                                "")
                              1)))
    (sort (delete-duplicates (append direct questions) string=?) string<?)))

(define (probed-operations)
  "Return the operations @code{web/probe.scm} asks the facade for."
  (sort (delete-duplicates
         (captures "\\(cons \"op\" \"([A-Za-z]+)\"\\)"
                   (slurp (string-append (test-root) "/web/probe.scm"))
                   1)
         string=?)
        string<?))

(define (declared-variables selector)
  "Return the variables @var{selector} declares in the stylesheet, once each.

A declaration is a name followed by a colon; a use is a name inside `var(...)'.
Only the first is asked for, which is why the pattern carries the colon."
  (let ((block (text-between (slurp (web-file "editor.css"))
                             (string-append selector " {")
                             "}")))
    (if block
      (delete-duplicates
       (map (lambda (declaration) (string-drop-right declaration 1))
            (matches "--[a-z0-9-]+:" block))
       string=?)
      '())))

(define dialect-names '("scheme" "racket" "elisp" "cl"))

(define (sample-of dialect)
  "Return the example the facade opens on in @var{dialect}."
  (field-of (result-of (asked (cons "op" "sample") (cons "dialect" dialect)))
            "source"))

;;; ===== The colour, as the page gets it =====
;;;
;;; The buffer is coloured by `web/highlight.js', which is JavaScript on purpose:
;;; colour is redrawn on every keystroke, and the reader in the wasm allocates
;;; four nodes per character, so asking it for the tokens of a six-kilobyte
;;; buffer is a keystroke nobody would type twice.  What a tokenizer written once
;;; for one dialect gets wrong is the interesting part -- the datum `#;' comments
;;; out, the block comment that nests, the `?(' that is a character, the `;' in a
;;; string -- so those are what these tests ask about, and node is how they ask.

(define (highlighter-kinds)
  "Return the token kinds `web/highlight.js' can produce, sorted.

Sorted so that a test can compare it with `token-kinds', which is sorted too: the
order in the file is the order a reader of the file wants, and the order here is
the order a comparison wants."
  (sort (captures "\"([a-z]+)\""
                  (or (text-between (slurp (web-file "highlight.js"))
                                    "export const tokenKinds = ["
                                    "];")
                    "")
                  1)
        string<?))

(define (colour-kind-names selector)
  "Return the token kinds @var{selector} declares a `--t-' colour for."
  (map (lambda (variable)
         (substring variable (string-length "--t-")))
       (filter (lambda (variable) (string-prefix? "--t-" variable))
               (declared-variables selector))))

(define (node-program)
  "Return the node on PATH, or @code{#f} when this machine has none.

A browser build's tests need a JavaScript engine to ask the browser's half, and
node is what `maak editors-check' already runs, so a machine without it is a
machine that skips these tests rather than one that fails them."
  (let* ((port (open-input-pipe "command -v node 2>/dev/null"))
         (line (read-line port)))
    (close-pipe port)
    (let ((path (and (string? line) (string-trim-both line))))
      (and path (not (string-null? path)) path))))

(define (tokens-in dialect text)
  "Return the tokens `web/highlight.js' makes of @var{text}, read as @var{dialect}.

The highlighter is a module with no DOM in it, which is why a test can import it:
node is handed a harness that reads the buffer from a file and prints the tokens
as JSON, so what comes back is what the page draws, not a second implementation
of it in Scheme.  Each token is @code{(kind . text)}, with @code{#f} for the
spacing between them."
  (with-temp-directory
    (lambda (directory)
      (let* ((sample (string-append directory "/sample.txt"))
             (harness (string-append directory "/harness.mjs"))
             (out-file (string-append directory "/tokens.json"))
             (err-file (string-append directory "/tokens.err")))
        (spit sample text)
        (spit harness
              (format #f
                      (string-append
                       "import { tokenize } from ~s;\n"
                       "import { readFileSync } from \"node:fs\";\n"
                       "const [dialect, path] = process.argv.slice(2);\n"
                       "process.stdout.write(\n"
                       "  JSON.stringify(tokenize(readFileSync(path, \"utf8\"), dialect)));\n")
                      (string-append "file://" (web-file "highlight.js"))))
        (let* ((command (format #f "~a ~a ~a ~a > ~a 2> ~a; echo $?"
                                (node-program) harness dialect sample out-file err-file))
               (status (call-with-input-string
                         (let ((port (open-input-pipe command)))
                           (let ((answer (read-line port)))
                             (close-pipe port)
                             (or answer "1")))
                         read)))
          ;; Asserted rather than raised, the way `answer-over-compat' does it: a
          ;; highlighter that did not run is a test that fails with node's own
          ;; complaint attached, not a suite that stops with a backtrace.
          (assert-equal #:expect 0 #:got status
            #:name (format #f "the highlighter runs under node (~a)" dialect))
          (map (lambda (token)
                 (cons (let ((kind (json-ref token "kind")))
                         (and (string? kind) kind))
                       (json-ref token "text")))
               (if (zero? status)
                 (vector->list (json-read (slurp out-file)))
                 '())))))))

(define (brackets-in dialect text offset)
  "Return the bracket offsets `web/highlight.js' pairs around the caret at OFFSET.

The same harness as `tokens-in', asking one question instead of many: what the
page underlines is the module's answer, so a test asks the module the page loads
rather than a second pairing written in Scheme -- a bracket matcher that agrees
with itself and not with the page is the kind of test that passes while the
reader sees nothing."
  (with-temp-directory
    (lambda (directory)
      (let* ((sample (string-append directory "/sample.txt"))
             (harness (string-append directory "/brackets.mjs"))
             (out-file (string-append directory "/brackets.json"))
             (err-file (string-append directory "/brackets.err")))
        (spit sample text)
        (spit harness
              (format #f
                      (string-append
                       "import { matchingBrackets } from ~s;\n"
                       "import { readFileSync } from \"node:fs\";\n"
                       "const [dialect, offset, path] = process.argv.slice(2);\n"
                       "process.stdout.write(JSON.stringify(\n"
                       "  matchingBrackets(readFileSync(path, \"utf8\"), Number(offset), dialect)));\n")
                      (string-append "file://" (web-file "highlight.js"))))
        (let* ((command (format #f "~a ~a ~a ~a ~a > ~a 2> ~a; echo $?"
                                (node-program) harness dialect offset sample
                                out-file err-file))
               (status (call-with-input-string
                         (let ((port (open-input-pipe command)))
                           (let ((answer (read-line port)))
                             (close-pipe port)
                             (or answer "1")))
                         read)))
          (assert-equal #:expect 0 #:got status
            #:name "the highlighter answers about a bracket under node")
          (if (zero? status)
            (vector->list (json-read (slurp out-file)))
            '()))))))

(define (token-kinds tokens)
  "Return the kinds of @var{tokens}, once each, sorted."
  (sort (delete-duplicates (filter-map car tokens) string=?) string<?))

(define (tokens-text tokens)
  "Return @var{tokens} as the text they were read from."
  (apply string-append (map cdr tokens)))

(define (compat-load-path directory)
  "Return the load path that puts the browser's SRFI-13 in front, as flags.

The browser build puts the whole of `web/compat' there, because every library the
target lacks needs a stand-in.  A test can put one file there: the other stand-ins
are written as R7RS libraries, which is what Hoot reads and Guile's default
language does not, so a Guile process can load the SRFI-13 stand-in and nothing
else of the directory.  That is enough to ask the question, which is whether the
thirteen procedures sift calls answer what Guile's answer."
  (append-map (lambda (where) (list "-L" where))
              (list (string-append directory "/compat")
                    (string-append (test-root) "/src")
                    (string-append (test-root) "/web"))))

(define (stand-in-answers expressions)
  "Return what the stand-in answers for @var{expressions}, one string each.

A process of its own and the same temporary `(srfi srfi-13)', for the reason
`answer-over-compat' needs them: in this one, `(srfi srfi-13)' is already
Guile's.  Each answer is printed with `write', so what comes back is compared
as the text of a value rather than as a value the reader has to know again."
  (let* ((directory (keep-temp-directory))
         (compat (string-append directory "/compat/srfi"))
         (script (string-append directory "/ask.scm"))
         ;; The answer files are outside `directory', and the directory is
         ;; removed here rather than by a `dynamic-wind': a cleanup that runs
         ;; while the shell is still reading the request is a cleanup that
         ;; takes the request with it.
         (out-file (unique-temp-path ".answers"))
         (err-file (unique-temp-path ".answers.err")))
    (when (and (getenv "SIFT_TEST_KEEP") (file-exists? directory))
      (remove-tree directory))
    (make-directories compat)
    (spit (string-append compat "/srfi-13.scm")
          (slurp (web-file "compat/srfi/srfi-13.scm")))
    (spit script
          (format #f "(use-modules (ice-9 format) (srfi srfi-13))~%~a"
                  (string-join
                   (map (lambda (expression)
                          (format #f "(write ~a) (newline)" expression))
                        expressions)
                   "\n")))
    (let* ((line (string-join (append (list guile-executable)
                                      (compat-load-path directory)
                                      (list "-s" script))
                              " "))
           (command (subprocess-command directory line out-file err-file))
           (status (call-with-input-string
                     (let ((port (open-input-pipe command)))
                       (let ((answer (read-line port)))
                         (close-pipe port)
                         (or answer "1")))
                     read)))
      (when (not (zero? status))
        (let ((said (if (file-exists? err-file)
                        (string-trim-both (slurp err-file))
                        "")))
          (when (file-exists? out-file) (delete-file out-file))
          (when (file-exists? err-file) (delete-file err-file))
          (unless (getenv "SIFT_TEST_KEEP") (remove-tree directory))
          (error "the stand-in did not load" said)))
      (let ((answer (string-split (string-trim-both (slurp out-file))
                                  #\newline)))
        (delete-file out-file)
        (when (file-exists? err-file) (delete-file err-file))
        (unless (getenv "SIFT_TEST_KEEP") (remove-tree directory))
        answer))))

(define (answer-over-compat request)
  "Return what @code{(sift web)} answers to @var{request}, over the stand-in.

A process of its own is the only way to ask: in this one, `(srfi srfi-13)' is
already Guile's, and a module is loaded once.  The script and the request are
files in a temporary directory, so nothing here depends on how a shell would
quote a JSON document.

The answer is compared with this process's, so what the test asserts is that the
stand-in and the library agree -- and a stand-in that answers differently is
exactly the bug that would reach a tab and no test."
  (let* ((directory (keep-temp-directory))
         (compat (string-append directory "/compat/srfi"))
         (request-file (string-append directory "/request.json"))
         (script (string-append directory "/ask.scm"))
         (out-file (unique-temp-path ".json"))
         (err-file (unique-temp-path ".json.err")))
    (when (and (getenv "SIFT_TEST_KEEP") (file-exists? directory))
      (remove-tree directory))
    (make-directories compat)
    (spit (string-append compat "/srfi-13.scm")
          (slurp (web-file "compat/srfi/srfi-13.scm")))
    (spit request-file request)
    (spit script
          (format #f "(use-modules (ice-9 textual-ports))~@
                      (use-modules (sift web))~@
                      (display (web-request (call-with-input-file ~s get-string-all)))~@
                      "
                  request-file))
    (let* ((line (string-join (append (list guile-executable)
                                      (compat-load-path directory)
                                      (list "-s" script))
                              " "))
           (command (subprocess-command directory line out-file err-file))
           (status (call-with-input-string
                     (let ((port (open-input-pipe command)))
                       (let ((answer (read-line port)))
                         (close-pipe port)
                         (or answer "1")))
                     read)))
      (let ((said (if (file-exists? err-file)
                      (string-trim-both (slurp err-file))
                      "")))
        (assert-equal #:expect 0 #:got status
          #:name (if (zero? status)
                   "the stand-in loads and answers"
                   (format #f "the stand-in loads and answers; it said: ~a"
                           said)))
        (assert-true (and (zero? status) (file-exists? out-file))
          #:name (format #f "the stand-in wrote an answer (status ~a~a): ~a"
                          status
                          (if (file-exists? out-file) "" ", no file")
                          said)))
      ;; A failed run has no answer file; the assertions above say why, and a
      ;; `slurp' of nothing would replace them with a system error.
      (let ((answer (and (file-exists? out-file) (slurp out-file))))
        (when (file-exists? out-file) (delete-file out-file))
        (when (file-exists? err-file) (delete-file err-file))
        (unless (getenv "SIFT_TEST_KEEP") (remove-tree directory))
        answer))))

;;; ===== The suite =====

(define (spec)
  (suite "the browser facade"

    ;; --- what it is ---------------------------------------------------

    (test "the version is sift's version"
      (assert-equal #:expect sift-version
        #:got (field-of (result-of (asked (cons "op" "version"))) "version")))

    (test "a request that is not JSON is an error, not an exception"
      (let* ((answer (json-read (web-request "not json at all")))
             (error (json-ref answer "error")))
        (assert-equal #:expect json-false #:got (json-ref answer "ok")
          #:name "it is refused")
        (assert-equal #:expect "request" #:got (json-ref error "kind")
          #:name "as a request error")))

    (test "a request with no op is a usage error"
      (assert-refused #:request (asked) #:kind "usage"
                      #:name "no op"))

    (test "an unknown op is a usage error"
      (assert-refused #:request (asked (cons "op" "reticulate")) #:kind "usage"
                      #:name "unknown op"))

    (test "an unknown dialect is a usage error"
      (assert-refused
       #:request (asked (cons "op" "lint") (cons "source" "(a)")
                        (cons "dialect" "klingon"))
       #:kind "usage" #:name "unknown dialect"))

    (test "a source that is not a string is a usage error"
      (assert-refused
       #:request (asked (cons "op" "lint") (cons "source" 42))
       #:kind "usage" #:name "a number for a source"))

    ;; --- formatting ---------------------------------------------------

    (test "format answers the formatted text"
      (assert-equal
        #:expect "(define (square x)\n  (* x x))\n"
        #:got (field-of (result-of (asked (cons "op" "format")
                                          (cons "source" "(define (square x)\n(* x x))\n")))
                        "source")
        #:name "the indentation is the formatter's"))

    (test "analyze answers both questions from one read"
      ;; the shape `Format' asks for: the text the buffer becomes, whether it
      ;; differs, and the findings -- in one answer, because a page that asks
      ;; them separately pays for the tree twice
      (let ((result (result-of (asked (cons "op" "analyze")
                                      (cons "source" "(define (square x)\n(* x x))\n")))))
        (assert-equal
          #:expect "(define (square x)\n  (* x x))\n"
          #:got (field-of result "source")
          #:name "the formatted buffer is there")
        (assert-equal
          #:expect json-true
          #:got (field-of result "changed")
          #:name "and the answer says it changed")
        (assert-equal
          #:expect (vector->list
                    (field-of (result-of (asked (cons "op" "lint")
                                                (cons "source" "(define (square x)\n(* x x))\n")))
                              "warnings"))
          #:got (vector->list (field-of result "warnings"))
          #:name "the findings are the ones a lint of the same buffer gives")))

    (test "analyze says a formatted buffer is unchanged, and still reports findings"
      (let ((result (result-of (asked (cons "op" "analyze")
                                      (cons "source" "(define (f x) 1)\n")))))
        (assert-equal #:expect json-false #:got (field-of result "changed")
          #:name "nothing to change")
        (assert-true (> (vector-length (field-of result "warnings")) 0)
          #:name "and the findings are not the formatter's business")))

    (test "analyze takes the severity and the rules a lint takes"
      (assert-equal
        #:expect 0
        #:got (vector-length
               (field-of (result-of (asked (cons "op" "analyze")
                                           (cons "source" "(define (f x)\n  (if a b))\n")
                                           (cons "severity" "error")))
                         "warnings"))
        #:name "a severity filters the findings")
      (assert-equal
        #:expect 1
        #:got (vector-length
               (field-of (result-of (asked (cons "op" "analyze")
                                           (cons "source" "(define (f x)\n  (if a b))\n")
                                           (cons "checkers" (vector "if-without-else"))))
                         "warnings"))
        #:name "and a rule list selects them"))

    (test "format says whether it changed anything"
      (assert-equal
        #:expect json-false
        #:got (field-of (result-of (asked (cons "op" "format")
                                          (cons "source" "(a)\n")))
                        "changed")
        #:name "a formatted buffer is not changed")
      (assert-equal
        #:expect json-true
        #:got (field-of (result-of (asked (cons "op" "format")
                                          (cons "source" "(a )\n")))
                        "changed")
        #:name "an unformatted buffer is"))

    (test "the dialect reaches the formatter"
      (assert-equal
        #:expect "(cond ((= x 1) (a)))\n"
        #:got (field-of (result-of (asked (cons "op" "format")
                                          (cons "source" "(cond ((= x 1) (a)))\n")
                                          (cons "dialect" "elisp")))
                        "source")
        #:name "Emacs Lisp keeps its parentheses")
      (assert-equal
        #:expect "(cond [(= x 1) (a)])\n"
        #:got (field-of (result-of (asked (cons "op" "format")
                                          (cons "source" "(cond ((= x 1) (a)))\n")
                                          (cons "dialect" "scheme")))
                        "source")
        #:name "Scheme writes its clauses with brackets")
      (assert-equal
        #:expect "#lang racket\n(match value\n  [(list a b) (+ a b)])\n"
        #:got (field-of (result-of (asked (cons "op" "format")
                                          (cons "source" "#lang racket\n(match value\n((list a b) (+ a b)))\n")
                                          (cons "dialect" "racket")))
                        "source")
        #:name "Racket keeps its `#lang` line and brackets its match clauses"))

    (test "the style reaches the formatter"
      (assert-equal
        #:expect "(define (f)\n  (a)\n)\n"
        #:got (field-of (result-of (asked (cons "op" "format")
                                          (cons "source" "(define (f)\n  (a))\n")
                                          (cons "style" "dangling")))
                        "source")
        #:name "dangling closers are their own line"))

    (test "a format of a broken file answers the error rather than throwing"
      (let ((warnings (warnings-of (asked (cons "op" "format")
                                          (cons "source" "(a\n")))))
        (assert-equal #:expect 1 #:got (length warnings)
          #:name "the reader's finding is in the answer")
        (assert-equal #:expect "error"
          #:got (field-of (car warnings) "severity")
          #:name "at error severity")))

    ;; --- linting ------------------------------------------------------

    (test "lint answers one finding with its rule, code and place"
      (let* ((warnings (warnings-of
                        (asked (cons "op" "lint")
                               (cons "source" "(define (f)\n  (if a b))\n"))))
             (finding (car warnings)))
        (assert-equal #:expect 1 #:got (length warnings) #:name "one finding")
        (assert-equal #:expect "if-without-else" #:got (field-of finding "rule")
          #:name "named")
        (assert-equal #:expect "SIFT012" #:got (field-of finding "code")
          #:name "coded")
        (assert-equal #:expect "warning" #:got (field-of finding "severity")
          #:name "with a severity")
        (assert-equal #:expect 2 #:got (field-of finding "line") #:name "on line 2")
        (assert-equal #:expect 4 #:got (field-of finding "column")
          #:name "at column 4")
        (assert-true (number? (field-of finding "from"))
          #:name "with a range to underline")
        (assert-equal #:expect json-true #:got (field-of finding "fixable")
          #:name "and the news that it can be fixed")))

    (test "the counts add up"
      (let ((counts (field-of (result-of (asked (cons "op" "lint")
                                                (cons "source" "(a")))
                              "counts")))
        (assert-equal #:expect 1 #:got (field-of counts "error")
          #:name "one error for the unterminated form")
        (assert-equal #:expect 0 #:got (field-of counts "warning")
          #:name "no warnings")))

    (test "severity filters what is reported"
      (assert-equal
        #:expect 0
        #:got (length (warnings-of (asked (cons "op" "lint")
                                          (cons "source" "(define (f) x)\n")
                                          (cons "severity" "error"))))
        #:name "an info finding is below an error threshold"))

    (test "checkers selects the rules to run"
      (let* ((request (asked (cons "op" "lint")
                             (cons "source" "(define (f)\n  (if a b))\n")
                             (cons "checkers" (vector "if-without-else"))))
             (warnings (warnings-of request)))
        (assert-equal #:expect 1 #:got (length warnings)
          #:name "only the rule that was asked for")
        (assert-equal #:expect "if-without-else"
          #:got (field-of (car warnings) "rule") #:name "which is the one")))

    (test "the suppression comments a file carries are honoured"
      (let ((warnings (warnings-of
                       (asked (cons "op" "lint")
                              (cons "source"
                                    ";; sift:disable-next-line if-without-else\n(if a b)\n")))))
        (assert-equal
          #:expect #f
          #:got (find (lambda (warning)
                        (equal? (field-of warning "rule") "if-without-else"))
                      warnings)
          #:name "a disabled rule says nothing")
        (assert-true (> (length warnings) 0)
          #:name "and the rules around it still speak")))

    (test "a project macro can be given its indentation"
      (assert-equal
        #:expect "(with-thing\n  (a)\n  (b))\n"
        #:got (field-of (result-of
                         (asked (cons "op" "format")
                                (cons "source" "(with-thing\n(a)\n(b))\n")
                                (cons "indentRules" (vector (vector "with-thing" 2)))))
                        "source")
        #:name "the rule from the request reached the formatter"))

    ;; --- fixing -------------------------------------------------------

    (test "fix applies the fixes and says how many"
      (let ((result (result-of (asked (cons "op" "fix")
                                      (cons "source" "(define (f) (let ((x 1)) x))\n")))))
        (assert-equal #:expect "(define (f) 1)\n" #:got (field-of result "source")
          #:name "the let with one binding folded away")
        (assert-true (> (field-of result "applied") 0)
          #:name "and it says how many fixes it made")
        (assert-equal #:expect json-true #:got (field-of result "changed")
          #:name "and that the buffer changed")))

    (test "fix on a formatted buffer changes nothing"
      (let ((result (result-of (asked (cons "op" "fix")
                                      (cons "source" "(define (f) 1)\n")))))
        (assert-equal #:expect json-false #:got (field-of result "changed")
          #:name "nothing to do")))

    ;; --- the catalogue ------------------------------------------------

    (test "the rules are listed with their codes and dialects"
      (let* ((result (result-of (asked (cons "op" "checkers"))))
             (checkers (vector->list (field-of result "checkers")))
             (finding (find (lambda (checker)
                              (equal? (field-of checker "name") "if-without-else"))
                            checkers)))
        (assert-equal #:expect (length (all-checkers)) #:got (length checkers)
          #:name "all of them")
        (assert-true (if finding #t #f)
          #:name "and the one we asked about is there")
        (assert-equal #:expect "SIFT012" #:got (field-of finding "code")
          #:name "with its code")
        (assert-equal #:expect "scheme"
          #:got (vector-ref (field-of finding "dialects") 0)
          #:name "its dialect")
        (assert-true (> (string-length (field-of finding "example")) 0)
          #:name "and an example to read")))

    (test "a rule that applies to every dialect lists them all"
      (let* ((checkers (vector->list (field-of (result-of (asked (cons "op" "checkers")))
                                               "checkers")))
             (tabs (find (lambda (checker) (equal? (field-of checker "name") "tabs"))
                         checkers)))
        (assert-equal #:expect 4 #:got (vector-length (field-of tabs "dialects"))
          #:name "symbol `all' is spelled out")))

    ;; --- the answers are portable -------------------------------------

    (test "the answer is JSON, and reads back"
      (let ((text (web-request "{\"op\":\"version\"}")))
        (assert-true (string? text) #:name "a string comes back")
        (assert-true (json-object? (json-read text))
          #:name "and it is a document sift can read again")))

    ;; --- the questions an editor asks --------------------------------

    (test "an expression is extracted to a let, and the buffer comes back"
      (let* ((source "(define (area w h)\n  (+ (* w h) 1))\n")
             (result (result-of (asked (cons "op" "extract")
                                       (cons "source" source)
                                       (cons "offset" 26)
                                       (cons "to" "let"))))
             (rewritten (field-of result "source")))
        (assert-equal #:expect json-true #:got (json-ref result "changed")
          #:name "the answer says the buffer moved")
        (assert-contains #:expect rewritten #:got "(let ((value (* w h))) (+ value 1))"
          #:name "the expression is bound where it was written")
        (assert-equal #:expect "(define (area w h)\n  (let ((value (* w h))) (+ value 1)))\n"
          #:got rewritten
          #:name "and the definition around it is intact")))

    (test "extracting where there is nothing to extract is a usage failure"
      (assert-refused #:kind "usage"
                      #:name "a definition is not an expression"
                      #:request (asked (cons "op" "extract")
                                       (cons "source" "(define (f) 1)\n")
                                       (cons "offset" 2))))

    (test "the outline names what the buffer defines"
      (let* ((result (result-of (asked (cons "op" "symbols")
                                       (cons "source" "(define (square x)\n  (* x x))\n"))))
             (symbols (vector->list (field-of result "symbols"))))
        (assert-equal #:expect 1 #:got (length symbols)
          #:name "one top-level form")
        (assert-equal #:expect "square" #:got (field-of (car symbols) "name")
          #:name "named after the definition")
        (assert-true (json-object? (field-of (car symbols) "range"))
          #:name "with a range to draw it at")))

    (test "a definition in the buffer is found"
      (let* ((result (result-of (asked (cons "op" "definition")
                                       (cons "source" "(define (square x) x)\n(square 3)\n")
                                       (cons "offset" 24))))
             (definitions (vector->list (field-of result "definitions"))))
        (assert-equal #:expect 1 #:got (length definitions)
          #:name "the one definition there is")
        (assert-equal #:expect 0
          #:got (field-of (field-of (field-of (car definitions) "range") "start") "line")
          #:name "on the line it is written on")))

    (test "a hover describes the symbol under the cursor"
      (let* ((result (result-of (asked (cons "op" "hover")
                                       (cons "source" "(define (square x) x)\n(square 3)\n")
                                       (cons "offset" 24))))
             (hover (field-of result "hover")))
        (assert-true (json-object? hover) #:name "there is an answer")
        (assert-true (json-object? (field-of hover "contents"))
          #:name "with contents the editor can draw")))

    (test "a hover where there is nothing to say answers null"
      (let ((result (result-of (asked (cons "op" "hover")
                                      (cons "source" "(define (square x) x)\n(\n")
                                      (cons "offset" 22)))))
        (assert-equal #:expect json-null #:got (field-of result "hover")
          #:name "no hover, and no error either")))

    (test "completion offers the names the buffer defines"
      (let* ((result (result-of (asked (cons "op" "completion")
                                       (cons "source" "(define (square x) x)\n(sq")
                                       (cons "offset" 25))))
             (items (vector->list (field-of result "items"))))
        (assert-equal #:expect "square" #:got (field-of (car items) "label")
          #:name "the name that starts with what is typed")))

    (test "the highlights tell a declaration from a use"
      (let* ((result (result-of (asked (cons "op" "highlight")
                                       (cons "source" "(define (square x) x)\n(square 3)\n")
                                       (cons "offset" 9))))
             (highlights (vector->list (field-of result "highlights"))))
        (assert-equal #:expect 2 #:got (length highlights)
          #:name "the declaration and the call")
        (assert-true (not (equal? (field-of (car highlights) "kind")
                                  (field-of (cadr highlights) "kind")))
          #:name "marked apart")))

    (test "inlay hints name the arguments a call passes"
      (let* ((result (result-of (asked (cons "op" "inlayHints")
                                       (cons "source"
                                             "(define (area width height) 0)\n(area 2 3)\n"))))
             (hints (vector->list (field-of result "hints"))))
        (assert-equal #:expect 2 #:got (length hints)
          #:name "one per positional argument")
        (assert-equal #:expect " width " #:got (field-of (car hints) "label")
          #:name "named by the formal list, with one space on each side")))

    (test "the references name every mention of the symbol"
      (let* ((result (result-of (asked (cons "op" "references")
                                       (cons "source"
                                             "(define (square x)\n  (* x x))\n(square 3)\n")
                                       (cons "offset" 9))))
             (places (vector->list (field-of result "references")))
             (lines (map (lambda (place)
                           (field-of (field-of place "range") "start"))
                         places)))
        (assert-equal #:expect 2 #:got (length places)
          #:name "the declaration and the call")
        (assert-equal #:expect '(0 2)
          #:got (map (lambda (start) (field-of start "line")) lines)
          #:name "on the lines they are written on")))

    (test "an option named the way sift.yaml names it reaches the checker"
      ;; `options' is the escape hatch: any member of a `sift.yaml' that has no
      ;; request member of its own travels here, under its configuration name.
      (let ((warnings (warnings-of
                       (asked (cons "op" "lint")
                              (cons "source" "(define (f) (a b))\n")
                              (cons "options"
                                    (json-object (cons "line-length" 10)))))))
        (assert-equal #:expect "line-length"
          #:got (field-of (car warnings) "rule")
          #:name "a setting in \"options\" is a setting the checkers read")))

    (test "excluding a rule leaves it out"
      (let* ((source "(define (f)\n  (if a b))\n")
             (rules-of
              (lambda (request)
                (map (lambda (warning) (field-of warning "rule"))
                     (warnings-of request))))
             (kept (rules-of (asked (cons "op" "lint") (cons "source" source))))
             (excluded (rules-of (asked (cons "op" "lint") (cons "source" source)
                                        (cons "excludeCheckers"
                                              (list->vector
                                               (list "if-without-else")))))))
        (assert-equal #:expect '("if-without-else") #:got kept
          #:name "the rule fires when nothing is excluded")
        (assert-equal #:expect '() #:got excluded
          #:name "and does not when it is")))

    ;; --- the examples the page opens on -------------------------------
    ;;
    ;; The page opens on an example, and switching the dialect switches it, so
    ;; that the buffer in front of a reader is written in the language they
    ;; chose.  The examples live in the facade rather than in `editor.js'
    ;; because this is the half of the page a test can read: what is asserted
    ;; below is that each one is formatted, has something to say, and is its
    ;; own dialect's.

    (test "every dialect has an example, and it is already formatted"
      (for-each
       (lambda (dialect)
         (assert-equal
           #:expect json-false
           #:got (field-of (result-of (asked (cons "op" "format")
                                             (cons "source" (sample-of dialect))
                                             (cons "dialect" dialect)))
                           "changed")
           #:name (format #f "the ~a example is a fixed point of format" dialect)))
       dialect-names))

    (test "every example has something to say"
      (for-each
       (lambda (dialect)
         (assert-true
           (> (length (warnings-of (asked (cons "op" "lint")
                                          (cons "source" (sample-of dialect))
                                          (cons "dialect" dialect))))
              0)
           #:name (format #f "the ~a example reports a finding" dialect)))
       dialect-names))

    (test "the four examples are four examples"
      (assert-equal #:expect 4
        #:got (length (delete-duplicates (map sample-of dialect-names) string=?))
        #:name "an example borrowed from another dialect teaches nothing"))

    ;; --- the colour, and the file it comes from -----------------------

    (test "every kind of token the page colours has a colour"
      ;; Two ways for this to rot: a kind the highlighter emits and the
      ;; stylesheet never colours, which is text the reader cannot see, and a
      ;; colour nothing emits, which is a rule that has been dead since it was
      ;; written.  Both themes are asked, because the light block is a second
      ;; set of every variable and forgetting one there is dark text on a dark
      ;; background rather than a failing build.
      (let ((kinds (highlighter-kinds)))
        (assert-equal #:expect 9 #:got (length kinds)
          #:name "the highlighter names the kinds it produces")
        (for-each
         (lambda (selector)
           (assert-equal #:expect '()
             #:got (lset-difference string=? kinds (colour-kind-names selector))
             #:name (format #f "every kind has a colour in ~a" selector))
           (assert-equal #:expect '()
             #:got (lset-difference string=? (colour-kind-names selector) kinds)
             #:name (format #f "and every colour in ~a is a kind" selector)))
         (list ":root" ":root[data-theme=\"light\"]"))
        (for-each
         (lambda (kind)
           ;; The rule is written with the braces aligned, so the question is
           ;; "is there a `.t-<kind>' rule", not "does it read exactly like the
           ;; one above it".
           (assert-true
             (if (regexp-exec (make-regexp (format #f "\\.t-~a[ \t]*\\{" kind))
                              (slurp (web-file "editor.css")))
               #t #f)
             #:name (format #f "the ~a token is what the spans are drawn with" kind)))
         kinds)))

    (test "the highlighter is loaded from beside the editor, with the build stamp"
      ;; Two properties, and the page is broken without either.  The highlighter
      ;; has to be fetched with the same stamp the editor was fetched with --
      ;; these files are served with a long cache, so a URL that does not change
      ;; is a module the browser keeps -- and it has to be fetched *lazily*, from
      ;; `import.meta.url': a static `import' that fails takes the whole module
      ;; with it, and one 404 during a deploy then leaves a page with no boot, no
      ;; buttons and a status bar saying "loading" for ever.
      (let ((editor (slurp (web-file "editor.js"))))
        (assert-equal #:expect '()
          #:got (captures "from \"([^\"]*)\"" editor 1)
          #:name "the editor has no static import to fail")
        (assert-true (if (string-contains editor "import(highlighterUrl)") #t #f)
          #:name "the highlighter is imported at run time")
        (assert-true
          (if (string-contains editor "new URL(\"highlight.js\" + new URL(import.meta.url).search")
            #t #f)
          #:name "with a URL built from the module's own, stamp and all")
        (assert-true (if (string-contains editor "escapeHtml(text)") #t #f)
          #:name "and the buffer is drawn as text when the module does not arrive"))
      (assert-true
        (if (string-contains (slurp (web-file "build.sh"))
                             "cp \"$here/highlight.js\" \"$dist/highlight.js\"")
          #t #f)
        #:name "the build puts the highlighter in the directory it serves"))

    (test "the highlighter keeps every character of a buffer"
      ;; The colour is drawn in a layer under the textarea, so a tokenizer that
      ;; drops or invents one character is a buffer whose colours sit a letter
      ;; away from the letters they describe.  The cases are the ones a
      ;; tokenizer gets wrong: a datum commented out by `#;', a block comment
      ;; that nests, a `?(' that is a character and not an unclosed list, an
      ;; unterminated string, and a `;' inside a string.
      (if (not (node-program))
        (assert-true #t #:name "node is not installed; skipped")
        (for-each
         (lambda (case)
           (let* ((dialect (car case))
                  (text (cadr case))
                  (tokens (tokens-in dialect text)))
             (assert-equal #:expect text #:got (tokens-text tokens)
               #:name (format #f "the ~a text of ~s comes back whole" dialect text))))
         (list
          (list "scheme" "#;(a b) (c)")
          (list "scheme" ";; a comment\n#| a #| b |# c |# (ok)")
          (list "scheme" "(list #\\( #\\) #\\space) ; tail")
          (list "scheme" "(display \"a \\\" b; c\")")
          (list "scheme" "(display \"never closed")
          (list "elisp" "(list ?\\( ?\\) ?a (string? x))")
          (list "cl" "(list #\\( #\\) #x1f 1.5d0 :key)")
          (list "racket" "#lang racket\n#(1 2 #t)")))))

    (test "the highlighter comments out one datum at a time"
      (if (not (node-program))
        (assert-true #t #:name "node is not installed; skipped")
        (let ((tokens (tokens-in "scheme" "#;(a b) (c)")))
          (assert-equal #:expect '("comment" "paren" "symbol" "paren")
            #:got (filter-map car tokens)
            #:name "the commented datum is one comment, and `(c)' is still code")
          (assert-equal #:expect "#;(a b)"
            #:got (cdr (car tokens))
            #:name "the comment covers exactly what `#;' comments out"))))

    (test "the bracket at the caret is paired with the one that closes it"
      ;; The page underlines a bracket and its partner, and the pair it underlines
      ;; is this answer: two offsets when the bracket has a partner, one when it
      ;; has none, none when the caret is not next to a bracket at all.
      (if (not (node-program))
        (assert-true #t #:name "node is not installed; skipped")
        (for-each
         (lambda (case)
           (let* ((dialect (car case))
                  (text (cadr case))
                  (offset (caddr case))
                  (expected (cadddr case)))
             (assert-equal #:expect expected #:got (brackets-in dialect text offset)
               #:name (format #f "~a at offset ~a of ~s" dialect offset text))))
         (list
          ;; the bracket the caret is in front of
          (list "scheme" "(a [b] c)" 3 '(3 5))
          ;; and the one it has just left: a caret past a `)' still asks about it
          (list "scheme" "(a)" 3 '(2 0))
          ;; a bracket with no partner says so, and says which one it is
          (list "scheme" "(a" 0 '(0))
          ;; a two-character bracket is asked about from its `#'
          (list "racket" "#lang racket\n#(1 2)" 13 '(14 18))
          ;; what the tokenizer calls text is not a bracket: a string, a comment,
          ;; a `#;' datum and a character literal hold one of each
          (list "scheme" "(list \"(\" 1)" 7 '())
          (list "scheme" ";; (\n(a)" 3 '())
          (list "scheme" "#;(a b) (c)" 1 '())
          (list "elisp" "(defun f () ?()" 13 '())))))

    (test "every example shows every kind of token the page colours"
      ;; The examples are the demonstration of the dialect *and* of the
      ;; colouring: a reader who opens the page should see a string, a character,
      ;; a number, a keyword and a quote in the language they picked.  This is
      ;; what keeps the four of them from drifting back into plain code.
      (if (not (node-program))
        (assert-true #t #:name "node is not installed; skipped")
        (for-each
         (lambda (dialect)
           (assert-equal #:expect (highlighter-kinds)
             #:got (token-kinds (tokens-in dialect (sample-of dialect)))
             #:name (format #f "the ~a example shows every kind of token" dialect)))
         dialect-names)))

    (test "a question without an offset is a usage error"
      (assert-refused #:request (asked (cons "op" "hover") (cons "source" "(a)"))
                      #:kind "usage" #:name "hover with no offset"))

    ;; --- the seam between the browser and the core --------------------

    (test "the core does not know the browser exists"
      (let ((offenders
             (filter-map
              (lambda (path)
                (let* ((text (slurp path))
                       (word (browser-word-in text)))
                  (and word (cons (relative-to-root path) word))))
              (core-sources))))
        (assert-equal #:expect '() #:got offenders
          #:name "no file under src/sift/ names the browser, Wasm or Hoot")))

    (test "the facade imports six core modules, and no more"
      (assert-equal
        #:expect '((sift analysis) (sift format) (sift json) (sift lint)
                   (sift reader) (sift records))
        #:got (sort (core-modules-used-by-facade) module-name<?)
        #:name "the browser build's dependency on the core is this list"))

    (test "every Guile library the browser build imports has a stand-in"
      (let ((unprovided (remove (lambda (name)
                                  (or (shimmed? name)
                                    (member name hoot-shipped-libraries)))
                                (ice-9-libraries-in-closure))))
        (assert-equal #:expect '() #:got unprovided
          #:name "web/compat covers what the closure imports and the target lacks")))

    ;; --- the page, and the directory it is served from -----------------

    ;; https://jointhefreeworld.org/sift/ is a directory beside a blog, not a
    ;; site of its own, and it is served with a long cache.  Two mistakes in a
    ;; page like that are invisible until a visitor makes them: a URL from `/'
    ;; is a 404 the moment the editor is not at the root, and a URL that does
    ;; not change when the build does is yesterday's editor, cached.

    (test "the page names no path from the root of the site"
      (let ((absolute (filter (lambda (url)
                                (or (string-prefix? "/" url)
                                  (string-contains url "://")))
                              (page-urls))))
        (assert-equal #:expect '() #:got absolute
          #:name "every URL is relative, so the editor works in a subdirectory")))

    (test "every URL the page names carries the build stamp"
      (assert-true (> (length (page-urls)) 0)
        #:name "the page names something")
      (let ((unstamped (remove (lambda (url)
                                 (string-contains url "__SIFT_BUILD__"))
                               (page-urls))))
        (assert-equal #:expect '() #:got unstamped
          #:name "a URL that does not change is a deploy a cache hides")))

    (test "the editor asks for the wasm beside itself"
      (let ((text (slurp (web-file "editor.js"))))
        (assert-true (if (string-contains text "import.meta.url") #t #f)
          #:name "the module's own URL is where sift.wasm is found")
        (assert-equal #:expect #f #:got (string-contains text "\"./sift.wasm\"")
          #:name "and not a path from wherever the page happens to be served")))

    (test "the probe asks every operation the facade answers"
      ;; `web/probe.scm' is what `maak web-check' runs in Hoot's own virtual
      ;; machine, and it is the only thing here that checks the browser build
      ;; *runs*: the module compiles either way, and a pass that miscompiles it
      ;; shows up as a trap on the first request that reaches the bad code.  An
      ;; operation added to the facade and not to the probe is an operation
      ;; nobody checks runs at all, which is why the two lists are compared --
      ;; with `checkers' excused, because the probe says why it cannot afford
      ;; to serialise the whole catalogue in an interpreter.
      (let ((probed (probed-operations))
            (answered (remove (lambda (op) (string=? op "checkers"))
                              (facade-operations))))
        (assert-true (> (length probed) 10)
          #:name "the probe asks more than a few operations")
        (assert-equal #:expect answered #:got probed
          #:name "every operation the facade answers is one the probe asks")))

    (test "the dialect selector offers dialects the facade answers"
      ;; The selector is the one place the page names a language, and the
      ;; examples are the one place it shows one.  A page whose selector offers
      ;; a dialect the facade does not read is a page that answers a usage error
      ;; to a click, which is why the list is read out of the page rather than
      ;; restated here.
      (let ((offered (page-dialects)))
        (assert-equal #:expect dialect-names #:got offered
          #:name "the page offers the four dialects, in the order sift reads them")
        (for-each
         (lambda (dialect)
           (assert-true (if (string->dialect dialect) #t #f)
             #:name (format #f "~a is a dialect sift reads" dialect))
           (assert-true (> (string-length (sample-of dialect)) 0)
             #:name (format #f "~a opens on an example" dialect)))
         offered)))

    (test "the light theme declares every colour the dark one does"
      ;; The light theme is the same stylesheet with a block of overrides, so a
      ;; variable the dark block declares and the light block forgets is a
      ;; colour left at its dark value -- unreadable text, and nothing that
      ;; fails until a reader turns the light on.  Font metrics are the only
      ;; things a theme does not own.
      (let* ((dark (declared-variables ":root"))
             (light (declared-variables ":root[data-theme=\"light\"]"))
             (metrics '("--mono" "--size" "--leading")))
        (assert-true (> (length dark) 0)
          #:name "the stylesheet declares its colours up front")
        (assert-equal #:expect '()
          #:got (lset-difference string=? dark (append light metrics))
          #:name "no colour is left to the dark theme alone")
        (assert-equal #:expect '()
          #:got (lset-difference string=? light dark)
          #:name "and the light theme declares nothing the dark one does not")))

    ;; --- the compatibility layer --------------------------------------

    (test "the browser's SRFI-13 is the stand-in web/compat carries"
      ;; Hoot has srfi-9, srfi-11 and srfi-14 and no SRFI-13, and Guile's own
      ;; srfi-13 is written with a `re-export' Hoot does not implement, so the
      ;; core's import of it is answered here or the build fails by name.
      (assert-true (shimmed? '(srfi srfi-13))
        #:name "web/compat/srfi/srfi-13.scm is what a browser build finds"))

    (test "the browser's SRFI-13 answers what Guile's does"
      (for-each
       (lambda (question)
         (let ((request (json-write question)))
           (assert-equal #:expect (web-request request)
             #:got (answer-over-compat request)
             #:name (format #f "the ~a answer is the same over the stand-in"
                            (field-of question "op")))))
       (list
        ;; a directive comment, which is trimmed and indexed, over a buffer that
        ;; is not formatted yet
        (asked (cons "op" "format")
               (cons "source"
                     ";; sift:disable-next-line if-without-else\n(define (square x)\n(* x x))\n"))
        ;; a rule that fires, so the answer carries the lint path
        (asked (cons "op" "lint")
               (cons "source" "(define (f)\n  (if a b))\n"))
        ;; and a fix run, which reads the buffers it writes
        (asked (cons "op" "fix")
               (cons "source" "(define (f) (let ((x 1)) x))\n")))))

    (test "the stand-in's two late additions answer what Guile's do"
      ;; `string-upcase' and `string-drop-right' are the two names the core uses
      ;; that neither R7RS nor Hoot's `(guile)' defines -- the first writes the
      ;; hex of a JSON escape, the second strips `.gz' before a dialect is
      ;; decided.  Neither is reachable through a request, so they are compared
      ;; where they are: in the stand-in's own process.
      (let ((questions
             `(("(string-upcase \"1b\")" . ,(string-upcase "1b"))
               ("(string-upcase \"a-z_0\")" . ,(string-upcase "a-z_0"))
               ("(string-drop-right \"notes.el.gz\" 3)"
                . ,(string-drop-right "notes.el.gz" 3))
               ("(string-drop-right \"no-extension\" 0)"
                . ,(string-drop-right "no-extension" 0)))))
        (assert-equal #:expect (map (lambda (question)
                                      (format #f "~s" (cdr question)))
                                    questions)
          #:got (stand-in-answers (map car questions))
          #:name "the stand-in and the library agree, answer for answer")))))
