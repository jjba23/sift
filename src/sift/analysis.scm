;; sift --- what a language server answers about a workspace
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; This is the half of `(sift lsp)' that is a function of a buffer, a cursor and
;; a set of indexed files: positions, documents, the workspace record,
;; definition, references, highlights, the outline, completion, rename, hover,
;; signature help and inlay hints.  The other half -- the JSON-RPC wire, the
;; server loop, the diagnostics, the code actions and the reading of a project
;; off a disk -- stayed there, and needs all of this.
;;
;; It is a module of its own because a second kind of caller exists: one that
;; holds a single buffer and no project at all.  Nothing here touches a file --
;; a workspace is filled by a scan the caller installs, an indexed file is
;; loaded by a loader the caller installs, and a build with neither answers
;; about what it was handed.  `(sift lsp)' installs both, because it has a
;; directory to read; a caller that has none installs nothing and passes an
;; empty workspace, and gets the same answers about the one buffer it has.
;;
;; The questions are the same questions either way, which is the point: an
;; editor in a tab and an editor beside a checkout get one implementation of
;; "where is this defined", not two that agree until they do not.

;;; Code:

(define-module (sift analysis)
  ;; Not declarative, for the reason the server is not: the record accessors
  ;; here are handed to `map' and kept beside the records they describe, and an
  ;; accessor from a declarative module is only inlinable, not a value.
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-9)
  #:use-module (srfi srfi-13)
  ;; R7RS's clock rather than `(guile)'s internal one: this module is compiled
  ;; by an implementation of `(guile)' that does not bind the second name, and
  ;; `current-jiffy' is the portable spelling of the same question.
  #:use-module (scheme time)
  #:use-module (ice-9 format)
  #:use-module (ice-9 atomic)
  #:use-module (sift records)
  #:use-module (sift reader)
  #:use-module (sift definitions)
  #:use-module (sift check base)
  #:use-module (sift checkers inference)
  #:use-module (sift strings)
  #:use-module (sift json)
  #:export (;; --- json members, shared with the server ---
            field

            ;; --- positions ---
            json-range
            make-deadline
            deadline-expired?
            position-of
            document-range
            index-of-text-position
            range-of-request
            client-version
            strip-uri
            dialect-of

            ;; --- documents ---
            <document>
            new-document
            document-uri
            document-text
            set-document-text!
            document-language-id
            document-version
            set-document-version!
            document-dialect
            document-published
            set-document-published!
            document-ast-of
            cache-document-ast!

            ;; --- the workspace ---
            <workspace>
            new-workspace
            workspace-index
            workspace-index-box
            workspace-status
            workspace-progress
            publish-workspace-index!
            workspace-root
            set-workspace-root!
            workspace-filter
            set-workspace-filter!
            workspace-files
            workspace-scanned?
            workspace-worker
            set-workspace-worker!
            <indexed-file>
            make-indexed-file
            indexed-file?
            indexed-file-path
            indexed-file-text
            indexed-file-dialect
            indexed-file-definitions
            indexed-file-names
            <index>
            index?
            empty-index
            index-of-files
            index-files
            index-names
            index-generation
            index-sites
            index-names-of
            index-texts
            workspace-definition-sites
            workspace-names
            open-paths
            open-buffer-path?
            path->uri
            percent-encode
            workspace-root-of

            ;; --- what an editor asks ---
            ast-of-text
            form-start
            form-end
            definition-sites
            symbol-at-index
            lsp-definition
            lsp-references
            lsp-document-highlights
            lsp-document-symbols
            workspace-symbols
            completion-items
            rename-edit
            text-document-of
            workspace-edit
            valid-symbol-name?
            symbol-hover
            lsp-signature-help
            lsp-inlay-hints
            extract-actions
            inline-actions

            ;; --- the standard library, filled by whoever has one ---
            current-stdlib
            current-stdlib-names))

;;; ===== The wire =====
;;;
;;; The one piece of the server's vocabulary that the answers are written in: a
;;; JSON object member.  It lives here because the answers are objects, and the
;;; server takes it from here rather than keeping a second copy.

(define (field name value)
  "Return the JSON object member @var{name} with @var{value}."
  (cons name value))

;;; ===== Positions =====
;;;
;;; LSP counts lines from zero and columns in UTF-16 code units.  Neither is
;;; what a Scheme string counts, so both are computed here from the character
;;; index the reader gave a warning: one walk of the text, and a character
;;; above U+FFFF counts as the two code units it is.

(define (utf16-width character)
  (if (> (char->integer character) #xFFFF) 2 1))

(define (position-of text index)
  "Return @code{(line . column)} for the character @var{index} of @var{text}."
  (let ((limit (min (max index 0) (string-length text))))
    (let loop ((i 0) (line 0) (column 0))
      (if (>= i limit)
        (cons line column)
        (let ((c (string-ref text i)))
          (if (char=? c #\newline)
            (loop (+ i 1) (+ line 1) 0)
            (loop (+ i 1) line (+ column (utf16-width c)))))))))

(define (index-of-position text line column)
  "Return the character index of @var{line} and @var{column} in @var{text}."
  (let loop ((i 0) (current-line 0) (current-column 0))
    (cond
      [(>= i (string-length text)) i]
      [(and (= current-line line) (>= current-column column)) i]
      [else
        (let ((c (string-ref text i)))
          (if (char=? c #\newline)
            (loop (+ i 1) (+ current-line 1) 0)
            (loop (+ i 1) current-line (+ current-column (utf16-width c)))))])))

(define (json-position text index)
  (let ((position (position-of text index)))
    (json-object
     (field "line" (car position))
     (field "character" (cdr position)))))

(define (json-range text start end)
  "Return the LSP range from @var{start} to @var{end} in @var{text}."
  (json-object
   (field "start" (json-position text start))
   (field "end" (json-position text end))))

(define (index-of-text-position text position)
  "Return the character index of an LSP @var{position} in @var{text}."
  (index-of-position text
                     (json-ref position "line" 0)
                     (json-ref position "character" 0)))

(define (range-of-request text params)
  "Return @code{(start . end)} character indices for a request's range."
  (let ((range (json-ref params "range" (json-object))))
    (cons (index-of-text-position text (json-ref range "start" (json-object)))
          (index-of-text-position text (json-ref range "end" (json-object))))))

(define (document-range text)
  "Return the range that covers all of @var{text}."
  (cons 0 (string-length text)))

;;; ===== Documents =====
;;;
;;; One record per open buffer.  The language identifier the client sent is
;;; kept, because `scheme', `racket', `emacs-lisp' and `lisp' are four dialects
;;; to sift and one of them has three spellings.

(define-record-type <document>
  (make-document uri text language-id version dialect published ast)
  document?
  (uri document-uri)
  (text document-text document-text-set!)
  (language-id document-language-id)
  (version document-version set-document-version!)
  (dialect document-dialect)
  ;; what the editor was last told, and about which text, as
  ;; `(diagnostics . text)' -- see `publish!' for why the text is kept beside
  ;; the findings rather than the findings alone
  (published document-published set-document-published!)
  ;; `(text . ast)', or #f: the parse of the buffer as a value a request can
  ;; take without reading the buffer again.  A request that finds a parse of
  ;; other text here does not parse the buffer to replace it -- the slower
  ;; answer to a jump is a stale one, and the editor is told so instead.
  (ast document-ast-box))

(define (new-document uri text language-id version dialect)
  "Return a document about which nothing has been published yet."
  (make-document uri text language-id version dialect #f (make-atomic-box #f)))

(define (set-document-text! document text)
  "Replace the text of @var{document}, dropping the parse of the old text."
  (document-text-set! document text)
  (atomic-box-set! (document-ast-box document) #f))

(define (cache-document-ast! document text ast)
  "Remember @var{ast} as the parse of @var{text} for @var{document}."
  (atomic-box-set! (document-ast-box document) (cons text ast)))

(define (document-ast-of document)
  "Return the parse of @var{document}'s current text, or @code{#f}.

The answer is @code{#f} when the buffer has changed since it was parsed: the
caller then answers from the index, or says it cannot answer yet, rather than
reading a file-sized buffer on the path an editor waits on."
  (let ((cached (atomic-box-ref (document-ast-box document))))
    (and cached
      (string=? (car cached) (document-text document))
      (cdr cached))))

(define (client-version value)
  "Return @var{value} as a document version, or @code{#f} when it is not one.

The protocol says a version is an integer, and a client that sends a JSON
@code{null} -- or a string, or nothing at all -- is a client sift should keep
answering rather than one whose document is stored under a version no
comparison can use."
  (and (number? value) value))

(define (dialect-of language-id uri)
  "Return the dialect a buffer is read as.

The client's language identifier is the first word; the file's own extension
answers when the identifier is something sift has never seen -- and when it is
not a string at all, which is what a client that has no language for the file
sends.  A server that raised here would have no document to answer about for
the rest of the session."
  (or (and (string? language-id) (string->dialect language-id))
    (and (string? uri) (detect-dialect #:file (strip-uri uri)))
    'scheme))

(define (strip-uri uri)
  "Return the file path a @code{file:} URI names, or @var{uri} unchanged."
  (if (string-prefix? "file://" uri)
    (uri-decode (substring uri 7))
    uri))

(define (uri-decode text)
  "Return @var{text} with @code{%XX} escapes decoded, which is what a path in
a URI is."
  (let ((out (open-output-string)))
    (let loop ((i 0))
      (if (>= i (string-length text))
        (get-output-string out)
        (let ((c (string-ref text i)))
          (if (and (char=? c #\%) (< (+ i 3) (string-length text)))
            (begin
              (display (integer->char
                        (string->number (substring text (+ i 1) (+ i 3)) 16))
                       out)
              (loop (+ i 3)))
            (begin (display c out) (loop (+ i 1)))))))))

;;; ===== The workspace =====
;;;
;;; Go to definition is a question about more than one file: a function used
;;; in a buffer is usually defined in a file that is not open, and a server
;;; that only looked at the buffer would answer "not here" to half the
;;; questions an editor asks.  So the files under the workspace root are read
;;; once, lazily, on the first request that needs them: their definitions are
;;; what a jump, an outline and a rename all need, and keeping them out of the
;;; buffer being typed keeps the cost at one read per file per session.
;;;
;;; A buffer the editor holds is the authority on its own text, so the index is
;;; only asked about files the editor is not showing -- which is what makes a
;;; jump from an unsaved buffer to an unsaved buffer work.

(define-record-type <workspace>
  (make-workspace root filter index status done total scanned? worker)
  workspace?
  (root workspace-root set-workspace-root!)
  (filter workspace-filter set-workspace-filter!)
  ;; the indexer thread and its queue, which `(sift index)' owns: the record
  ;; here decides what a workspace *is*, and that module owns how it is built
  (worker workspace-worker set-workspace-worker!)
  ;; The index is one value, replaced whole: a reader takes the pointer in one
  ;; step and never sees a half-built table, because the writer builds the
  ;; next one outside every lock and publishes it with an atomic store.
  (index workspace-index-box)
  (status workspace-status-box)
  (done workspace-done-box)
  (total workspace-total-box)
  (scanned? workspace-scanned? set-workspace-scanned!))

(define* (new-workspace #:optional (filter #f))
  "Return an empty workspace, with @var{filter} for the globs a project names.

A workspace starts with no root and nothing in it.  `(sift index)' fills it
from a directory in a thread of its own; a caller that has no directory reads
the empty index and answers about the buffers it was given."
  (make-workspace #f filter (make-atomic-box empty-index)
                  (make-atomic-box 'uninitialized)
                  (make-atomic-box 0) (make-atomic-box 0) #f #f))

(define (workspace-index workspace)
  "Return the workspace's index as it is now, without waiting for a scan."
  (atomic-box-ref (workspace-index-box workspace)))

(define (workspace-status workspace)
  "Return the index's state: `uninitialized', `scanning', `indexing' or `ready'."
  (atomic-box-ref (workspace-status-box workspace)))

(define (workspace-progress workspace)
  "Return @code{(status done total)} for the index of @var{workspace}."
  (list (workspace-status workspace)
        (atomic-box-ref (workspace-done-box workspace))
        (atomic-box-ref (workspace-total-box workspace))))

(define (publish-workspace-index! workspace index status done total)
  "Publish @var{index} as the workspace's own, and say how far the scan is."
  (atomic-box-set! (workspace-done-box workspace) done)
  (atomic-box-set! (workspace-total-box workspace) total)
  (atomic-box-set! (workspace-status-box workspace) status)
  (when (eq? status 'ready)
    (set-workspace-scanned! workspace #t))
  (atomic-box-set! (workspace-index-box workspace) index))

(define-record-type <indexed-file>
  (make-indexed-file path text dialect definitions names)
  indexed-file?
  (path indexed-file-path)
  ;; #f for an entry the cache remembered without reading: the names are
  ;; known and the text is not, which answers completion and says nothing
  ;; about a jump rather than making one wait for a read.
  (text indexed-file-text)
  (dialect indexed-file-dialect)
  (definitions indexed-file-definitions)
  (names indexed-file-names))

;;; ===== The index =====
;;;
;;; An index is a value: the files it holds by path, the same files by the name
;;; they define, and a generation that changes when either does.  Writing one
;;; never mutates the one a reader has, so a reader takes the current value in
;;; one atomic read and the writer can take as long as the project needs.

(define-record-type <index>
  (make-index files names generation)
  index?
  (files index-files)
  (names index-names)
  (generation index-generation))

(define empty-index (make-index (make-hash-table) (make-hash-table) 0))

(define (index-of-files entries generation)
  "Return an index holding @var{entries}, with @var{generation} as its own."
  (let ((files (make-hash-table)) (names (make-hash-table)))
    (for-each
     (lambda (entry)
       (hash-set! files (indexed-file-path entry) entry)
       (for-each (lambda (name)
                   (hash-set! names name
                              (cons entry (hash-ref names name '()))))
                 (indexed-file-names entry)))
     entries)
    (make-index files names generation)))

;;; An open buffer and the file it was read from are two copies of one text,
;;; and the buffer is the one the reader is looking at: it may be edited, and
;;; the file may be a save behind it.  So every answer the index would give is
;;; given without the paths the editor holds a buffer for -- a jump that
;;; offered both would offer one definition twice, at two lines, and a file
;;; rename would send two edits over the same range, which an editor may refuse
;;; whole.

(define (open-paths documents)
  "Return the file paths the editor holds a buffer for, as a hash table.

A buffer that is not a file -- an editor's scratch document -- names no path
and is left out; nothing in the index is about it."
  (let ((paths (make-hash-table)))
    (hash-for-each
     (lambda (uri document)
       (when (string-prefix? "file://" uri)
         (hash-set! paths (strip-uri uri) #t)))
     documents)
    paths))

(define (open-buffer-path? open path)
  "Return @code{#t} when an open buffer answers for @var{path} instead."
  (and open (hash-ref open path)))

(define* (index-sites index name dialect #:key (open #f) (package #f))
  "Return @code{(uri text definition)} for @var{name}'s file-level definitions.

Only the files whose remembered names include @var{name} are looked at, and a
file the cache did not read is not read here: a jump is answered from the
snapshot, or not at all until the indexer has the file.  That is what keeps
the answer to a request independent of the size of the project.

@var{open} is the paths the editor holds a buffer for, and they are not
answered from here: the buffer is the authority on its own text.  @var{package},
when given, keeps only the definitions written in that package."
  (let ((sites '()))
    (for-each
     (lambda (entry)
       (when (and (eq? dialect (indexed-file-dialect entry))
               (indexed-file-definitions entry)
               (not (open-buffer-path? open (indexed-file-path entry))))
         (for-each
          (lambda (definition)
            (when (and (not (definition-scope definition))
                    (string=? name (definition-name definition))
                    (or (not package)
                      (equal? package (definition-package definition))))
              (set! sites
                    (cons (list (path->uri (indexed-file-path entry))
                                (indexed-file-text entry) definition)
                          sites))))
          (indexed-file-definitions entry))))
     (hash-ref (index-names index) name '()))
    (reverse sites)))

(define* (index-names-of index dialect #:key (open #f))
  "Return the names the indexed files define in @var{dialect}, without repeats.

A name only an open buffer still defines is not a name the index has, so
@var{open} takes those files out of the answer."
  (let ((names '()))
    (hash-for-each
     (lambda (name entries)
       (when (any (lambda (entry)
                    (and (eq? dialect (indexed-file-dialect entry))
                      (not (open-buffer-path? open (indexed-file-path entry)))))
                  entries)
         (set! names (cons name names))))
     (index-names index))
    (reverse names)))

(define* (index-texts index dialect except-uri #:key (open #f))
  "Return @code{(uri text)} for the indexed files read in @var{dialect}.

@var{except-uri} is the buffer the question came from, and @var{open} the
paths the editor holds a buffer for: their text is the buffer's, not this
copy's."
  (let ((texts '()))
    (hash-for-each
     (lambda (path entry)
       (let ((uri (path->uri path)))
         (when (and (indexed-file-text entry)
                 (eq? dialect (indexed-file-dialect entry))
                 (not (string=? uri except-uri))
                 (not (open-buffer-path? open path)))
           (set! texts (cons (list uri (indexed-file-text entry)) texts)))))
     (index-files index))
    (reverse texts)))

;;; The *standard library* is the third place a name can be defined, after the
;;; buffer and the project, and it is the one thing here that no caller can
;;; find by itself: it lives wherever the dialect's implementation was
;;; installed, and reading it is a question about this machine rather than
;;; about the code being edited.  So it arrives as a procedure too, and the
;;; answer to "nothing installed" is the empty list -- a jump that does not
;;; leave the project, which is the answer sift gave before there was one.

(define current-stdlib
  (make-parameter
   (lambda (dialect name)
     "Return the places @var{dialect}'s standard library defines @var{name}."
     '())))

(define current-stdlib-names
  (make-parameter
   (lambda (dialect prefix)
     "Return the names @var{dialect}'s standard library offers, matching PREFIX."
     '())))

(define (path->uri path)
  "Return the @code{file:} URI that names @var{path}."
  (format #f "file://~a" (percent-encode path)))

(define (percent-encode text)
  "Return @var{text} with everything outside the URI path alphabet escaped."
  (call-with-output-string
    (lambda (out)
      (string-for-each
       (lambda (character)
         (if (or (char-alphabetic? character) (char-numeric? character)
               (memv character '(#\/ #\- #\_ #\. #\~ #\+)))
           (display character out)
           (let ((hex (string-upcase (number->string (char->integer character) 16))))
             (display #\% out)
             (when (< (string-length hex) 2) (display #\0 out))
             (display hex out))))
       text))))

;;; A workspace is an index and, at the caller's option, a way to fill it.  The
;;; server fills it from a directory; a caller with no directory to read hands
;;; over an empty one, and every answer is about the buffers it was given.

(define (workspace-files workspace)
  "Return the files of the current index, by path."
  (index-files (workspace-index workspace)))

(define* (workspace-definition-sites workspace name dialect #:key (open #f) (package #f))
  "Return @code{(uri text definition)} for every file-level definition of @var{name}."
  (index-sites (workspace-index workspace) name dialect
               #:open open #:package package))

(define* (workspace-names workspace dialect #:key (open #f))
  "Return the names the workspace defines in @var{dialect}, without repeats."
  (index-names-of (workspace-index workspace) dialect #:open open))

(define* (document-definition-sites documents name dialect except-uri
                                    #:key (package #f))
  "Return open buffers that define @var{name}, skipping @var{except-uri}.

A buffer is read from the parse it already has.  One that has none -- it was
opened and never parsed, or the text changed under the parse -- is skipped
rather than parsed here: the lint worker fills that parse in a moment, and the
answer to a jump is allowed to be partial until it does.  @var{package}, when
given, keeps only one package's definition of the name."
  (let ((sites '()))
    (hash-for-each
     (lambda (uri document)
       (when (and (not (string=? uri except-uri))
               (eq? (document-dialect document) dialect))
         (let ((ast (document-ast-of document)))
           (when ast
             (for-each
              (lambda (definition)
                (set! sites
                      (cons (list uri (document-text document) definition) sites)))
              (filter (lambda (definition)
                        (not (definition-scope definition)))
                      (definitions-by-name ast name #:package package)))))))
     documents)
    (reverse sites)))

(define (ast-of-text text dialect)
  "Return the AST of @var{text}, read as @var{dialect}."
  (call-with-values
    (lambda () (read-source #:source text #:dialect dialect))
    (lambda (ast errors) ast)))

(define (now-in-jiffies)
  "Return the clock the deadlines are measured with, in jiffies.

R7RS's `(scheme time)' rather than `get-internal-real-time', because this module
is also compiled by an implementation whose `(guile)' does not bind the second
name: a deadline that exists on one implementation and not the other is a core
that does not build for both.  `current-jiffy' is the portable spelling of the
same question, and every implementation sift runs on answers it."
  (current-jiffy))

(define (make-deadline milliseconds)
  "Return a moment @var{milliseconds} from now, or @code{#f} for no limit.

A request that must answer within a bound checks the clock between the steps
that can take a while.  Threads cannot be interrupted safely here, so the
bound is kept by not starting work that would pass it, which is why every loop
that can be long takes a deadline."
  (and milliseconds
    (+ (now-in-jiffies)
       (quotient (* milliseconds (jiffies-per-second)) 1000))))

(define (deadline-expired? deadline)
  "Return @code{#t} when @var{deadline} has passed."
  (and deadline (>= (now-in-jiffies) deadline)))

(define (symbol-at-index text index)
  "Return the Lisp name around @var{index} in @var{text}, or @code{#f}.

This is the answer to a jump when the buffer has no parse of its current text:
reading the name under the cursor needs no tree, and the name is the whole of
what the index is asked about."
  (let* ((length (string-length text))
         (at (min (max index 0) length))
         (start (let loop ((i at))
                  (if (and (> i 0) (symbol-character? (string-ref text (- i 1))))
                    (loop (- i 1))
                    i)))
         (end (let loop ((i at))
                (if (and (< i length) (symbol-character? (string-ref text i)))
                  (loop (+ i 1))
                  i))))
    (and (> end start) (substring text start end))))

(define (form-start node) (source-location-index (node-start node)))
(define (form-end node) (source-location-index (node-end node)))

;;; ===== Navigation =====
;;;
;;; Each answer is a function of the text, the cursor and the project, and none
;;; of them is cached: a jump computed from the buffer the editor has is right
;;; even when the buffer is unsaved, which is the state a jump is asked for
;;; most often.  The order is always the same, and it is the order a reader
;;; would look in: what is in scope here, then this file, then the project.

(define (definition-location uri text definition)
  (json-object
   (field "uri" uri)
   (field "range" (json-range text (definition-index definition)
                              (definition-end definition)))))

(define (type-like-definition? definition)
  "Return @code{#t} when @var{definition} is a class, structure or type.

A class is named in value position and usually quoted -- `(make-instance
'point)' -- so its mentions live under a quote, which a rename of a variable
must not enter."
  (and definition
    (memq (definition-kind definition) '(class struct type))))

(define* (definition-sites-in ast workspace documents uri text dialect index
                              #:key deadline)
  "Return every place the symbol at @var{index} is defined, in the project.

The AST is passed in rather than read here, because a request that asks the
same question about many positions -- inlay hints ask it once per call in the
range the editor is showing -- must parse the buffer once, not once per
question.

The order is the order a lookup goes in: what is in scope here, then the file's
own definitions, then the buffers the editor is showing, then the project, and
last the standard library -- which is the largest of them and the one a project
is most entitled to shadow with a definition of its own."
  (let ((local (resolve-definition ast index)))
    (cond
      [local (list (list uri text local))]
      [else
        (let ((name (resolve-name ast index))
              (package (symbol-package-at ast index)))
          (if (not name)
            '()
            (append (document-definition-sites documents name dialect uri
                                               #:package package)
                    (workspace-definition-sites
                     workspace name dialect
                     #:open (open-paths documents) #:package package)
                    (if (deadline-expired? deadline) '()
                      ((current-stdlib) dialect name)))))])))

(define* (definition-sites workspace documents uri text dialect index
                           #:key deadline)
  "Return every place the symbol at @var{index} is defined, in the project.

The parse the buffer already has is used when it is the parse of its current
text.  When it is not, the answer is the one the index can give about the name
under the cursor: a jump never replaces a stale parse, because the read that
would replace it is the read an editor waits on.  A caller that keeps no
documents at all -- the web editor answers about one buffer and nothing else --
has no parse to reuse and no index to fall back on, so the buffer is read here."
  (let* ((document (hash-ref documents uri #f))
         (ast (if document
                (document-ast-of document)
                (ast-of-text text dialect))))
    (if ast
      (definition-sites-in ast workspace documents uri text dialect index
                           #:deadline deadline)
      (let ((name (symbol-at-index text index)))
        (if (not name)
          '()
          (append (document-definition-sites documents name dialect uri)
                  (workspace-definition-sites
                   workspace name dialect #:open (open-paths documents))
                  (if (deadline-expired? deadline) '()
                    ((current-stdlib) dialect name))))))))

(define* (lsp-definition workspace documents uri text dialect index #:key deadline)
  "Return the locations the symbol at @var{index} is defined at, as an array."
  (list->vector
   (map (lambda (site)
          (definition-location (car site) (cadr site) (caddr site)))
        (definition-sites workspace documents uri text dialect index
                          #:deadline deadline))))

(define (project-texts workspace documents uri text dialect)
  "Return @code{(uri text)} for the buffer, the other buffers and the project."
  (let ((sites (list (list uri text))))
    (hash-for-each
     (lambda (other-uri document)
       (when (and (not (string=? other-uri uri))
               (eq? (document-dialect document) dialect))
         (set! sites (cons (list other-uri (document-text document)) sites))))
     documents)
    (append (reverse sites)
            (index-texts (workspace-index workspace) dialect uri
                         #:open (open-paths documents)))))

(define (reference-location uri text node)
  "Return the JSON location of one mention of a name."
  (json-object
   (field "uri" uri)
   (field "range" (json-range text (form-start node) (form-end node)))))

(define* (lsp-references workspace documents uri text dialect index
                         #:key (include-declaration #t) deadline)
  "Return every location in the project that mentions the symbol at @var{index}.

A name bound by a form is not a name the project has: `(let ((x 1)) x)' makes
an `x' that has nothing to do with the `x' of the file next door, and answering
with every `x' in the project would be answering a question nobody asked.  So a
mention of a binding is looked for inside the form that binds it, and a mention
of anything else is looked for in the project, which is where a definition
lives."
  (let* ((document (hash-ref documents uri #f))
         (ast (and document (document-ast-of document)))
         (name (or (and ast (resolve-name ast index))
                 (symbol-at-index text index)))
         (definition (and ast name (resolve-definition ast index)))
         (scope (and definition (definition-scope definition)))
         (package (or (and definition (definition-package definition))
                    (and ast (symbol-package-at ast index)))))
    (cond
      [(not name) (vector)]
      [scope
        (let ((start (form-start scope))
              (end (form-end scope)))
          (list->vector
           (filter-map
            (lambda (node)
              (and (<= start (form-start node))
                (< (form-start node) end)
                (or include-declaration
                  (not (eq? node (definition-node definition))))
                (reference-location uri text node)))
            (occurrences-of ast name))))]
      [else
        (let ((locations '()))
          (for-each
           (lambda (site)
             (unless (deadline-expired? deadline)
               (let* ((site-uri (car site))
                      (site-text (cadr site))
                      (site-document (hash-ref documents site-uri #f))
                      (site-ast (or (and site-document
                                      (document-ast-of site-document))
                                  (ast-of-text site-text dialect)))
                      (declarations
                       (map (lambda (candidate) (definition-index candidate))
                            (definitions-by-name site-ast name #:package package))))
                 (for-each
                  (lambda (node)
                    (unless (and (not include-declaration)
                              (memv (form-start node) declarations))
                      (set! locations
                            (cons (reference-location site-uri site-text node)
                                  locations))))
                  (occurrences-of site-ast name #:package package
                                  #:quoted-names? (type-like-definition? definition))))))
           (project-texts workspace documents uri text dialect))
          (list->vector (reverse locations)))])))

(define (lsp-document-highlights text dialect index)
  "Return every mention of the symbol at @var{index} in @var{text}."
  (let* ((ast (ast-of-text text dialect))
         (name (resolve-name ast index))
         (definition (and name (resolve-definition ast index)))
         (package (or (and definition (definition-package definition))
                    (symbol-package-at ast index))))
    (if (not name)
      (vector)
      (let ((declarations
             (map (lambda (candidate) (definition-index candidate))
                  (definitions-by-name ast name #:package package))))
        (list->vector
         (map (lambda (node)
                (json-object
                 (field "range" (json-range text (form-start node) (form-end node)))
                 ;; 2 is a read, 3 a write: the declaration is where the name
                 ;; is written, and its mentions are where it is read.
                 (field "kind" (if (memv (form-start node) declarations) 3 2))))
              (occurrences-of ast name #:package package
                              #:quoted-names? (type-like-definition? definition))))))))

(define (symbol-detail definition text)
  "Return the first line of a definition's form, as an outline shows it."
  (let* ((form (definition-form definition))
         (start (form-start form))
         (end (min (form-end form) (string-length text)))
         (snippet (substring text start end))
         (first-line (string-trim-both (car (string-split snippet #\newline)))))
    (if (> (string-length first-line) 120)
      (string-append (substring first-line 0 119) "…")
      first-line)))

(define (document-symbol-of entry text)
  "Return one outline entry, with the definitions nested inside it."
  (let ((definition (car entry))
        (children (cdr entry)))
    (json-object
     (field "name" (definition-name definition))
     (field "detail" (symbol-detail definition text))
     (field "kind" (symbol-kind (definition-kind definition)))
     (field "range" (json-range text (form-start (definition-form definition))
                                (form-end (definition-form definition))))
     (field "selectionRange" (json-range text (definition-index definition)
                                         (definition-end definition)))
     (field "children"
            (list->vector
             (map (lambda (child) (document-symbol-of child text)) children))))))

(define* (lsp-document-symbols text #:key (dialect 'scheme))
  "Return the outline of @var{text}: every definition, nested."
  (list->vector
   (map (lambda (entry) (document-symbol-of entry text))
        (document-symbol-tree (ast-of-text text dialect)))))

(define (symbol-character? character)
  "Return @code{#t} for a character a Lisp name can be made of."
  (or (char-alphabetic? character)
    (char-numeric? character)
    (memv character '(#\- #\_ #\? #\! #\* #\+ #\/ #\< #\> #\= #\: #\#))))

(define (symbol-prefix-at text index)
  "Return the name being typed before @var{index}, or the empty string.

A completion is almost always asked for in the middle of a half-written name,
and the name is the most specific thing the client and the server both know:
it says which of the project's names the reader is reaching for."
  (let loop ((at (min index (string-length text))) (characters '()))
    (if (or (<= at 0) (not (symbol-character? (string-ref text (- at 1)))))
      (list->string characters)
      (loop (- at 1) (cons (string-ref text (- at 1)) characters)))))

(define (completion-rank name prefix local?)
  "Return a sort key for @var{name} given what is being typed.

Three things decide, in this order: whether the name starts with what is
typed, then whether it is defined in the buffer the reader is in, then the
name itself.  A prefix match is what a reader is almost always asking for, and
a name in this file is nearer than one in a file they cannot see.  Nothing is
inferred and nothing is hidden: a name that does not match at all is still
offered, last, because the client may be completing something sift cannot see
the start of."
  (let ((downcased (string-downcase name))
        (needle (string-downcase prefix)))
    (format #f "~a~a~a"
            (cond
              [(string-null? needle) 1]
              [(string-prefix? needle downcased) 0]
              [(string-find downcased needle) 1]
              [else 2])
            (if local? 0 1)
            name)))

(define (completion-items workspace documents uri text dialect index)
  "Return the names the buffer and the project define, as ranked items."
  (let* ((local (filter (lambda (definition) (not (definition-scope definition)))
                        (parse-definitions (ast-of-text text dialect))))
         (prefix (symbol-prefix-at text index))
         (kinds (make-hash-table))
         (names '()))
    (define (add name kind local?)
      (unless (hash-ref kinds name)
        (hash-set! kinds name (cons (completion-kind kind) local?)))
      (unless (member name names) (set! names (cons name names))))
    (for-each (lambda (definition)
                (add (definition-name definition) (definition-kind definition) #t))
              local)
    (hash-for-each
     (lambda (other-uri document)
       (when (and (not (string=? other-uri uri))
               (eq? (document-dialect document) dialect))
         (let ((ast (document-ast-of document)))
           (when ast
             (for-each (lambda (definition)
                         (add (definition-name definition)
                              (definition-kind definition) #f))
                       (filter (lambda (definition)
                                 (not (definition-scope definition)))
                               (parse-definitions ast)))))))
     documents)
    (for-each (lambda (name) (add name 'variable #f))
              (workspace-names workspace dialect #:open (open-paths documents)))
    ;; The standard library is offered last and only for what is being typed: a
    ;; library holds twenty thousand names on a machine with one of each
    ;; installed, and a list that long is not a completion, it is a directory.
    (for-each (lambda (entry) (add (car entry) (cdr entry) #f))
              ((current-stdlib-names) dialect prefix))
    (list->vector
     (map (lambda (entry)
            (let* ((name (cdr entry))
                   (kind (car (hash-ref kinds name))))
              (json-object (field "label" name)
                           (field "kind" kind)
                           (field "sortText" (car entry)))))
          (sort (map (lambda (name)
                       (cons (completion-rank name prefix
                                              (cdr (hash-ref kinds name)))
                             name))
                     names)
                (lambda (a b) (string<? (car a) (car b))))))))

(define (workspace-symbols workspace documents query dialect)
  "Return the definitions whose name contains @var{query}, as `workspace/symbol'.

@var{dialect} @code{#f} means every dialect, which is what the request means:
`workspace/symbol' names no buffer to take a language from."
  (let ((needle (string-downcase query))
        (entries '())
        (open (open-paths documents)))
    (define (consider uri text definition)
      (let ((name (definition-name definition)))
        (when (string-find (string-downcase name) needle)
          (set! entries
                (cons (json-object
                       (field "name" name)
                       (field "kind" (symbol-kind (definition-kind definition)))
                       (field "location" (definition-location uri text definition)))
                      entries)))))
    (hash-for-each
     (lambda (uri document)
       (when (or (not dialect) (eq? (document-dialect document) dialect))
         (let ((ast (document-ast-of document)))
           (when ast
             (for-each (lambda (definition)
                         (unless (definition-scope definition)
                           (consider uri (document-text document) definition)))
                       (parse-definitions ast))))))
     documents)
    (hash-for-each
     (lambda (path entry)
       (when (and (or (not dialect) (eq? (indexed-file-dialect entry) dialect))
               (indexed-file-definitions entry)
               (not (open-buffer-path? open path)))
         (for-each (lambda (definition)
                     (unless (definition-scope definition)
                       (consider (path->uri path) (indexed-file-text entry)
                                 definition)))
                   (indexed-file-definitions entry))))
     (index-files (workspace-index workspace)))
    (list->vector (reverse entries))))

(define (valid-symbol-name? name)
  "Return @code{#t} when @var{name} can be written as a Lisp symbol."
  (and (string? name)
    (not (string-null? name))
    (and (every-char (lambda (character)
                       (not (or (char-whitespace? character)
                              (memv character
                                    '(#\( #\) #\[ #\] #\{ #\} #\" #\' #\` #\, #\; #\| #\#)))))
                     name)
      #t)))

(define (text-document-of uri version)
  "Return the `textDocument' of a workspace edit, with a version when known.

An edit that names the version it was computed from is applied only while the
buffer still is that version, which is the difference between renaming a
symbol and renaming whatever is in that spot now."
  (if (and version (number? version))
    (json-object (field "uri" uri) (field "version" version))
    (json-object (field "uri" uri))))

(define (workspace-edit uri version text start end replacement)
  "Return a `WorkspaceEdit' replacing @var{start}..@var{end} of @var{text}."
  (json-object
   (field "documentChanges"
          (vector
           (json-object
            (field "textDocument" (text-document-of uri version))
            (field "edits"
                   (vector
                    (json-object
                     (field "range" (json-range text start end))
                     (field "newText" replacement)))))))))

(define* (rename-edit workspace documents uri text dialect index new-name
                      #:key (version #f))
  "Return a @code{WorkspaceEdit} renaming the symbol at @var{index} everywhere.

A name bound by a form is renamed inside the form that binds it: the `x' of
one `let' is not the `x' of the next, and a project-wide rename of a
parameter would rewrite code the reader never pointed at.  A file-level
definition has no such scope and is renamed across the project.

The buffer the rename started in carries the version it was computed from, so
an editor will not apply the edit over typing that arrived in the meantime."
  (let* ((ast (ast-of-text text dialect))
         (name (resolve-name ast index))
         (definition (and name (resolve-definition ast index)))
         (scope (and definition (definition-scope definition)))
         (package (or (and definition (definition-package definition))
                    (symbol-package-at ast index))))
    (if (not name)
      (json-object (field "documentChanges" (vector)))
      (let ((changes '()))
        (define (add-change site-uri site-text nodes site-version)
          (when (pair? nodes)
            (set! changes
                  (cons (json-object
                         (field "textDocument"
                                (text-document-of site-uri site-version))
                         (field "edits"
                                (list->vector
                                 (map (lambda (node)
                                        (json-object
                                         (field "range"
                                                (json-range site-text
                                                            (form-start node)
                                                            (form-end node)))
                                         (field "newText" new-name)))
                                      nodes))))
                        changes))))
        (if scope
          (let ((start (form-start scope))
                (end (form-end scope)))
            (add-change uri text
                        (filter (lambda (node)
                                  (and (<= start (form-start node))
                                    (< (form-start node) end)))
                                (occurrences-of ast name))
                        version))
          (for-each
           (lambda (site)
             (let ((site-uri (car site))
                   (site-text (cadr site)))
               (add-change site-uri site-text
                           (occurrences-of (ast-of-text site-text dialect) name
                                           #:package package
                                           #:quoted-names? (type-like-definition? definition))
                           (and version (string=? site-uri uri) version))))
           (project-texts workspace documents uri text dialect)))
        (json-object (field "documentChanges" (list->vector (reverse changes))))))))

(define (comment-text line)
  "Return @var{line} without its comment semicolons and the space after them."
  (let loop ((chars (string->list (string-trim-both line))))
    (if (and (pair? chars) (char=? (car chars) #\;))
      (loop (cdr chars))
      (string-trim (list->string chars)))))

(define (leading-comment text index)
  "Return the comment block that ends just above the line at @var{index}.

A Lisp has documented a value with the comment above it for as long as it has
had values, and a procedure that carries no docstring is often described there
too.  The block is the run of comment lines immediately above, and a blank
line ends it: a comment separated by a blank line is about something else."
  (let ((lines (string-split
                (substring text 0 (min index (string-length text)))
                #\newline)))
    (let loop ((rest (reverse (drop-right lines 1))) (found '()))
      (cond
        [(null? rest) (and (pair? found) (string-join found "\n"))]
        [else
          (let ((line (car rest)))
            (cond
              [(string-null? (string-trim-both line))
               (and (pair? found) (string-join found "\n"))]
              [(string-prefix? ";" (string-trim-both line))
               (loop (cdr rest) (cons (comment-text line) found))]
              [else (and (pair? found) (string-join found "\n"))]))]))))

(define (definition-documentation text definition)
  "Return what documents @var{definition}: its docstring, or the comment above it."
  (let ((docstring (definition-docstring definition)))
    (or (and docstring (documentation-text docstring))
      (and (definition-form definition)
        (leading-comment text (form-start (definition-form definition)))))))

(define (symbol-hover text dialect definition)
  "Return the hover that describes a definition rather than a rule.

A procedure is described by what it takes as well as by what it is: the form
is what the outline shows, and the sentence beside it is the same reading of
the parameter list the arity rule makes, so a hover and a finding cannot
disagree about how many arguments a definition wants."
  (let* ((dialect-name (symbol->string dialect))
         (signature (and (memq (definition-kind definition) '(function method))
                      (definition-form definition)
                      (form-signature (definition-form definition))))
         (summary (and signature
                    (arity-summary (cons (car signature) (cadr signature))
                                   dialect))))
    (json-object
     (field "contents"
            (json-object
             (field "kind" "markdown")
             (field "value"
                    (format #f "**~a** — ~a~%~%```~a~%~a~%```~@[~%~%~a~]~@[~%~%~a~]"
                            (definition-name definition)
                            (definition-kind definition)
                            dialect-name
                            (symbol-detail definition text)
                            summary
                            (definition-documentation text definition))))))))

(define (documentation-text text)
  "Return a docstring without the quotes the reader kept around it."
  (if (and (string? text) (>= (string-length text) 2)
        (char=? (string-ref text 0) #\")
        (char=? (string-ref text (- (string-length text) 1)) #\"))
    (substring text 1 (- (string-length text) 1))
    text))

(define (call-at ast index)
  "Return the nearest form whose head is a symbol and whose arguments hold
@var{index}, or @code{#f}.

That is what a signature is about: the cursor is inside the arguments of a
call, not on its name and not in the file around it.  The ancestors come
innermost first, so the answer is the first one that qualifies."
  (call-with-values (lambda () (node-path-at ast index))
    (lambda (node ancestors)
      ;; The node the cursor is in is a candidate too: when it is the form's
      ;; own last character -- the space before `)' -- there is no child to
      ;; descend into, and the form is the whole path.
      (find (lambda (candidate)
              (and (node-list? candidate)
                (let ((head (node-head candidate)))
                  (and head (node-atom? head)
                    (< (source-location-index (node-end head)) index)))))
            (cons node ancestors)))))

(define (argument-index form index)
  "Return how many arguments of @var{form} end before @var{index}.

An argument that is complete is an argument the reader has finished, so the
number of them is the index of the one the cursor is in -- including one past
the last, when the reader is starting a new argument, which is the protocol's
way of saying \"the next one\"."
  (let loop ((elements (cdr (node-elements form))) (count 0))
    (cond
      [(null? elements) count]
      [(and (node-data? (car elements))
         (<= (source-location-index (node-end (car elements))) index))
       (loop (cdr elements) (+ count 1))]
      [else count])))

(define (parameter-label parameter text dialect)
  "Return one parameter as a signature writes it.

A keyword is spelled the way the dialect spells one, because that is the word
a caller types: `#:height' in Guile and in Racket, `:height' in Common Lisp."
  (let ((kind (car parameter))
        (node (cdr parameter)))
    (case kind
      [(key)
       (string-append (if (memq dialect '(scheme racket)) "#:" ":")
                      (symbol->string (or (and (node-atom? node) (atom-symbol node))
                                        'key)))]
      [else
        (cond
          [(not node) ""]
          [(node-atom? node) (node-value node)]
          [else (substring text (form-start node)
                           (min (form-end node) (string-length text)))])])))

(define (parameter-position parameters name)
  "Return where the keyword called @var{name} is written, or 0."
  (or (list-index (lambda (parameter)
                    (and (eq? (car parameter) 'key)
                      (let ((node (cdr parameter)))
                        (and (node-atom? node)
                          (equal? (atom-symbol node) name)))))
                  parameters)
    0))

(define (active-parameter call index parameters)
  "Return which parameter of @var{call} the cursor at @var{index} is writing.

An argument the cursor has not left yet is the one being written; a keyword
places it at that keyword's own parameter, which is what makes the editor
underline `#:height' while its value is typed rather than the first argument."
  (let loop ((rest (form-arguments call)) (position 0))
    (cond
      [(null? rest)
       (if (pair? parameters) (max 0 (min position (- (length parameters) 1))) 0)]
      [(keyword-node? (car rest))
       (let ((keyword (car rest))
             (value (and (pair? (cdr rest)) (cadr rest))))
         (cond
           [(<= index (form-end keyword))
            (parameter-position parameters (atom-symbol keyword))]
           [(and value (<= index (form-end value)))
            (parameter-position parameters (atom-symbol keyword))]
           [else (loop (cddr rest) position)]))]
      [(<= index (form-end (car rest)))
       (and (pair? parameters) (min position (- (length parameters) 1)))]
      [else (loop (cdr rest) (+ position 1))])))

(define (signature-sites ast workspace documents uri text dialect index)
  "Return the definitions of the symbol at @var{index}, looking here last.

A call in the buffer being edited usually names a definition that is in it, and
the buffer may never have been saved: the other buffers and the workspace index
are the wrong places to look first and the wrong places to look only."
  (let ((sites (definition-sites workspace documents uri text dialect index)))
    (or (and (pair? sites) sites)
      (let ((name (resolve-name ast index)))
        (let ((local (and name (top-level-definition
                                ast name
                                #:package (symbol-package-at ast index)))))
          (and local (list (list uri text local))))))))

(define* (lsp-signature-help workspace documents uri text dialect index)
  "Return the signature of the call the cursor is in, or @code{#f}.

The signature is the one sift can know: the definition's parameter list, read
the way the arity rule reads it, so the editor shows the keyword names, the
optional and rest parameters, and which of them is being written.  A procedure
from a library sift cannot read has no signature here, and answering with an
invented one would be worse than answering nothing."
  (let* ((ast (ast-of-text text dialect))
         (call (or (call-at ast index)
                 ;; A call that takes nothing has no argument for the cursor
                 ;; to be in, which is exactly the call whose signature a
                 ;; reader most wants to be shown.
                 (call-with-values (lambda () (form-at ast index))
                   (lambda (node ancestors)
                     (let ((form (cond
                                   [(and node (node-list? node)) node]
                                   [(and node (pair? ancestors))
                                    (car ancestors)]
                                   [else #f])))
                       (and form (node-list? form)
                         (let ((head (node-head form)))
                           (and head (node-atom? head)
                             (eq? (node-atom-type head) 'symbol)
                             (null? (form-arguments form))
                             form)))))))))
    (and call
      (let ((head (node-head call)))
        (let* ((sites (signature-sites ast workspace documents uri text dialect
                                       (source-location-index (node-start head))))
               (site (and (pair? sites) (car sites)))
               (definition (and site (caddr site)))
               (definition-text (and site (cadr site)))
               (signature (and definition (definition-form definition)
                            (form-signature (definition-form definition))))
               (parameters (and signature (caddr signature))))
          (and signature (list? parameters)
            (let* ((name (definition-name definition))
                   (labels (map (lambda (parameter)
                                  (parameter-label parameter definition-text dialect))
                                parameters))
                   (label (if (null? labels)
                            (format #f "(~a)" name)
                            (format #f "(~a ~a)" name (string-join labels " "))))
                   (arity (cons (car signature) (cadr signature)))
                   (summary (arity-summary arity dialect))
                   (documentation (documentation-text
                                   (definition-docstring definition))))
              (json-object
               (field "signatures"
                      (vector
                       (json-object
                        (field "label" label)
                        (field "parameters"
                               (list->vector
                                (map (lambda (parameter-text)
                                       (json-object (field "label" parameter-text)))
                                     labels)))
                        (field "documentation"
                               (json-object
                                (field "kind" "markdown")
                                (field "value"
                                       (if (string? documentation)
                                         documentation
                                         summary)))))))
               (field "activeSignature" 0)
               (field "activeParameter" (active-parameter call index parameters))))))))))

(define (workspace-root-of params)
  "Return the directory an `initialize' request says the workspace is under."
  (let* ((folders (json-ref params "workspaceFolders" #f))
         (first (and (vector? folders) (> (vector-length folders) 0)
                  (vector-ref folders 0)))
         (uri (or (and first (json-ref first "uri" #f))
                (json-ref params "rootUri" #f))))
    (cond
      [(and (string? uri) (string-prefix? "file://" uri)) (strip-uri uri)]
      [else
        (let ((path (json-ref params "rootPath" #f)))
          (and (string? path) (not (string-null? path)) path))])))

;;; ===== Refactors =====
;;;
;;; Two extractions, and both are the same three steps: find the expression the
;;; cursor is in, name it, and write the name where the expression was.  What
;;; differs is where the expression goes -- into a `let' binding around the
;;; form that held it, or into a procedure beside the definition it came from.
;;;
;;; A refactor that has to be told what to call things is a refactor nobody
;;; runs, so the name is read from the expression: the operator of a call names
;;; what it computes, and the fallback names anything that does not.  A name
;;; the document already uses is not reused -- `area' becomes `area-2' -- so an
;;; extraction cannot shadow the procedure the call came from.

(define (form-at ast index)
  "Return two values: the innermost form of @var{ast} holding @var{index}, and
its ancestors, nearest first."
  (define (inside? node)
    (and (<= (form-start node) index)
      (< index (max (form-start node) (form-end node)))))
  (define (descend node ancestors)
    (let ((child (find (lambda (candidate)
                         (and (node-data? candidate) (inside? candidate)))
                       (if (node-list? node) (node-elements node) '()))))
      (if child
        (descend child (cons node ancestors))
        (values node ancestors))))
  (let loop ((nodes ast))
    (cond
      [(null? nodes) (values #f '())]
      [(and (node-data? (car nodes)) (inside? (car nodes)))
       (descend (car nodes) '())]
      [else (loop (cdr nodes))])))

(define (expression-at ast index)
  "Return two values: the expression a request at @var{index} is about, and
its ancestors.

An atom is an expression, but the head of a call is not what a reader means by
\"this expression\": `(compute-area w h)' with the cursor on `compute-area' is
a request about the call, so the call is what an extraction works on."
  (call-with-values (lambda () (form-at ast index))
    (lambda (node ancestors)
      (if (and node (pair? ancestors)
            (eq? node (node-head (car ancestors))))
        (values (car ancestors) (cdr ancestors))
        (values node ancestors)))))

(define (symbol-names node)
  "Return every symbol @var{node} writes, in source order."
  (cond
    [(not node) '()]
    [(node-atom? node)
     (if (eq? (node-atom-type node) 'symbol) (list (node-value node)) '())]
    [(node-list? node) (append-map symbol-names (node-elements node))]
    [(node-prefix? node) (symbol-names (node-child node))]
    [else '()]))

(define (document-names ast)
  "Return every symbol the document writes, for choosing a name nobody uses."
  (delete-duplicates (append-map symbol-names (filter node-data? ast))))

(define (parameter-names-of form)
  "Return the names a definition form binds as parameters."
  (filter-map (lambda (node)
                (and (node-atom? node)
                  (eq? (node-atom-type node) 'symbol)
                  (node-value node)))
              (and form (definition-formals form))))

(define (let-names-of form)
  "Return the names a `let' form binds, or @code{'()}."
  (let ((arguments (form-arguments form)))
    (and (pair? arguments)
      (let* ((named (and (node-atom? (car arguments)) (pair? (cdr arguments))))
             (bindings (if named (cadr arguments) (car arguments))))
        (and (node-list? bindings)
          (filter-map (lambda (binding)
                        (and (node-list? binding)
                          (let ((head (node-head binding)))
                            (and head (node-atom? head) (node-value head)))))
                      (node-elements bindings)))))))

(define (enclosing-names ancestors)
  "Return the names the forms around an expression bind.

A parameter or a `let' variable is what an expression can be pulled out of and
still need: everything else it mentions is either defined at the top level --
still in scope for a procedure written beside it -- or bound inside the
expression itself, and so not an argument."
  (delete-duplicates
   (append-map
    (lambda (ancestor)
      (cond
        [(not (node-list? ancestor)) '()]
        [(memq (node-head-name ancestor) '(let let* letrec letrec*))
         (or (let-names-of ancestor) '())]
        [(definition-form? ancestor)
         (append-map parameter-names-of (parse-definitions (list ancestor)))]
        [else '()]))
    ancestors)))

(define (free-names node ancestors)
  "Return the names @var{node} uses that an enclosing form binds."
  (let ((enclosing (enclosing-names ancestors)))
    (delete-duplicates
     (filter (lambda (name) (member name enclosing)) (symbol-names node)))))

(define (name-from-form node fallback)
  "Return the name an expression suggests, or @var{fallback}.

`(compute-area w h)' computes an area, and `compute-area' is the name a reader
would have chosen; `(* w h)' suggests nothing a variable should be called, so
the fallback is used instead of `*'."
  (let* ((head (and (node-list? node) (node-head node)))
         (syntax (member (and head (node-atom? head) (node-value head))
                         '("lambda" "let" "let*" "letrec" "if" "cond" "begin"
                           "when" "unless" "and" "or" "define" "set!" "quote"
                           "case" "do" "named-lambda")))
         (text (cond
                 [(and head (node-atom? head) (not syntax)
                    (eq? (node-atom-type head) 'symbol)) (node-value head)]
                 [(and (node-atom? node)
                    (eq? (node-atom-type node) 'symbol)) (node-value node)]
                 [else ""]))
         (clean (list->string
                 (filter (lambda (character)
                           (or (char-alphabetic? character)
                             (char-numeric? character)
                             (char=? character #\-)))
                         (string->list (or text ""))))))
    (if (and (positive? (string-length clean))
          (char-alphabetic? (string-ref clean 0)))
      clean
      fallback)))

(define (fresh-name base used)
  "Return @var{base}, or the first `base-N' that is not in @var{used}."
  (if (not (member base used))
    base
    (let loop ((counter 2))
      (let ((candidate (format #f "~a-~a" base counter)))
        (if (member candidate used) (loop (+ counter 1)) candidate)))))

(define (wrapped-line text)
  "Return @var{text} with every line but the first indented by two spaces."
  (string-join (string-split text #\newline) "\n  "))

(define (list-headed? node)
  "Return @code{#t} when @var{node} is a list whose first datum is a list.

That is the shape of a binding list, a `cond' clause and a `let' clause -- a
sequence of forms rather than a call -- and it is what tells a binding
`(x (g y))' apart from the call it holds."
  (and (node-list? node)
    (let ((head (node-head node)))
      (and head (node-list? head)))))

(define (wrappable-parent node ancestors)
  "Return the nearest form around @var{node} that a `let' can wrap, or #f.

A binding list and a formal list are not expressions: in
`(let ((x (g y))) x)' the expression `(g y)' sits inside the binding list
`((x (g y)))', and wrapping that list would write
`(let ((v (g y))) ((x v)))', which is not a program.  The walk climbs to the
enclosing form instead, so the binding goes around the `let' that holds it."
  (let loop ((node node) (rest ancestors))
    (let ((parent (and (pair? rest) (car rest))))
      (cond
        [(not parent) #f]
        [(and (formals-holder? parent) (eq? (formals-of-form parent) node))
         (loop parent (cdr rest))]
        [(or (list-headed? parent)
           (and (pair? (cdr rest)) (list-headed? (cadr rest))))
         (loop parent (cdr rest))]
        [(definition-form? parent) #f]
        [(node-list? parent) parent]
        [else #f]))))

(define* (extract-to-let text ast start end #:key (uri "") (version #f))
  "Return the action that binds the selected expression to a name, or #f.

The binding goes around the form the expression is written in -- the smallest
form that still reads with the name where the expression was -- so
`(f (g x) (h y))' with `(g x)' chosen becomes
`(let ((value (g x))) (f value (h y)))'."
  (call-with-values (lambda () (expression-at ast end))
    (lambda (node ancestors)
      (let ((parent (and node (wrappable-parent node ancestors))))
        (and parent
          (let* ((excerpt (substring text (form-start node) (form-end node)))
                 (name (fresh-name (name-from-form node "value")
                                   (document-names ast)))
                 (rewritten (string-append
                             (substring text (form-start parent) (form-start node))
                             name
                             (substring text (form-end node) (form-end parent))))
                 (replacement (format #f "(let ((~a ~a)) ~a)"
                                      name excerpt rewritten)))
            (json-object
             (field "title" (format #f "sift: bind this expression to `~a`" name))
             (field "kind" "refactor.extract")
             (field "edit"
                    (workspace-edit uri version text (form-start parent)
                                    (form-end parent) replacement)))))))))

(define* (extract-to-procedure text ast start end #:key (uri "") (version #f))
  "Return the action that moves the selected expression into a procedure, or #f.

The procedure takes what the expression uses and the enclosing forms bind --
its parameters and its `let' variables -- and it is written after the top-level
form the expression came from, which is where the rest of the file's procedures
are.  What the expression uses from the top level stays there: a definition is
in scope from a procedure written beside it, so passing it as an argument would
be a copy nobody asked for."
  (call-with-values (lambda () (expression-at ast end))
    (lambda (node ancestors)
      (let ((top (and (pair? ancestors) (last ancestors))))
        ;; The formals list is not an expression: moving it into a procedure
        ;; would write a definition of the parameters instead of a use of them.
        (set! top (and top
                    (not (and (formals-holder? top)
                           (eq? (formals-of-form top) node)))
                    top))
        (and node top (not (eq? node top))
          (let* ((excerpt (substring text (form-start node) (form-end node)))
                 (arguments (free-names node ancestors))
                 (name (fresh-name (name-from-form node "extracted")
                                   (document-names ast)))
                 (call (if (null? arguments)
                         (format #f "(~a)" name)
                         (format #f "(~a ~a)" name (string-join arguments " "))))
                 (procedure (format #f "(define (~a~@[ ~a~])~%~a~a)"
                                    name
                                    (and (pair? arguments)
                                      (string-join arguments " "))
                                    "  "
                                    (wrapped-line excerpt)))
                 (edits
                  (vector
                   (json-object
                    (field "range" (json-range text (form-start node)
                                               (form-end node)))
                    (field "newText" call))
                   (json-object
                    (field "range" (json-range text (form-end top) (form-end top)))
                    (field "newText" (string-append "\n\n" procedure))))))
            (json-object
             (field "title"
                    (format #f "sift: extract this expression to the procedure `~a`" name))
             (field "kind" "refactor.extract")
             (field "edit"
                    (json-object
                     (field "documentChanges"
                            (vector
                             (json-object
                              (field "textDocument" (text-document-of uri version))
                              (field "edits" edits)))))))))))))

(define* (extract-actions text dialect start end #:key (uri "") (version #f))
  "Return the extraction actions that apply to @var{start}..@var{end}."
  (let ((ast (ast-of-text text dialect)))
    (filter identity
            (list (extract-lambda-definition text ast start end
                                             #:uri uri #:version version)
                  (extract-lambda text ast start end #:uri uri #:version version)
                  (extract-to-let text ast start end #:uri uri #:version version)
                  (extract-to-procedure text ast start end
                                        #:uri uri #:version version)))))

;;; --- a `lambda' becomes a procedure --------------------------------------
;;;
;;; A lambda written inline is a procedure nobody has named, and naming one is
;;; the extraction a reader makes most often: `(map (lambda (x) (* x x)) xs)'
;;; is `(map squared xs)' beside `(define (squared x) (* x x))'.  The
;;; definition goes before the top-level form the lambda was written in, so the
;;; helper reads before the use the way the file is read.

(define (lambda-form? node)
  "Return @code{#t} when @var{node} is a `lambda' form."
  (and (node-list? node)
    (let ((head (node-head node)))
      (and head (node-atom? head) (eq? (node-head-name node) 'lambda)))))
(define (descendants node)
  "Return every node inside @var{node}, in source order."
  (cond
    [(node-atom? node) '()]
    [(node-list? node)
     (append-map (lambda (child) (cons child (descendants child)))
                 (node-elements node))]
    [(node-vector? node)
     (append-map (lambda (child) (cons child (descendants child)))
                 (node-elements node))]
    [else
      (let ((child (node-child node)))
        (if child (cons child (descendants child)) '()))]))
(define (formals-names formals)
  "Return the names a formals list binds, in the order they are written.

A marker is not a name: `#:optional' says what the parameters after it mean,
and the reader's dotted tail is a third dot rather than a binding."
  (let ((elements (cond
                    [(node-list? formals) (node-elements formals)]
                    [(and (node-atom? formals)
                       (eq? (node-atom-type formals) 'symbol)) (list formals)]
                    [else '()])))
    (filter-map
     (lambda (element)
       (cond
         [(and (node-atom? element)
            (eq? (node-atom-type element) 'symbol))
          (let ((name (node-value element)))
            (and (not (member name '("#:optional" "#:key" "#:rest"
                                     "#:allow-other-keys" "&optional" "&rest"
                                     "&key" "&body" "." "...")))
              name))]
         [(node-list? element)
          (let ((head (node-head element)))
            (and head (node-atom? head) (node-value head)))]
         [else #f]))
     elements)))

;;; --- a `define' whose value is a `lambda' -------------------------------
;;;
;;; `(define square (lambda (x) (* x x)))' and `(define (square x) (* x x))'
;;; are one procedure written two ways, and the second is the way a Scheme
;;; reader expects it.  Naming the lambda after the definition keeps the name
;;; the author chose, which is what makes this an improvement on the generic
;;; extraction rather than a rename nobody asked for.

(define (definition-lambda node ancestors)
  "Return @code{(FORM . NAME)} when the `lambda' @var{node} is a `define''s
whole value, or @code{#f}.

A definition with a docstring or with anything else beside the lambda is not
this shape: the rewrite would have to decide what to do with the rest, and a
refactor that guesses is worse than one that does not offer."
  (let ((parent (and (pair? ancestors) (car ancestors))))
    (and parent (definition-form? parent)
      (let ((elements (node-elements parent)))
        (and (= (length elements) 3)
          (eq? (caddr elements) node)
          (let ((name (and (node-atom? (cadr elements))
                        (node-value (cadr elements)))))
            (and name (cons parent name))))))))

(define* (extract-lambda-definition text ast start end #:key (uri "") (version #f))
  "Return the action that writes a `lambda'-valued definition as a procedure."
  (call-with-values (lambda () (expression-at ast end))
    (lambda (node ancestors)
      (let ((cell (and node (definition-lambda node ancestors))))
        (and cell (lambda-form? node)
          (let ((arguments (form-arguments node)))
            (and (pair? arguments) (node-list? (car arguments))
              (pair? (cdr arguments))
              (let* ((parent (car cell))
                     (name (cdr cell))
                     (formals (car arguments))
                     (body (cdr arguments))
                     (formals-text (substring text (form-start formals)
                                              (form-end formals)))
                     (inner (substring formals-text 1
                                       (- (string-length formals-text) 1)))
                     (body-text (substring text (form-start (car body))
                                           (form-end (last body))))
                     (replacement
                      (format #f "(define (~a~@[ ~a~])~%~a)"
                              name
                              (and (positive? (string-length inner)) inner)
                              (string-append "  " (wrapped-line body-text)))))
                (json-object
                 (field "title"
                        (format #f "sift: write this lambda as the definition `~a`"
                                name))
                 (field "kind" "refactor.extract")
                 (field "edit"
                        (workspace-edit uri version text (form-start parent)
                                        (form-end parent) replacement)))))))))))

(define* (extract-lambda text ast start end #:key (uri "") (version #f))
  "Return the action that names a `lambda' and moves it to the top level, or #f.

The lambda keeps doing exactly what it did: the definition is written before the
form it appeared in, and the name takes its place where the `lambda' was.  The
body is moved as it was written, comments and all, because an extraction that
reformats what it moves is a second change nobody asked for."
  (call-with-values (lambda () (expression-at ast end))
    (lambda (node ancestors)
      (let ((top (and (pair? ancestors) (last ancestors))))
        ;; The formals list is not an expression: moving it into a procedure
        ;; would write a definition of the parameters instead of a use of them.
        (set! top (and top
                    (not (and (formals-holder? top)
                           (eq? (formals-of-form top) node)))
                    top))
        (and node top (lambda-form? node)
          (not (definition-lambda node ancestors))
          (let ((arguments (form-arguments node)))
            (and (pair? arguments) (node-list? (car arguments))
              (pair? (cdr arguments))
              (let* ((formals (car arguments))
                     (body (cdr arguments))
                     (name (fresh-name "procedure" (document-names ast)))
                     (formals-text (substring text (form-start formals)
                                              (form-end formals)))
                     (inner (substring formals-text 1
                                       (- (string-length formals-text) 1)))
                     (body-text (substring text (form-start (car body))
                                           (form-end node)))
                     (procedure
                      (format #f "(define (~a~@[ ~a~])~%~a)"
                              name
                              (and (positive? (string-length inner)) inner)
                              (string-append "  " (wrapped-line body-text))))
                     (edits
                      (vector
                       (json-object
                        (field "range" (json-range text (form-start node)
                                                   (form-end node)))
                        (field "newText" name))
                       (json-object
                        (field "range" (json-range text (form-start top)
                                                   (form-start top)))
                        (field "newText" (string-append procedure "\n\n"))))))
                (json-object
                 (field "title"
                        (format #f "sift: extract this lambda to the procedure `~a`"
                                name))
                 (field "kind" "refactor.extract")
                 (field "edit"
                        (json-object
                         (field "documentChanges"
                                (vector
                                 (json-object
                                  (field "textDocument"
                                         (text-document-of uri version))
                                  (field "edits" edits)))))))))))))))

;;; --- a call is replaced by the body it calls ----------------------------
;;;
;;; Inlining is the extraction read backwards, and it is the rewrite a reader
;;; wants when a procedure is called once: the body says more at the call than
;;; a name that has to be looked up.  What sift can rewrite without guessing is
;;; narrow, and the narrowness is the point -- a top-level definition in this
;;; buffer, one expression in its body, plain positional parameters, none of
;;; them rebound inside the body, no quoting.  Everything else is refused
;;; rather than approximated.

(define (binding-form? node)
  "Return @code{#t} when @var{node} binds a name inside itself.

The head is required to be an atom: a `let' binding list is a list whose head is
a list, and reading a name off that is a question with no answer."
  (and (node-list? node)
    (let ((head (node-head node)))
      (and head (node-atom? head)
        (memq (node-head-name node)
              '(let let* letrec letrec* lambda define define* define-values
                 named-lambda let-values))))))
(define (quoted-form? node)
  (and (node-prefix? node)
    (member (node-token node) '("'" "`" "," ",@"))))

(define (definition-body definition)
  "Return the one expression @var{definition}'s body is, or @code{#f}."
  (let* ((form (definition-form definition))
         (arguments (and form (form-arguments form))))
    (and arguments
      (let ((body (filter (lambda (node)
                            (not (and (node-atom? node)
                                   (eq? (node-atom-type node) 'string))))
                          (cdr arguments))))
        (and (= (length body) 1) (car body))))))

(define (substituted-body text body parameters arguments)
  "Return @var{body}'s source with each parameter replaced by its argument.

@var{parameters} and @var{arguments} are in the order they were written, which
is the only order a call and a formal list share."
  (let ((pairs (map (lambda (parameter argument)
                      (cons parameter
                            (substring text (form-start argument)
                                       (form-end argument))))
                    parameters arguments)))
    (let loop ((rest (filter (lambda (candidate)
                               (and (node-atom? candidate)
                                 (member (node-value candidate) parameters)))
                             (descendants body)))
               (cursor (form-start body))
               (pieces '()))
      (cond
        [(null? rest)
         (apply string-append
                (reverse (cons (substring text cursor (form-end body)) pieces)))]
        [else
          (let* ((atom (car rest))
                 (replacement (cdr (assoc (node-value atom) pairs))))
            (loop (cdr rest)
                  (form-end atom)
                  (cons replacement
                        (cons (substring text cursor (form-start atom))
                              pieces))))]))))
(define* (inline-call text ast start end #:key (uri "") (version #f))
  "Return the action that replaces a call with the body of its procedure, or #f."
  (call-with-values (lambda () (expression-at ast end))
    (lambda (node ancestors)
      (let ((head (and (node-list? node) (node-head node))))
        (and head (node-atom? head) (eq? (node-atom-type head) 'symbol)
          (let* ((name (symbol-name head))
                 (definition (top-level-definition ast name
                                                   #:package (symbol-package head)))
                 (form (and definition (definition-form definition)))
                 (formals-node (and form (pair? (form-arguments form))
                                 (car (form-arguments form))))
                 (parameters (and form (form-parameters form)))
                 (names (filter-map (lambda (candidate)
                                      (and (node-atom? candidate)
                                        (node-value candidate)))
                                    (or parameters '())))
                 (body (and definition (definition-body definition)))
                 (formals-text
                  (and formals-node (node-list? formals-node)
                    (substring text (form-start formals-node)
                               (form-end formals-node)))))
            (and definition body formals-text
              ;; A keyword, a default or a dotted tail is a shape this rewrite
              ;; cannot read positionally, and half an inline is worse than
              ;; none at all.
              (not (string-find formals-text ":"))
              (not (string-find formals-text "."))
              (not (string-find formals-text "&"))
              (let ((arguments (form-arguments node))
                    (nodes (cons body (descendants body))))
                (and (= (length arguments) (length names))
                  (not (find keyword-node? arguments))
                  (not (find binding-form? nodes))
                  (not (find quoted-form? nodes))
                  (not (find (lambda (candidate)
                               (and (node-list? candidate)
                                 (let ((inner (node-head candidate)))
                                   (and inner (node-atom? inner)
                                     (member (node-value inner) names)))))
                             nodes))
                  (json-object
                   (field "title"
                          (format #f "sift: inline the call to `~a`" name))
                   (field "kind" "refactor.inline")
                   (field "edit"
                          (workspace-edit
                           uri version text (form-start node) (form-end node)
                           (substituted-body text body names
                                             arguments)))))))))))))

(define* (inline-actions text dialect start end #:key (uri "") (version #f))
  "Return the inlining actions that apply to @var{start}..@var{end}."
  (let ((ast (ast-of-text text dialect)))
    (filter identity
            (list (inline-call text ast start end #:uri uri #:version version)))))

;;; ===== Inlay hints =====
;;;
;;; A hint is a parameter's name written where its argument is, so that
;;; `(make-window ui width 640)' can be read without opening `make-window' to
;;; find out which number is which.  What sift knows is a definition's own
;;; formal list -- the same one signature help shows -- so a call to a
;;; procedure sift cannot read gets no hint at all: an inlay hint is an
;;; assertion about what an argument means, and a guessed one is worse than a
;;; blank space.
;;;
;;; Hints are emitted only for positional arguments.  An argument that is
;;; already a keyword says its own name, and a hint over it would be the
;;; editor repeating what the code says.

(define (argument-name-at formals index)
  "Return the parameter name of the argument at @var{index}, or @code{#f}.

@var{formals} is @code{#f} for a call sift cannot resolve, and then no
argument has a name to put beside it."
  (and (pair? formals) (< index (length formals)) (list-ref formals index)))

(define (positional-arguments form)
  "Return the arguments of @var{form} up to its first keyword, in order.

A call has positional arguments and then keyword ones: once `#:width' is
passed, what follows is the value of a keyword, and the keyword says its own
name.  Hinting `480' in `(make-window ui 640 #:height 480)' with `width' would
be reading the call as if the keyword were not there."
  (let loop ((rest (form-arguments form)) (kept '()))
    (cond
      [(null? rest) (reverse kept)]
      [(keyword-node? (car rest)) (reverse kept)]
      [else (loop (cdr rest) (cons (car rest) kept))])))

(define (inlay-hint label position kind)
  "Return one `InlayHint' for @var{label} at @var{position}.

@var{kind} is the protocol's: 1 is a type and 2 a parameter, and an editor
that styles hints draws the two differently -- a name beside its argument, a
type in the same place but greyer."
  (json-object
   (field "position" position)
   ;; The gap is one space on each side of the label and nothing more.  It is
   ;; written into the label rather than asked for with `paddingLeft' and
   ;; `paddingRight', because those are a request a client may ignore -- and a
   ;; client that honours them *and* a label with a gap of its own draws two
   ;; spaces on each side, which pushes the hint away from the argument it
   ;; names instead of setting it beside one.
   (field "label" (string-append " " label " "))
   (field "kind" kind)
   (field "paddingLeft" #f)
   (field "paddingRight" #f)))

;;; --- the type an argument states outright --------------------------------
;;;
;;; sift infers nothing, and a type hint is the one place a hint could look
;;; like inference.  So this answers only where the *source* states the type:
;;; a string literal is a string, `#t' is a boolean, `(lambda ...)' is a
;;; procedure.  An argument that is a name gets no hint, because the only thing
;;; sift could say about it is what the reader already has to know.
;;;
;;; That is also why the setting is off by default: beside `"Main"' a hint
;;; reading `string' is the editor repeating the source, and a hint nobody
;;; needs is worse than no hint at all.

(define (quoted-type node)
  "Return the type a quoted datum states, or @code{#f}."
  (let ((child (node-child node)))
    (and child (node-data? child)
      (cond
        [(node-atom? child) (literal-type child)]
        [(node-list? child) "list"]
        [(node-vector? child) "vector"]
        [else #f]))))

(define (literal-call-type node)
  "Return the type a call whose result is its own definition states, or #f.

Three forms say what they build and nothing else: `lambda' is a procedure,
`list' a list and `vector' a vector.  Nothing else is read this way -- `(cons
1 2)' is a pair, but saying so is sift following a definition it cannot see
rather than reading the form in front of it."
  (case [node-head-name node]
    [(lambda) "procedure"]
    [(list) "list"]
    [(vector) "vector"]
    [else #f]))

(define (literal-type node)
  "Return the type an atom states, or @code{#f}."
  (case [node-atom-type node]
    [(string) "string"]
    [(number) "number"]
    [(character) "character"]
    [(boolean) "boolean"]
    [else #f]))

(define (obvious-type argument)
  "Return the type @var{argument} states outright, or @code{#f}."
  (cond
    [(not (node-data? argument)) #f]
    [(node-atom? argument) (literal-type argument)]
    [(node-prefix? argument) (quoted-type argument)]
    [(node-list? argument) (literal-call-type argument)]
    [(node-vector? argument) "vector"]
    [else #f]))

(define (call-formals ast workspace documents uri text dialect node)
  "Return the parameter names of the procedure @var{node} calls, or @code{#f}.

The definition is resolved the way a jump resolves it, at the position of the
call's own name, so a hint and a jump never disagree about which `open' the
call means."
  (let* ((head (node-head node))
         (sites (definition-sites-in ast workspace documents uri text dialect
                                     (source-location-index (node-start head))))
         (definition (and (pair? sites) (caddr (car sites)))))
    (and definition
      (let ((formals (filter-map (lambda (formal)
                                   (and (node-atom? formal) (node-value formal)))
                                 (definition-formals definition))))
        (and (pair? formals) formals)))))

(define* (lsp-inlay-hints workspace documents uri text dialect start end
                          #:key (kinds '(parameters)))
  "Return the inlay hints for the calls of @var{text} between @var{start} and
@var{end}, as the array an editor expects.

The range decides what is answered, not only what is looked at: a hint is
emitted for an argument that *starts* inside it, which is what an editor asks
for -- the part of the file it is showing -- and which keeps a long file from
being resolved a form at a time for hints nobody will see.

The walk is over forms rather than over every list, because a parameter list
is a list and is not a call: `(define (make-window parent width) ...)' has a
`parent' in argument position that nothing is being passed to, and a hint
there would be sift describing a definition as if it were a call to itself.

@var{kinds} is what the configuration asked for: `parameters' names a call's
positional arguments from the definition, and `types' says what type an
argument states outright.  Both can be on at once, and then a reader gets
`width' followed by `number' on the same argument -- the name from the
definition, the type from the source."
  (let ((hints '())
        (ast (ast-of-text text dialect))
        (wanted? (lambda (kind) (memq kind kinds))))
    (for-each-form
     (lambda (node)
       (when (and (call-form? node)
               (let ((head (node-head node)))
                 (and head (node-atom? head)
                   (eq? (node-atom-type head) 'symbol))))
         (let ((arguments (form-arguments node)))
           ;; the cheap question first: is any of this call's arguments in the
           ;; part of the file the editor is showing?
           (when (any (lambda (argument)
                        (let ((index (source-location-index (node-start argument))))
                          (and (>= index start) (<= index end))))
                      arguments)
             (let ((formals (and (wanted? 'parameters)
                              (call-formals ast workspace documents uri text
                                            dialect node))))
               (let loop ((rest arguments) (position 0) (named? #t))
                 (unless (null? rest)
                   (let* ((argument (car rest))
                          (index (source-location-index (node-start argument)))
                          (keyword? (keyword-node? argument))
                          (name (and named? (not keyword?)
                                  (argument-name-at formals position)))
                          (type (and (wanted? 'types) (obvious-type argument)))
                          (here? (and (>= index start) (<= index end))))
                     (when here?
                       ;; the name first: `width' is what the argument is, and
                       ;; `number' is what it is made of
                       (when name
                         (set! hints
                               (cons (inlay-hint name (json-position text index) 2)
                                     hints)))
                       (when type
                         (set! hints
                               (cons (inlay-hint type (json-position text index) 1)
                                     hints))))
                     (loop (cdr rest)
                           (if (or (not named?) keyword?) position (+ position 1))
                           (and named? (not keyword?)))))))))))
     ast)
    (list->vector (reverse hints))))
