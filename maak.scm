;; sift --- a dialect-aware formatter and linter for Scheme, Emacs Lisp and
;; Common Lisp.
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; This is sift's Maak file, and it follows the two rules the other Maak files
;; in the collection follow.
;;
;; The *exports* are the task list.  Maak runs every procedure a file defines
;; when the file declares no exports, and only the exported ones when it does --
;; so the helpers below (`run-guile', `write-version!', `needs-sudo?' and the
;; rest) stay helpers, and `maak' lists the commands rather than the plumbing.
;;
;; A *command* is run with `run', which starts a program with the words it was
;; given and never sees a shell; a *line* is run with `time-machine-manifest-shell' or `$',
;; which join their words into one command line, so anything that must survive
;; as one word -- a Scheme expression, a script -- is quoted with
;; `shell-quote'.  Which of the two a call needs is the difference between a
;; task that works and a task that works until the first space or semicolon.

(define-module (maak)
  #:declarative? #t
  #:use-module (maak maak)
  #:use-module ((ice-9 rdelim) #:select (read-line))
  ;; `git' is the command, and the prefix says so at every call site: a task
  ;; named `commit' or `tag' later in this file would shadow the helper it
  ;; calls, and the call would be a puzzle rather than a line of a task.
  #:use-module ((maak git) #:prefix git:)
  ;; `scandir' is what the `diagrams' task walks resources/diagrams with.
  #:use-module (ice-9 ftw)
  #:use-module (ice-9 format)
  #:use-module (ice-9 i18n)
  #:use-module (ice-9 regex)
  #:use-module (ice-9 string-fun)
  #:use-module (ice-9 textual-ports)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:export (agents bench check checksums clean complexity default deploy diagrams
            docs editors-check emacs-check emacs-test fixture-check fmt help
            install package-docker push-docker-latest push-docker-tag repl
            self-check test test-suite uninstall web web-check web-deploy
            web-serve version version-check sync-version release))

;; The manual, the sources and the release notes are UTF-8.  Guile takes the
;; process locale at startup, and a machine whose LANG it cannot install leaves
;; the regex offsets and the ports it opens non-UTF-8: `maak release' then
;; rewrites the © of a copyright line as ??, and a match that spans the line
;; before it slices the wrong characters.  Ask for the environment's locale,
;; then for C.UTF-8, and let the UTF-8 ports in the release helpers do the rest.
(false-if-exception (setlocale LC_ALL ""))
(false-if-exception (setlocale LC_ALL "C.UTF-8"))

;; ====== Maak file constants ======

;; The URL for the CSS stylesheet used to style API documentation.
(define api-docs-css-url
  "https://jointhefreeworld.org/static/css/jointhefreeworld.css")

;; The corpus of golden files, as one script: every `expected' directory is
;; judged in the dialect and the style its path names, because the corpus is
;; filed by both.
(define fixture-check-script
  "set -eu
for dir in tests/fixtures/*/*/expected; do
  style=$(basename \"$(dirname \"$dir\")\")
  case $(basename \"$(dirname \"$(dirname \"$dir\")\")\") in
    elisp) dialect=elisp ;;
    racket) dialect=racket ;;
    cl) dialect=cl ;;
    *) dialect=scheme ;;
  esac
  ./bin/sift check --dialect=\"$dialect\" --style=\"$style\" \"$dir\"/*
done")

;; ====== Maak file helpers ======

(define (guile-load-flags)
  "The load path every task uses: this project's library, its tests, its browser
 layer, Veritas.

Guile searches `-L' directories in the order they are given, before the ones a
Guile installation or profile contributes, so the checkout is looked in before
any packaged copy -- which is the only way `maak test' can promise that the
framework under development is the one the suite ran against.

`./web' is on it because `(sift web)' -- the browser's facade -- lives there and
not in `./src': the core library is what `bin/sift' is, and the browser adds a
directory beside it rather than inside it."
  (list "-L" "./src" "-L" "." "-L" "./web"))

(define (run-guile code)
  "Run CODE, one Scheme expression, under the manifest's Guile.

`time-machine-manifest-shell' joins its words into one command line, so the expression is
quoted as one word: without that, the first space in it would end the argument
and the rest would be read as more of the command."
  (time-machine-manifest-shell (append (list "guile") (guile-load-flags)
                                       (list "-c" (shell-quote code)))
                               #:verbose? #t))

(define (run-script script)
  "Run SCRIPT with `sh -c' inside the manifest shell.

Same reason as `run-guile': the shell is handed the script as one word, so the
script keeps its pipes, its `;' and its quoting instead of being split on
them."
  (time-machine-manifest-shell (list "sh" "-c" (shell-quote script)) #:verbose? #t))

;; ====== Maak file tasks ======

(define (help)
  "Display maak's help screen."
  (time-machine-program-shell (list "maak" "--help")))

(define (show-version)
  "Print the version this checkout states, and where it is quoted.

Two tasks answer with this -- `maak version' and `maak release' with nothing
after it -- and they answer from one implementation, because a report written
twice is a report that disagrees with itself."
  (let ((current (current-version)))
    (format #t "sift ~a~%~%" current)
    (format #t "Where the version is quoted:~%")
    (format #t "  ~a~%" version-file)
    (for-each
     (lambda (file)
       (for-each (lambda (shape)
                   (format #t "  ~a  (~a)~%" file (format #f shape current)))
                 (shapes-of file)))
     (quotation-files))
    (format #t "~%To release: maak release VERSION~%")))

(define (version)
  "Print the version this checkout states, and where it is quoted."
  (show-version))

(define (default)
  "List the tasks this project defines."
  (list-tasks))

(define (test)
  "Run the whole Veritas suite.

Veritas is the only test framework this project uses, and the copy that runs is
the one `manifest.scm` pins -- GitHub's v1.6.0 -- so `maak test' needs no
checkout of the framework beside this one.  The load paths are passed here
rather than exported by the caller, so the task works from a clean checkout."
  (run-guile "(begin (use-modules (tests run)) (exit (run-all!)))"))

(define (test-suite . paths)
  "Run one suite, or the ones the paths name, instead of the whole tree.

`maak test' is the gate and it takes three minutes; someone editing one rule
wants that rule's suite in a second, and the difference between the two is the
difference between running the tests and avoiding them.  A path is the file a
person has open -- `tests/checkers/tabs.scm' -- and the runner derives the
module name from it, so the file that is edited is the file that is run.

It says nothing about the other rules, which is why the release
still runs `maak test'."
  (when (null? paths)
    (task-error "test-suite needs a suite file, like tests/checkers/tabs.scm"))
  (run-guile (~ "(begin (use-modules (tests run)) (exit (run-named! '~s)))"
                paths)))

(define (bench . args)
  "Time sift's own work, and say what each part costs.

What is timed is what a user waits for -- read, format, lint, and the same
over the whole tree -- and then the parts those are made of, so a regression
has somewhere to point.  Veritas is the runner here too: a benchmark is a task
whose result is a `benchmark-result', which is what the reporter already knows
how to print.

The words after the task name are paths to measure instead of `src', and
`SIFT_BENCHMARK_PATHS' does the same from the environment -- a corpus named
with colons, since a task's arguments are its operands and a flag cannot be
passed through this way."
  (run-guile
   (~ "(begin (use-modules (benchmarks run)) ~a(exit (run-benchmarks!)))"
      (if (null? args)
        ""
        (~ "(setenv \"SIFT_BENCHMARK_PATHS\" ~s) " (string-join args ":"))))))

(define (check)
  "Compile every source and test module, so a syntax error fails the build.

The suite loads the modules it needs; this loads the rest, so a module nothing
imports still has to compile.  Each file is compiled on its own, which is what
makes one broken file name itself rather than a pile of them."
  (run-script
   (~ "set -eu\nexport GUILE_LOAD_PATH='./src:./web:.:$GUILE_LOAD_PATH'\nfind src tests benchmarks -name '*.scm' -not -path 'tests/fixtures/*' -print0 "
      "| xargs -0 -n 1 sh -c 'guild compile -o \"$(mktemp)\" \"$1\"' sh")))

(define (fixture-check)
  "Check that every fixture in the corpus is already formatted.

This is the check a CI job runs over real code: the expected files of the
corpus must be byte-for-byte what `sift format' produces, and the dialect and
the style are read from the fixture's path because the corpus is filed by both."
  (run-script fixture-check-script))

(define (self-check)
  "Check that sift's own sources are formatted by sift.

A formatter that cannot read its own project is not one to trust with anyone
else's; this is also the cheapest end-to-end test there is, since it runs the
real executable over every module in the tree."
  (run-script
   "set -eu\nfind src tests benchmarks -name '*.scm' -not -path 'tests/fixtures/*' -print0 | xargs -0 ./bin/sift check"))

(define (fmt)
  "Format sift's own sources with the sift the project's tools run.

The tool formats itself: a formatter that cannot read its own project is not
one to trust with anyone else's.  The formatter is the pinned one -- the same
`./bin/sift' that `self-check' and the pipeline ask -- because a tree formatted
with one sift and checked with another is a diff the gate then refuses.

`run-script' hands the script to `sh -c' inside the manifest shell as one word,
so the pipes, the `;' and the `-not' keep their meaning."
  (run-script
   "set -eu\nfind src tests benchmarks -name '*.scm' -not -path 'tests/fixtures/*' -print0 | xargs -0 ./bin/sift format --write"))

(define (docs)
  "Regenerate the reference: docs/rules.org, and the API chapter beside it.

The rule catalogue is not written by hand: a rule that exists is in the
document, and the test suite fails when the two disagree.

The API chapter is the other half.  Dokgen reads the modules rather than their
text, so every exported procedure that has a docstring is in the reference; it
writes Texinfo to docs/api, and texi2any renders that one page to docs/api-dist.
Both of those are cleared first -- docs/ also holds the hand-written pages (this
project's manual), and a task that emptied the directory would take them with
it, but a page or a diagram left in the output from a build that no longer
produces it would be published by `maak deploy'.

Beside the Texinfo dokgen writes the stylesheet and the script the page is read
with, and a directory of diagrams for the docstrings that carry one; Texinfo
copies neither, so both are put beside the page that points at them."
  (run-guile
   "(use-modules (sift catalogue)) (call-with-output-file catalogue-file (lambda (port) (display (catalogue->org) port)))")
  (delete-file-recursively "docs/api")
  (delete-file-recursively "docs/api-dist")
  (time-machine-manifest-shell
   (list "dokgen" "api"
         "--destination" "docs/api"
         "./src/sift")
   #:verbose? #t)
  (mkdir-p "docs/api-dist")
  (time-machine-manifest-shell
   (list "texi2any" "-v" "--html" "--no-split"
         (~ "--css-ref=~a" api-docs-css-url)
         "-I" "docs/api"
         "-c" (shell-quote
               (string-append
                "EXTRA_HEAD="
                "<link rel=\"stylesheet\" href=\"dokgen.css\">"
                "<script src=\"dokgen.js\" defer></script>"))
         "-o" "docs/api-dist/index.html"
         "./docs/api/index.texi")
   #:verbose? #t)
  ;; `dokgen' writes the stylesheet, the script, the bundled Mermaid and the
  ;; chapter's index beside the Texinfo, and `texi2any' copies none of them, so
  ;; the names are read off the directory rather than listed here.
  (for-each (lambda (name)
              (cp (~ "docs/api/~a" name) "docs/api-dist"
                  #:force? #t #:verbose? #t))
            (scandir "docs/api" (lambda (name) (string-prefix? "dokgen" name))))
  (when (file-exists? "docs/api/diagrams")
    (cp "docs/api/diagrams" "docs/api-dist" #:force? #t #:verbose? #t)))

;; Where the reference is published.  jointhefreeworld.org serves
;; /srv/http/jointhefreeworld.org/api-docs/<name>/ as
;; https://jointhefreeworld.org/api-docs/<name>/, which is the link the README
;; opens; the server has nothing to be told when a project is added, so
;; publishing a reference is putting its directory there.
(define api-docs-deploy-directory
  "/srv/http/jointhefreeworld.org/api-docs/sift")

(define (deploy)
  "Publish the API reference to the web directory.

`maak docs' builds the reference and can put it nowhere a reader reaches; this
is the copy that makes https://jointhefreeworld.org/api-docs/sift/index.html --
the link at the top of the README -- the page dokgen just wrote rather than
whatever was there when someone last remembered to copy it.

Deployment is a copy into the directory the server reads, the way the browser
build is published, and it runs where that directory is: on the machine that
serves, or in the CI job that runs there.  The directory is emptied first, so a
module that was renamed does not leave a page on the server beside the one that
replaced it, and the build is removed afterwards: what the tree keeps is the
source."
  (docs)
  (log-info "publishing docs/api-dist to ~a" api-docs-deploy-directory)
  (delete-file-recursively api-docs-deploy-directory)
  (cp "docs/api-dist" api-docs-deploy-directory)
  (delete-file-recursively "docs/api-dist"))

(define (diagrams)
  "Render every mermaid source under resources/diagrams to the SVG beside it.

A diagram is committed twice -- the source and the rendering -- so reading the
README needs no renderer.  `mmdc' is a JavaScript tool the pinned shell does not
carry, so it is looked up on $PATH, where `npm install --global
@mermaid-js/mermaid-cli' puts it."
  (for-each
   (lambda (name)
     (let* ((source (in-vicinity "resources/diagrams" name))
            (image (string-append (string-drop-right source 4) ".svg")))
       (run (list "mmdc" "-i" source "-o" image
                  "--backgroundColor" "transparent")
            #:verbose? #t)))
   (scandir "resources/diagrams"
            (lambda (name)
              (and (not (member name '("." "..")))
                   (string-suffix? ".mmd" name))))))

(define (complexity . args)
  "Report how hard each definition in the tree is to read.

Refactoring then has a target rather than an opinion: `etc/complexity.scm'
reads every definition with sift's own reader and prints its cognitive
complexity, its cyclomatic complexity, its depth and its length, worst first.

The words after the task name are the paths to report on, so `maak complexity
tests' ranks the test suite instead; `SIFT_COMPLEXITY_PATHS' does the same
from the environment.  `SIFT_COMPLEXITY_BUDGET' and `SIFT_COMPLEXITY_LIMIT'
move the budget and the length of the table, because a task's arguments are
its operands and a flag cannot be passed through this way."
  (time-machine-manifest-shell
   (append (list "guile" "-L" "./src" "-L" "." "etc/complexity.scm")
           (if (null? args) (list "src") args))
   #:verbose? #t))

(define (editors-check)
  "Run the Vim plugin's tests and the VS Code extension's.

Each editor's own runner is the framework: Vim executes the plugin in batch
and answers with its exit status, and Node executes the extension's
arithmetic.  Neither needs a test framework installed, which is the point --
an integration that needs a toolchain to test is an integration nobody tests.

`maak emacs-test' is the Emacs side, and Neovim is `editors/vim/neovim.lua':
configuration rather than code, run by the editor that reads it."
  (run (list "vim" "-es" "-u" "NORC" "-N" "-S"
             "editors/vim/test/sift.vim")
       #:verbose? #t)
  (run (list "node" "editors/vscode/edit.test.js") #:verbose? #t)
  (run (list "node" "--check" "editors/vscode/extension.js")
       #:verbose? #t))

(define (emacs-test)
  "Run the Emacs package's ERT suite.

ERT is the test framework Emacs ships, and it is the right one here: the
package is a thin wrapper around the executable, so the tests run the
executable and read what came back, the way a user would.  The Guile suite is
Veritas; this one never runs the two together."
  (time-machine-manifest-shell
   (list "emacs" "-Q" "--batch" "-L" "emacs" "-l" "ert"
         "-l" "emacs/sift-test.el" "-f" "ert-run-tests-batch-and-exit")
   #:verbose? #t))

(define (emacs-check)
  "Byte-compile the Emacs package, with warnings treated as errors.

A package that compiles with a warning about a free variable or a wrong
number of arguments is a package that will misbehave on someone else's Emacs;
the compiled file is removed afterwards so that the tests always load the
source under test."
  (run-script
   "set -eu\nemacs -Q --batch --eval '(setq byte-compile-error-on-warn t)' -L emacs -f batch-byte-compile emacs/sift.el\nrm -f emacs/sift.elc"))

(define (repl)
  "A REPL with the library and the tests on the load path."
  (time-machine-manifest-shell (append (list "guile") (guile-load-flags)) #:verbose? #t))

;;; --- the browser build ---
;;;
;;; Three tasks, and a fourth that is not a task: `web' builds, `web-serve'
;;; serves what was built, and `web-deploy' builds and publishes.  The build
;;; itself is `web/build.sh', which is one command on purpose -- it is the step
;;; that has to work outside Maak too, on a machine with no Guix on it, and a
;;; task that reimplemented it would be a second build to keep correct.

(define web-dist "web/dist")

;; Where the build goes.  jointhefreeworld.org serves /srv/http/<name> as
;; https://<name>/, so publishing the editor is putting a directory there: the
;; certificate, the redirect for the bare path and the `application/wasm' type
;; are the server's business, and they were settled when the directory first
;; appeared.  Nothing about the server has to be told that the page exists.
(define web-deploy-directory
  "/srv/http/jointhefreeworld.org/sift")

(define (web)
  "Build the browser build into web/dist.

`web/build.sh' is the whole of it: it finds a Hoot that works or asks Guix for
one, compiles web/main.scm to sift.wasm, stamps the page with the version and
the commit, and says what it laid out."
  (run (list "sh" "web/build.sh") #:verbose? #t))

(define (web-check)
  "Check that the browser build runs, and not only that it compiles.

`maak web' answers the first question and cannot answer the second, which is
the difference that let a miscompiled module ship: it compiles, it loads, and
then it dies on the first request that reaches the bad code.  `web/check.sh'
compiles web/probe.scm with the build's own flags and runs it in Hoot's virtual
machine -- no browser and no JavaScript engine -- and the probe asks the facade
every operation the protocol has and says which one broke.

It is a gate and not a test suite: `maak test' is Veritas and runs under Guile,
and this needs a toolchain that is not Guile's."
  (run (list "sh" "web/check.sh") #:verbose? #t))

(define* (web-serve #:optional (port "8080"))
  "Serve web/dist on localhost, to look at the page before publishing it.

This is not part of deploying and it is not a server sift grows: it is Python's
one-line static file server, which every machine has and which sends the
`application/wasm' type the module needs.  The page has to be *served* rather
than opened from the filesystem -- a file:// page may not fetch the wasm beside
it -- and that is the whole of why this task exists."
  (unless (file-exists? (~ "~a/index.html" web-dist))
    (task-error "~a is not built; run `maak web' first" #:args (list web-dist)))
  (with-directory web-dist
                  (lambda ()
                    (log-info "serving ~a at http://localhost:~a/" web-dist port)
                    (run (list "python3" "-m" "http.server" port) #:verbose? #t))))

(define (web-deploy)
  "Build the browser build and publish it to the web directory.

Deployment is a copy, the way the rest of jointhefreeworld.org is deployed: the
directory is emptied and the fresh build is put in its place, so a file this
build does not have does not linger on the server beside the one that replaced
it.  It runs where that directory is -- on the machine that serves, or in the CI
job that runs there -- and that is all it needs: no ssh, no rsync, and no server
to reload, because a file that is there is a file that is served.

The build is removed afterwards the way `maak deploy' removes the documentation
it published: what the tree keeps is the source, and a build directory left
behind is a build directory the next deploy might copy."
  (web)
  (log-info "publishing ~a to ~a" web-dist web-deploy-directory)
  (delete-file-recursively web-deploy-directory)
  (cp web-dist web-deploy-directory)
  (delete-file-recursively web-dist))

;;; --- installing ---
;;;
;;; The launcher finds its modules relative to itself, so the tree is installed
;;; rather than only copied: bin/sift lands in $(prefix)/bin and the library in
;;; $(prefix)/share/guile/site/3.0.  A prefix the user owns needs no
;;; escalation, and asking for one anyway is how a `sudo' prompt appears for a
;;; directory under the home.

(define (needs-sudo? prefix)
  "Return @code{#t} when @var{prefix} is not one this user can write."
  (not (or (string-prefix? (home-dir) prefix)
         (string-prefix? "/tmp" prefix))))

(define (install)
  "Install the library and the launcher under $(prefix)."
  (let* ((prefix (or (getenv "PREFIX") "/usr/local"))
         (site (~ "~a/share/guile/site/3.0" prefix))
         (bin (~ "~a/bin" prefix))
         (sudo? (needs-sudo? prefix)))
    (run (list "install" "-d" site bin) #:sudo? sudo? #:verbose? #t)
    (run (list "cp" "-r" "src/sift" site) #:sudo? sudo? #:verbose? #t)
    (run (list "install" "-m" "755" "bin/sift" bin) #:sudo? sudo? #:verbose? #t)))

(define (uninstall)
  "Remove what `install' put under $(prefix)."
  (let* ((prefix (or (getenv "PREFIX") "/usr/local"))
         (site (~ "~a/share/guile/site/3.0/sift" prefix))
         (bin (~ "~a/bin/sift" prefix)))
    (run (list "rm" "-rf" site bin)
         #:sudo? (needs-sudo? prefix) #:verbose? #t)))

(define (clean)
  "Remove build artefacts."
  (delete-file-recursively "reports")
  ;; The browser build is an artefact too: what is served is what `maak web'
  ;; writes, and a stale directory that a deploy could copy is worse than none.
  (delete-file-recursively web-dist))

;;; --- packaging ---
;;;
;;; The container image is the Dockerfile at the root, built by whichever engine
;;; is installed: `podman build' and `docker build' read the same file, and a
;;; task that insisted on one of them would be a task half the machines it runs
;;; on cannot do.
;;;
;;; `package-docker' is for the person building the image, `push-docker-latest'
;;; and `push-docker-tag' for the person publishing it -- the same two steps
;;; maak's own file takes, because a reader who knows one of these files should
;;; not have to learn the other.

(define docker-image "jjba23/sift")

(define (container-engine-script . body)
  "Return a shell script that sets @var{engine} and then runs @var{body}.

`podman' is preferred to `docker' when both are installed, which is the order
`(maak container)' uses and the order a machine with both usually means."
  (apply string-append
         "set -eu\n"
         "engine=$(command -v podman || command -v docker)\n"
         body))

(define (package-docker)
  "Build the container image from the Dockerfile, with podman or docker."
  (run-script
   (container-engine-script
    (~ "\"$engine\" build --tag ~a:latest .\n" docker-image))))

(define (push-docker-latest)
  "Push the image `package-docker' built to Docker Hub as :latest."
  (run-script
   (container-engine-script
    (~ "\"$engine\" tag ~a:latest docker.io/~a:latest\n" docker-image docker-image)
    (~ "\"$engine\" push docker.io/~a:latest\n" docker-image))))

(define (push-docker-tag)
  "Push the image as :latest and as the tag of this checkout."
  (let ((tag (git:git-describe-tag)))
    (run-script
     (container-engine-script
      (~ "\"$engine\" tag ~a:latest docker.io/~a:latest\n" docker-image docker-image)
      (~ "\"$engine\" tag ~a:latest docker.io/~a:~a\n" docker-image docker-image tag)
      (~ "\"$engine\" push docker.io/~a:latest\n" docker-image)
      (~ "\"$engine\" push docker.io/~a:~a\n" docker-image tag)))))

;;; --- releasing ---
;;;
;;; The version is stated once, in the library, and quoted everywhere else: the
;;; tag's spelling in a workflow sample, the `Version:' field of the Emacs
;;; package, the badge at the top of the README.  A release rewrites the number
;;; inside a shape it knows and touches nothing else -- prose that happens to
;;; contain a number is not a version, and a task that rewrote prose is a task
;;; nobody would dare run.

(define version-file
  "src/sift/records.scm")

;; Each entry is a file and the shape the number takes in it.
(define version-quotations
  '(("emacs/sift.el" . "Version: ~a")
    ;; The Homebrew formula names the release it downloads.  Its `sha256' is
    ;; not a version and cannot be: it is written from the published archive
    ;; once the tag exists, which is the step after `maak release'.
    ("Formula/sift.rb" . "v~a")
    ;; The `sift doctor' transcript a reader compares their own machine to, and
    ;; the name of the extension the packaging command writes: both are the
    ;; version as a reader sees it, not as a tag.
    ("docs/tutorial.org" . "sift ~a")
    ;; The reusable workflow a project copies into its pipeline pins the tag it
    ;; was written against.
    ("docs/budgets.org" . "v~a")
    ("docs/editors.org" . "v~a")
    ("docs/editors.org" . "sift ~a")
    ("docs/editors.org" . "sift-~a")
    ;; The distribution recipes are commands, and a command that names the
    ;; release it builds is a command that goes stale: both of them open with
    ;; `version=X.Y.Z'.
    ("docs/installation.org" . "version=~a")
    (".pre-commit-hooks.yaml" . "v~a")
    ("action.yml" . "v~a")
    (".github/workflows/sift.yml" . "v~a")
    ("editors/vscode/package.json" . "\"version\": \"~a\"")))

(define (current-version)
  "Return the version `src/sift/records.scm' states."
  (let ((text (call-with-input-file version-file get-string-all)))
    (let ((found (string-match
                  "sift-version[ \t]+\"([0-9]+\\.[0-9]+\\.[0-9]+)\"" text)))
      (unless found
        (task-error "~a does not state sift-version as a version"
                    #:args (list version-file)))
      (match:substring found 1))))

(define (valid-version? version)
  "Return @code{#t} when @var{version} is numbered like 0.5.0."
  (and (string? version)
    (string-match "^[0-9]+\\.[0-9]+\\.[0-9]+$" version)
    #t))

(define (how-many needle haystack)
  "Return how many times @var{needle} appears in @var{haystack}."
  (let loop ((start 0) (count 0))
    (let ((at (string-contains haystack needle start)))
      (if at (loop (+ at (string-length needle)) (+ count 1)) count))))

(define (rewrite-file file old new shapes)
  "Write @var{new} into @var{file} wherever @var{old} is quoted, and count them.

The file is read and written whole, so a replacement that fails cannot leave
half a file behind."
  (let* ((text (call-with-input-file file get-string-all))
         (rewritten
          (fold (lambda (shape text)
                  (let ((from (format #f shape old))
                        (to (format #f shape new)))
                    (if (string-contains text from)
                      (string-replace-substring text from to)
                      text)))
                text
                shapes))
         (count (fold
                 (lambda (shape total)
                   (+ total (how-many (format #f shape new) rewritten)))
                 0
                 shapes)))
    (unless (string=? text rewritten)
      (call-with-output-file file
                             (lambda (port) (display rewritten port))))
    count))

(define (quotation-files)
  "Return the files that quote the version, each once, in the order listed."
  (delete-duplicates (map car version-quotations) string=?))

(define (shapes-of file)
  "Return the shapes the version takes in @var{file}."
  (filter-map (lambda (entry)
                (and (string=? (car entry) file) (cdr entry)))
              version-quotations))

(define (write-version! old new)
  "Write @var{new} into every place that quotes the version, and answer where."
  (let ((written '()))
    (for-each
     (lambda (file)
       (let* ((ways (if (string=? file version-file)
                      (list "\"~a\"")
                      (shapes-of file)))
              (count (and (file-exists? file)
                       (rewrite-file file old new ways))))
         (when (and count (> count 0))
           (set! written (cons (~ "~a (~a)" file count) written)))))
     (cons version-file (quotation-files)))
    (reverse written)))

(define (gates)
  "Run every check this project has, and stop the release when one fails."
  (for-each (lambda (task)
              (log-info "release: running ~a" (car task))
              ((cdr task)))
            `(("docs" . ,docs)
              ("test" . ,test)
              ("check" . ,check)
              ("self-check" . ,self-check)
              ("fixture-check" . ,fixture-check)
              ("web-check" . ,web-check)
              ("emacs-check" . ,emacs-check)
              ("emacs-test" . ,emacs-test))))

(define (release . args)
  "Cut a release: write the version everywhere, run the gates, commit and tag.

With a version, do the whole ritual in one command: write the number into the
library and into every place that quotes it, regenerate the rule catalogue,
run every gate, commit everything tracked as `chore(release): vX.Y.Z', and tag
that commit `vX.Y.Z' with an annotation that names it.

The gates run before the commit rather than after it, so a release that would
have been broken is a tree with a new number in it and a message saying which
check said no -- never a tag that has to be taken back.  A version that is
already tagged is refused rather than retagged, and naming the version the
files already state is how a bump made by hand is released.

With no argument, say what the current version is, where it is quoted, and
what would have to be typed to release the next one -- and change nothing."
  (let* ((current (current-version))
         (requested (and (pair? args) (car args))))
    (cond
      [(null? args)
       (show-version)
       #t]
      [(not (valid-version? requested))
       (task-error "~s is not a version; a release is numbered like 0.5.0"
                   #:args (list requested))]
      [else
        (let ((tag (~ "v~a" requested)))
          (when (member tag (git:git-tags))
            (task-error "~a is already a tag; bump the version first"
                        #:args (list tag)))
          (log-info "release: ~a -> ~a" current requested)
          (let ((written (write-version! current requested)))
            (if (null? written)
              (log-info "release: nothing quoted the old version")
              (for-each
               (lambda (where)
                 (log-info "release: wrote ~a into ~a" requested where))
               written)))
          (gates)
          (git:git (list "add" "--all"))
          (let* ((message (~ "chore(release): v~a" requested))
                 (staged (string-trim-both
                          (git:git-output (list "diff" "--cached"
                                                "--name-only")))))
            ;; A tree that already says the version is a tree with nothing to
            ;; commit: tag where it stands rather than fail on an empty commit.
            (if (string-null? staged)
              (log-info "release: nothing to commit")
              (begin
                (git:git (list "commit" "--message" message))
                (log-info "release: committed `~a'" message)))
            (git:git (list "tag" "--annotate" tag "--message"
                           (~ "sift ~a" requested)))
            (log-info "release: tagged ~a" tag)
            (log-separator)
            (log-info "A tag nobody has fetched is not a release yet:~%  git push origin trunk --follow-tags"))
          #t)])))

;; ====== Agent skills ======

;; AGENTS.md is generated, never edited by hand.  The section has two halves:
;; the data below, which is this project's, and the task itself, which is not.
;; Another repository copies the whole section and replaces the data - the
;; header, the pinned skills (repository, commit, path, licence) and the
;; practices - and `maak agents' writes its own AGENTS.md.  Regeneration is
;; deterministic: the same pins and the same text produce the same file, byte
;; for byte, and it needs nothing but curl.  The skill URLs assume GitHub, so a
;; skill hosted elsewhere needs a URL of its own.

(define ponytail-commit
  "96608e078b2d5ea607c5c3b8b5a54d1c1fba6846")

(define tdd-commit
  "22f0b463e7a5e579904dd6211a520321035526f7")

;; Name, repository, commit, the path the repository keeps the skill at and the
;; licence.  A skill arrives whole: trimming it means scanning for headings, and
;; such a scan cannot tell a heading from a `##' line inside a code fence.
(define agent-skills
  (list (list "ponytail"
              "DietrichGebert/ponytail"
              ponytail-commit
              "skills/ponytail/SKILL.md"
              "MIT")
        (list "test-driven-development"
              "obra/superpowers"
              tdd-commit
              "skills/test-driven-development/SKILL.md"
              "MIT")))

(define agent-skills-dir
  "reports/agent-skills")

(define agents-header
  "# AGENTS.md

Generated by `maak agents` from the pinned skills and the practices in
`maak.scm`; edit that task, never this file.  The pins and the text are the whole
input, so regenerating gives the same document.  The repository's own rules win
over general advice, and the narrowest rule here wins over the broadest.
")

;; Practices this project keeps.  They are short on purpose: a rule a reader
;; checks in a second is a rule that gets followed.  The pinned skills are the
;; long form of the same habits.
(define agent-practices
  (list
   "## Documentation

- Every user-visible change reaches the documentation: the page that owns the
  feature, the manual page for a flag or an environment variable, and the
  release notes under the unreleased heading.
- Keep the table of contents in step with the headings.  A section with no entry
  is a section nobody finds.
- The guide is Org: one `*` heading per page, `**` for sections, `#+TITLE` and
  `#+EMAIL` at the top, a `CUSTOM_ID` on anything linked from elsewhere, and
  `file:` links between pages.
- Explain why and when, never what: the code already says what.  A docstring's
  first line works as a summary on its own.
- Spell an identifier the way the code spells it - the exact name, not a
  description of it.
- An example must run as written, copied from a real invocation.
- No promises about the future and no changelog in the guide; history lives in
  the release notes.
"
   "## Security

- No secrets in the tree.  Tokens, keys and passwords arrive through the
  environment, and no recipe, workflow or example embeds one.
- Validate at the edge: anything from a file, a report, a path or a subprocess
  is untrusted until it has been checked.
- Never build a shell string out of data.  Tasks pass argument lists, and Guile
  calls `(system \"program\" \"arg\")` or `open-pipe*`, never a command
  assembled with `string-append`.
- Do not `eval` or `read` input you did not write; parse with `(json)` or a
  reader built for the format.
- Escape what leaves the process: a name that came from input is escaped when
  it is written to XML, HTML or a data file.
- Fail closed.  A file that cannot be read is an error, not an empty result.
- Input never chooses the path of a written file; writes stay inside the
  directory reserved for them.
- A dependency is a security decision: it must be needed, MIT compatible and
  pinned.
- Report a vulnerability privately, not in a public issue.
"
   "## Performance

- Measure first.  A before and after belongs in the benchmark, and a speedup
  claimed without a number is not a speedup.
- Prefer not doing the work: cache it, skip it, batch it, or delete the call,
  before making the call faster.
- Then the algorithm, then the data structure (hash table, vector), then the
  micro-optimisation.  In that order, for that reason.
- Guile specifics: keep module resolution and long `assoc` chains out of loops,
  use `#:declarative?` modules and compiled `.go` files at startup, and reach
  for `statprof` instead of guessing where the time goes.
- A shortcut that buys speed costs clarity; it gets a measurement and a
  `shortcut:` comment saying what it costs and when to revisit it.
- Coverage instrumentation is slow by design: iterate without it, and measure
  before finishing.
"
   "## Architecture decisions

- A decision that is expensive to reverse gets a short record: the context, the
  decision, the consequences, and the alternatives that lost.  A small decision
  belongs in the commit body instead.
- Two paragraphs beat a design document; record the choice while it is still a
  choice, not after it has become a fact.
- An accepted record is not rewritten.  Supersede it with a new one and link the
  two directions.
- The record lives next to its subject: the documentation for anything a user
  would notice, the release notes for the release-level result.
- Changes to the public API, a file format, the pipeline or the licence get this
  treatment at a minimum in the commit body.
"
   "## Semantic versioning

- The project follows SemVer 2.0.0 for its public API: the exported functions,
  the CLI flags and environment variables, and the shape of its file formats.
- A breaking change bumps MAJOR, a new feature MINOR, a fix PATCH.  A new export
  is MINOR; removing or changing one is MAJOR.
- One version string, named everywhere it appears: the source, the build
  recipes, the manual page and the packaging.
- A release is a dated release-notes section, an annotated `vX.Y.Z` tag on the
  release commit, and a packaging checksum updated afterwards from the published
  archive.
"
   "## Conventional commits

- `type(scope): summary`, imperative, lower case, no full stop, about seventy
  characters.
- Types in use: `feat`, `fix`, `perf`, `refactor`, `test`, `docs`, `build`, `ci`,
  `chore`.  A `!` after the type or a `BREAKING CHANGE:` footer marks a MAJOR
  change, and says what breaks.
- The subject says what changed.  The body says why, and what was rejected.
- One logical change per commit: a refactor and a fix travel apart, so either
  can be reverted alone.
- Run the full validation task before committing, and never commit a red suite
  without saying so in the message.
- Reference the issue in the footer - `Closes #12` - not in the subject.
"
   "## Functional programming and immutability

- Pure functions in the core, effects at the edges.  Whatever touches the file
  system or the clock sits at the edge; the core does not.
- Prefer `let` and new values to `set!`.  Build results with `map`, `filter`,
  `fold` and named `let`, not with index loops that push into a list.
- A record is a value: construct a new one instead of mutating a shared one, and
  pass configuration as arguments or parameters rather than as globals.
- Handle an exception at the boundary: catch it there, turn it into a result
  record, and let the caller decide what it means.
- A function that both computes and prints is two functions.
- Temporary effects - a changed directory, a bound environment variable - go
  through `dynamic-wind`.
- Prefer the expression style: `if` and `cond` that return a value, not a branch
  that assigns one.
"
   "## Do not reinvent the wheel

- Guile's standard library first: `(ice-9 ...)` for the runtime, `(srfi srfi-1)`
  for lists, `(srfi srfi-9)` for records, `(srfi srfi-13)` for strings, `(json)`
  for JSON.  The project already depends on all of them.
- Then this codebase: read the existing modules before writing a helper, and use
  the one that is nearly right instead of adding a second one.
- A new dependency needs a reason the standard library cannot meet, a licence
  the project can carry, and a paragraph in the commit body.
- Prefer deleting a special case to writing code that handles it.
- The best diff removes lines and keeps the behaviour; the second best is a
  small diff that is obvious a year later.
"))

(define (slurp path)
  "Return the whole of @var{path} as a string."
  (call-with-input-file path
    (lambda (port)
      (let loop ((lines '())
                 (line (read-line port)))
        (if (eof-object? line)
            (string-concatenate-reverse lines)
            (loop (cons (string-append line "\n") lines)
                  (read-line port)))))))

(define (fetch-skill name repository commit path)
  "Download one skill pinned at @var{commit}, into the reports tree.

  Returns the skill's text."
  (let ((target (~ "~a/~a.md" agent-skills-dir name))
        (url (~ "https://raw.githubusercontent.com/~a/~a/~a"
                repository commit path)))
    (run (list "curl" "--fail" "--silent" "--show-error" "--location"
               "--output" target url)
         #:verbose? #t)
    (slurp target)))

(define (agents)
  "Regenerate AGENTS.md from the pinned skills and the practices."
  (run (list "mkdir" "-p" agent-skills-dir))
  ;; Every download happens before the file is opened, so a fetch that fails
  ;; leaves the previous AGENTS.md in place rather than a half-written one.
  (let ((skills (map (lambda (skill)
                       (append skill
                               (list (fetch-skill (list-ref skill 0)
                                                  (list-ref skill 1)
                                                  (list-ref skill 2)
                                                  (list-ref skill 3)))))
                     agent-skills)))
    (call-with-output-file "AGENTS.md"
      (lambda (port)
        (display agents-header port)
        (for-each (lambda (skill)
                    (format port
                            "~%## ~a~%~%`~a` at `~a`, `~a`, ~a licensed.~%~%"
                            (list-ref skill 0)
                            (list-ref skill 1)
                            (list-ref skill 2)
                            (list-ref skill 3)
                            (list-ref skill 4))
                    (display (list-ref skill 5) port))
                  skills)
        (for-each (lambda (practice)
                    (newline port)
                    (display practice port))
                  agent-practices)))))

;; ====== Releases ======
;;
;; One ritual, the same in every repository that keeps this block:
;;
;;   maak version        the version this checkout would be released as
;;   maak version-check  do the files that name the version name the same one?
;;   maak sync-version   write the version source's version into its copies
;;   maak release [X.Y.Z] [NOTES]
;;                       the whole ritual: the copies, the notes, the gate, the
;;                       commit, the tag, the push, and the release on the forge
;;   maak checksums      write the published archive's sha256 into the recipes
;;                       that carry one, which needs the tag to exist
;;
;; The version is written by hand once, in the version source.  Every other
;; place that cannot read it carries a copy, found by a regular expression
;; rather than by a line number, and only the captured span is ever rewritten,
;; so each file keeps its own wording, quoting and alignment.  A pattern that
;; stops matching is reported instead of silently checking nothing.
;;
;; The tasks are `version', `version-check', `sync-version', `release' and
;; `checksums'; the procedures they are made of are hidden from the listings.

;; ---- What this repository calls things ------------------------------------

(define package-name "sift")

;; The file the version is written by hand in, and the pattern that finds it
;; there -- the first group is the version.  #f when the repository keeps no
;; version of its own; then the newest tag is the version and `maak release
;; X.Y.Z' is how it moves.
(define version-source "src/sift/records.scm")
(define version-source-pattern
  "\"([0-9]+\\.[0-9]+\\.[0-9]+)\"")

;; Every other file that carries the version, and the pattern that finds it
;; there.  The first group of each pattern is the version.
(define version-copies
  '(
    ("action.yml" . "jjba23/sift@v([0-9]+\\.[0-9]+\\.[0-9]+)")
    (".pre-commit-hooks.yaml" . "rev: v([0-9]+\\.[0-9]+\\.[0-9]+)")
    ("docs/tutorial.org" . "sift ([0-9]+\\.[0-9]+\\.[0-9]+)")
    ;; The samples a reader copies pin the tag they were written against: the
    ;; action's `uses', the reusable workflow's `uses' and the pre-commit
    ;; `rev'.  They are matched by their own wording rather than by a bare
    ;; `vX.Y.Z', because a page that names a version of something else is not a
    ;; quotation of this one.
    ("docs/editors.org" . "sift ([0-9]+\\.[0-9]+\\.[0-9]+)")
    ("docs/editors.org" . "jjba23/sift@v([0-9]+\\.[0-9]+\\.[0-9]+)")
    ("docs/editors.org" . "jjba23/sift/\\.github/workflows/sift\\.yml@v([0-9]+\\.[0-9]+\\.[0-9]+)")
    ("docs/budgets.org" . "jjba23/sift/\\.github/workflows/sift\\.yml@v([0-9]+\\.[0-9]+\\.[0-9]+)")
    ("docs/editors.org" . "rev: v([0-9]+\\.[0-9]+\\.[0-9]+)")
    ;; The extension the packaging command writes is named for the release.
    ("docs/editors.org" . "sift-([0-9]+\\.[0-9]+\\.[0-9]+)\\.vsix")
    ;; The distribution recipes are commands, and a command that names the
    ;; release it builds is a command that goes stale: both of them open with
    ;; `version=X.Y.Z'.
    ("docs/installation.org" . "version=([0-9]+\\.[0-9]+\\.[0-9]+)")
    (".github/workflows/sift.yml" . "sift\\.yml@v([0-9]+\\.[0-9]+\\.[0-9]+)")
    ;; The two editor packages state the version their own loader reads.
    ("emacs/sift.el" . "Version: ([0-9]+\\.[0-9]+\\.[0-9]+)")
    ("editors/vscode/package.json" . "\"version\": \"([0-9]+\\.[0-9]+\\.[0-9]+)\"")
    ;; The distribution recipes name the release they package.  The checksum
    ;; each of them carries cannot be written before the archive exists, so it
    ;; is the `checksums' task that writes it, from the published tag.
    ("packaging/opensuse/sift.spec" . "Version:[ \t]+([0-9]+\\.[0-9]+\\.[0-9]+)")
    ("packaging/void/template" . "version=([0-9]+\\.[0-9]+\\.[0-9]+)")
    ;; The rule catalogue is generated from the same records, and names the
    ;; version in the sentence that counts the rules; `maak docs' rewrites it
    ;; whole, which a release cannot wait for.
    ("docs/rules.org" . "rules in sift ([0-9]+\\.[0-9]+\\.[0-9]+)")))

;; The file the release notes are kept in, the level its release headings are
;; written at, and the heading its notes sit under.  #f when the repository
;; keeps no notes of its own.
(define changelog-file #f)
(define changelog-level "*")

;; The Debian changelog and the distribution recipe whose %changelog is a list
;; of releases.  Both are a release of their own and are written here so that
;; the packages a distribution builds are the release and not the one before
;; it.
(define debian-changelog-file "packaging/debian/changelog")
(define spec-file "packaging/opensuse/sift.spec")

;; What has to pass before the release commit is made, as tasks of this file.
;; The CI job runs these and calls them its gates; a release that skipped one
;; shipped a tree the pipeline rejected, so the list is the pipeline's list and
;; not a shorter one.
(define release-gate '("test" "check" "self-check" "fixture-check"))

;; #t when the tag workflow publishes the release itself, with the artefacts
;; that repository ships; #f when `maak release' opens it on the forge.
(define release-by-workflow? #f)

;; Files whose *name* carries the version -- a badge that shows it, a formula
;; that is matched by it -- are listed here as the directory they live in and
;; the prefix their name carries, and `sync-version' renames them: rewriting the
;; references without renaming the file would leave a link to nothing.
(define version-paths '())

;; A file that records the version and has to be regenerated rather than
;; written -- a lock file naming the package's own version -- is refreshed by
;; this command once the copies are written.  `()' where there is none.
(define version-refresh '())

;; The library's own helpers, bound under names of this block's making: a
;; repository is free to name a task `run' or `git', and such a task would
;; otherwise be what this ritual called.
(define release-run (@ (maak maak) run))
(define release-capture (@ (maak maak) capture))
;; The release rewrites whole files, and Maak's reader and writer take the
;; process encoding: a Guile whose locale did not install turns the © of a
;; copyright line into ?? on the way back.  A release is text, so both ports
;; are UTF-8 by name, whatever the machine's locale says.
(define (release-read file)
  "Return the UTF-8 text of FILE, or #f when it is not in the tree."
  (and (file-exists? file)
       (call-with-input-file file
         (lambda (port)
           (set-port-encoding! port "UTF-8")
           (get-string-all port)))))
(define (release-write file content)
  "Write CONTENT to FILE as UTF-8, and return FILE."
  (let ((port (open-file file "w")))
    (set-port-encoding! port "UTF-8")
    (display content port)
    (close-port port))
  file)
(define release-move (@ (maak maak) mv))
(define release-git (@ (maak maak) git))
(define release-git-output (@ (maak maak) git-output))
(define release-git-tags (@ (maak maak) git-tags))
(define release-git-tag (@ (maak maak) git-tag))
(define release-git-describe-tag (@ (maak maak) git-describe-tag))
(define release-git-dirty? (@ (maak maak) git-dirty?))

;; ---- Reading and writing the version --------------------------------------

(define (release-text file)
  "Return the whole of FILE, or #f when the checkout does not keep it."
  (and file (file-exists? file) (release-read file)))

(define (release-match pattern text)
  "Return the version PATTERN finds in TEXT, or #f."
  (let ((found (and text (string-match pattern text))))
    (and found (match:substring found 1))))

(define (release-rewrite pattern text version)
  "Return TEXT with the span PATTERN captures replaced by VERSION."
  (regexp-substitute/global
   #f pattern text 'pre
   (lambda (match)
     (regexp-substitute/global #f "[0-9]+\\.[0-9]+\\.[0-9]+"
                               (match:substring match 0)
                               'pre version 'post))
   'post))

(define (release-version)
  "Return the version this checkout would be released as.

The version source answers, and a repository that keeps none is released as
the newest tag says."
  (or (release-match version-source-pattern (release-text version-source))
      (let ((tag (release-git-describe-tag)))
        (if (and tag (not (string=? tag "")))
            (let ((bare (if (string-prefix? "v" tag)
                            (substring tag 1)
                            tag)))
              (if (release-match "([0-9]+\\.[0-9]+\\.[0-9]+)" bare)
                  (release-match "([0-9]+\\.[0-9]+\\.[0-9]+)" bare)
                  (task-error "release: the newest tag (~a) names no version"
                              #:args (list tag)
                              #:hint "Name the version source, or tag a version.")))
            (task-error "release: this checkout names no version"
                        #:hint "Write one in the version source, or tag one.")))))

(define (release-disagreements version)
  "Return the copies that do not say VERSION, as (FILE . WHAT IT SAYS)."
  (let loop ((sites version-copies) (found '()))
    (if (null? sites)
        (reverse found)
        (let* ((site (car sites))
               (file (car site))
               (text (release-text file))
               (said (release-match (cdr site) text)))
          (cond ((not text)
                 (loop (cdr sites)
                       (cons (cons file "is not in the working tree") found)))
                ((not said)
                 (loop (cdr sites)
                       (cons (cons file "has no version this task can find")
                             found)))
                ((string=? said version) (loop (cdr sites) found))
                (else (loop (cdr sites) (cons (cons file said) found))))))))

(define (release-rename-in dir prefix names version)
  "Rename the NAMES under DIR that carry PREFIX and another version."
  (let loop ((names names) (renamed '()))
    (if (null? names)
        renamed
        (let* ((name (car names))
               (wanted (~ "^~a([0-9]+\\.[0-9]+\\.[0-9]+)" (regexp-quote prefix)))
               (found (string-match wanted name)))
          (if (and found (not (string=? (match:substring found 1) version)))
              (let* ((start (match:start found 1))
                     (end (match:end found 1))
                     (target (~ "~a~a~a"
                                (substring name 0 start)
                                version
                                (substring name end))))
                (release-move (~ "~a/~a" dir name) (~ "~a/~a" dir target))
                (loop (cdr names)
                      (cons (cons (~ "~a/~a" dir name) (~ "~a/~a" dir target))
                            renamed)))
              (loop (cdr names) renamed))))))

(define (release-rename! version)
  "Rename every file whose name carries another version, and return the pairs.

A missing directory is not an error: a project that keeps no badge keeps no
directory either, and a checkout is allowed to be a source tarball."
  (let loop ((places version-paths) (renamed '()))
    (if (null? places)
        (reverse renamed)
        (let* ((place (car places))
               (dir (car place))
               (prefix (cdr place))
               (names (if (file-exists? dir)
                          (string-split
                           (string-trim-both (release-capture (~ "ls -1 ~a" dir)))
                           #\newline)
                          '())))
          (loop (cdr places)
                (append (reverse (release-rename-in dir prefix names version))
                        renamed))))))

(define (release-stale-names version)
  "Return the files whose name carries a version other than VERSION."
  (let loop ((places version-paths) (stale '()))
    (if (null? places)
        (reverse stale)
        (let* ((place (car places))
               (dir (car place))
               (prefix (cdr place))
               (names (if (file-exists? dir)
                          (string-split
                           (string-trim-both (release-capture (~ "ls -1 ~a" dir)))
                           #\newline)
                          '())))
          (loop (cdr places)
                (append (reverse
                         (release-stale-in dir prefix names version))
                        stale))))))

(define (release-stale-in dir prefix names version)
  "Return the NAMES under DIR whose PREFIX is followed by another version."
  (let loop ((names names) (stale '()))
    (if (null? names)
        stale
        (let* ((name (car names))
               (wanted (~ "^~a([0-9]+\\.[0-9]+\\.[0-9]+)" (regexp-quote prefix)))
               (found (string-match wanted name)))
          (if (and found
                   (not (string=? (match:substring found 1) version)))
              (loop (cdr names) (cons (~ "~a/~a" dir name) stale))
              (loop (cdr names) stale))))))

(define (release-sync! version)
  "Write VERSION into every copy, and return the files that changed."
  (let loop ((sites version-copies) (changed '()))
    (if (null? sites)
        (reverse changed)
        (let* ((site (car sites))
               (file (car site))
               (text (release-text file)))
          (if (not text)
              (loop (cdr sites) changed)
              (let ((rewritten (release-rewrite (cdr site) text version)))
                (if (string=? text rewritten)
                    (loop (cdr sites) changed)
                    (begin
                      (release-write file rewritten)
                      (loop (cdr sites) (cons file changed))))))))))

;; ---- The words a release carries ------------------------------------------

(define (release-refresh!)
  "Regenerate the files that record the version rather than carry a copy."
  (unless (null? version-refresh)
    (release-run version-refresh #:verbose? #t)))

(define (release-indent text)
  "Return TEXT as the body of an Org bullet, its later lines indented."
  (let ((lines (string-split (string-trim-both text) #\newline)))
    (string-join
     (cons (car lines) (map (lambda (line) (~ "  ~a" line)) (cdr lines)))
     "\n")))

(define (release-day) (string-trim-both (release-capture "date +%Y-%m-%d")))

(define (release-stamp) (string-trim-both (release-capture "date -R")))

(define (release-maintainer)
  "Return the name and address a changelog entry is signed with."
  (~ "~a <~a>"
     (string-trim-both (release-git-output (list "config" "user.name")))
     (string-trim-both (release-git-output (list "config" "user.email")))))

(define (release-changelog-heading text)
  "Return the match of the first release heading in TEXT, or #f.

A release heading is `** v1.2.3' -- the level this file says its releases are
written at, and a version that may carry the `v' the file gives it.  It is
found by walking the matches rather than by anchoring with `^', which this
regexp engine reads as the start of the whole string rather than of a line."
  (let ((pattern (~ "~a(v?)([0-9]+\\.[0-9]+\\.[0-9]+)"
                    (regexp-quote (string-append changelog-level " ")))))
    (let loop ((offset 0))
      (let ((found (string-match pattern text offset)))
        (cond ((not found) #f)
              ((or (= (match:start found) 0)
                   (char=? (string-ref text (1- (match:start found))) #\newline))
               found)
              (else (loop (+ 1 (match:start found)))))))))

(define (release-changelog! version notes)
  "Write the entry for VERSION into the changelog, where the releases begin.

Returns the file when it changed, and #f when the repository keeps no notes or
the entry was already there."
  (let ((text (release-text changelog-file)))
    (if (not text)
        #f
        (let* ((heading (release-changelog-heading text))
               (prefix (if heading (match:substring heading 1) ""))
               (wanted (~ "~a ~a~a" changelog-level prefix version))
               (entry (~ "~a ~a~a (~a)\n\n~a* Changed\n\n- ~a\n\n"
                         changelog-level prefix version (release-day)
                         changelog-level (release-indent notes))))
          (if (string-contains text wanted)
              #f
              (if heading
                  (begin
                    (release-write changelog-file
                                   (~ "~a~a~a"
                                      (substring text 0 (match:start heading))
                                      entry
                                      (substring text (match:start heading))))
                    changelog-file)
                  (task-error "release: ~a has no release heading this task can find"
                              #:args (list changelog-file)
                              #:hint "Write one as (** v0.0.1 (2026-01-01)).")))))))

(define (release-debian! version notes)
  "Write the Debian changelog entry for VERSION, signed and dated today."
  (let ((text (release-text debian-changelog-file)))
    (and text
         (let* ((package (or (release-match "^(\\S+) \\(" text) package-name))
                (entry (~ "~a (~a-1) unstable; urgency=medium\n\n  * ~a\n\n -- ~a  ~a\n\n"
                          package version (release-indent notes)
                          (release-maintainer) (release-stamp))))
           (release-write debian-changelog-file (~ "~a~a" entry text))
           debian-changelog-file))))

(define (release-spec! version notes)
  "Write the %changelog entry for VERSION into the distribution recipe."
  (let ((text (release-text spec-file))
        ;; The recipe's dates are read in the C locale whatever the machine
        ;; says, so `rpm -q --changelog' reads the same everywhere.
        (stamp (string-trim-both (release-capture "LC_ALL=C date +'%a %b %d %Y'"))))
    (and text (string-contains text "%changelog")
         (let* ((at (+ (string-contains text "%changelog")
                       (string-length "%changelog")))
                (entry (~ "\n* ~a ~a - ~a\n- ~a"
                          stamp (release-maintainer) version
                          (release-indent notes))))
           (release-write spec-file (~ "~a~a~a"
                                    (substring text 0 at)
                                    entry
                                    (substring text at)))
           spec-file))))

(define (release-notes-text version notes)
  "Return the release notes for VERSION, read from a file when NOTES names one."
  (let ((notes (and notes (string-trim-both notes))))
    (cond ((not notes) "A version bump; nothing else changed.")
          ((file-exists? notes) (string-trim-both (read-file notes)))
          (else notes))))

(define (release-body version notes)
  "Return the body the release is published with.

A repository that keeps no notes file has none to point at, so the sentence
says what that checkout does instead of describing one it does not have."
  (~ "## Changed\n\n- ~a\n\n## Notes\n\n~a ~a: ~a\n"
     (release-indent notes) package-name version
     (if changelog-file
         "the notes are the changelog's, and the tag is on the commit that wrote them."
         "the notes are also in the Debian changelog and the recipe's %changelog, which the release commit wrote.")))

;; ---- The gate, the commit, the tag, the push, the release -----------------

(define (release-gate!)
  "Run every task the release has to pass, in the order they are named."
  (for-each (lambda (task) (release-run (list "maak" task) #:verbose? #t))
            release-gate))

(define (release-commit! version notes)
  "Commit the release VERSION, and return what was committed.

A repository whose version lives in the tag has nothing to write into the tree,
and the release commit is still the record the tag points at, so it is allowed
to be empty.  The subject is the one every release commit before it carries,
which is what `git log --oneline` reads as the release."
  (let ((message (~ "chore(release): v~a\n\nWrite ~a into the files that carry the version, and the notes\nthat say what the release is.\n\n~a"
                    version version notes)))
    (release-git (list "commit" "--allow-empty" "--all" "-m" message) #:verbose? #t)
    message))

(define (release-tag! version)
  "Tag the release commit, and return the tag."
  (let ((tag (~ "v~a" version)))
    (if (member tag (release-git-tags))
        (task-error "release: ~a is already a tag; bump the version first"
                    #:args (list tag)
                    #:hint "Write the next version into the version source.")
        (begin
          (release-git-tag tag #:message (~ "~a ~a" package-name version))
          tag))))

(define (release-publish! version notes)
  "Push the release, and open it on the forge unless the tag workflow does."
  (let* ((tag (~ "v~a" version))
         (branch (string-trim-both
                  (release-git-output (list "rev-parse" "--abbrev-ref" "HEAD")))))
    (release-git (list "push" "origin" branch) #:verbose? #t)
    (release-git (list "push" "origin" tag) #:verbose? #t)
    (if release-by-workflow?
        (log-info "Tagged ~a; the tag workflow publishes the release." tag)
        (begin
          (release-run (list "gh" "release" "create" tag
                     "--title" (~ "~a ~a" package-name version)
                     "--notes" (release-body version notes))
               #:verbose? #t)
          (log-info "Released ~a ~a." package-name version)))))

;; ---- The tasks ------------------------------------------------------------

(define (version)
  "Print the version this checkout would be released as."
  (log-info "~a ~a" package-name (release-version)))

(define (version-check)
  "Check that every file that names the version names the same one.

This is the reading half of `sync-version', and what a pipeline runs: a copy
that drifted is a release that would ship two answers to what it is."
  (let* ((version (release-version))
         (wrong (append (release-disagreements version)
                        (map (lambda (file)
                               (cons file "is named for another version"))
                             (release-stale-names version)))))
    (if (null? wrong)
        (log-info "Every file that names the version says ~a~a."
                  version
                  (if (null? version-copies)
                      ""
                      (~ " (~a file~a)"
                         (length version-copies)
                         (if (= 1 (length version-copies)) "" "s"))))
        (begin
          (for-each (lambda (each)
                      (log-error "~a says ~a" (car each) (cdr each)))
                    wrong)
          (task-error "version-check: ~a file(s) disagree with ~a"
                      #:args (list (length wrong) version)
                      #:hint "Run `maak sync-version' to write the copies.")))))

(define (sync-version)
  "Write the version source's version into every file that carries a copy."
  (let* ((version (release-version))
         (changed (release-sync! version))
         (renamed (begin (release-refresh!) (release-rename! version))))
    (when (null? changed)
      (log-info "Every copy already says ~a." version))
    (for-each (lambda (file) (log-info "Wrote ~a into ~a." version file))
              changed)
    (for-each (lambda (pair)
                (log-info "Renamed ~a to ~a." (car pair) (cdr pair)))
              renamed)))

;; ---- The checksums of a published archive --------------------------------

;; The recipes that carry the sha256 of the published archive, and the shape it
;; takes in each.  The first group of the pattern is the hash.
(define checksum-copies
  '(("Formula/sift.rb" . "sha256 \"([0-9a-f]{64})\"")
    ("packaging/void/template" . "checksum=([0-9a-f]{64})")))

;; The formula is also the one recipe whose `url' names the archive, and a hash
;; that describes one archive beside a URL that names another installs the
;; wrong release without saying so.
(define archive-copies
  '(("Formula/sift.rb" . "v([0-9]+\\.[0-9]+\\.[0-9]+)\\.tar\\.gz")))

(define (checksum-rewrite pattern text hash)
  "Return TEXT with the sha256 PATTERN captures replaced by HASH.

`release-rewrite' rewrites a version and a hash is not one: what it finds inside
the copy it was given is a run of hex digits, so that is what is replaced here,
and the `sha256 \"' or `checksum=' around it stays as it was written."
  (regexp-substitute/global
   #f pattern text 'pre
   (lambda (match)
     (regexp-substitute/global #f "[0-9a-f]{64}" (match:substring match 0)
                               'pre hash 'post))
   'post))

(define (recipe-write! file pattern rewrite)
  "Write what REWRITE makes of the text of FILE, and say what changed.

PATTERN is asked whether the copy is there before anything is written: a
pattern that has stopped matching is a recipe left naming the release before
this one, and a task that quietly found nothing would be that recipe's alibi."
  (let ((text (release-text file)))
    (unless text
      (task-error "checksums: no ~a in the working tree" #:args (list file)))
    (let ((was (release-match pattern text)))
      (unless was
        (task-error "checksums: ~a has nothing `~a' finds" #:args (list file pattern)
                    #:hint "Check the pattern beside it in maak.scm."))
      (let ((rewritten (rewrite text)))
        (if (string=? text rewritten)
            (log-info "checksums: ~a already says ~a" file was)
            (begin
              (release-write file rewritten)
              (log-info "checksums: ~a said ~a and now says ~a"
                        file was (release-match pattern rewritten))))))))

(define (sha256-of file)
  "Return the sha256 of FILE.

`sha256sum' is coreutils and `shasum' is what macOS ships, so the second is
asked when the first is not there; a machine with neither fails with
sha256sum's error rather than with a hash of nothing.  The file is handed to the
shell as an argument rather than written into the script, so a path with a space
in it stays one word."
  (string-trim-both
   (release-capture
    (~ "sh -c 'sha256sum \"$1\" 2>/dev/null || shasum -a 256 \"$1\"' sh ~a"
       (shell-quote file)))))

(define (checksums)
  "Write the published archive's sha256 into the recipes that carry one.

The hash of a release's archive cannot be written before the archive exists, so
it is not one of the copies `maak release' writes: this runs after the tag is
pushed and reads the file a package manager downloads and checks.  The Homebrew
formula's `url' is written here too, beside the hash that describes the same
archive, so the two never name different releases.

Nothing is committed: what changed is printed, and `git diff' says whether it
is worth a commit named `build(packaging)'."
  (let* ((version (release-version))
         (tag (~ "v~a" version))
         (url (~ "https://github.com/jjba23/sift/archive/refs/tags/~a.tar.gz" tag))
         (archive (~ "~a/sift-~a.tar.gz" (or (getenv "TMPDIR") "/tmp") version)))
    (unless (member tag (release-git-tags))
      (task-error "checksums: ~a is not a tag in this checkout" #:args (list tag)
                  #:hint "Push the release first: `git push origin trunk --follow-tags'."))
    (log-info "checksums: reading ~a" url)
    (release-run (list "curl" "--fail" "--silent" "--show-error" "--location"
                       "--output" archive url)
                 #:verbose? #t)
    (let ((hash (car (string-tokenize (sha256-of archive)))))
      (delete-file archive)
      (log-info "checksums: ~a is ~a" tag hash)
      (for-each (lambda (copy)
                  (recipe-write! (car copy) (cdr copy)
                                 (lambda (text)
                                   (release-rewrite (cdr copy) text version))))
                archive-copies)
      (for-each (lambda (copy)
                  (recipe-write! (car copy) (cdr copy)
                                 (lambda (text)
                                   (checksum-rewrite (cdr copy) text hash))))
                checksum-copies)
      #t)))

(define* (release #:optional version notes)
  "Cut a release: the copies, the notes, the gate, the commit, the tag, the push.

With VERSION, the version moves to it first -- written into the version source
-- and without one the version already written is released.  NOTES is what the
release says about itself: a sentence, or the name of a file that holds it.
They go into the changelog, the Debian changelog, the distribution recipe, and
the release on the forge.

The worktree has to be clean before this runs, so that the release commit is
the release and not everything a reader had in progress.  A version whose tag
already exists is refused rather than retagged, and a release whose gate fails
is not committed at all."
  (when (release-git-dirty?)
    (task-error "release: the worktree is not clean"
                #:hint "Commit or stash what is in progress, then run it again."))
  (let* ((version (if version
                      (begin
                        (unless (release-match "^([0-9]+\\.[0-9]+\\.[0-9]+)$" version)
                          (task-error "release: ~a does not look like a version"
                                      #:args (list version)
                                      #:hint "Name one as X.Y.Z."))
                        (when version-source
                          (let ((text (release-text version-source)))
                            (unless text
                              (task-error "release: no ~a in the working tree"
                                          #:args (list version-source)))
                            (release-write version-source
                                        (release-rewrite version-source-pattern
                                                         text version))))
                        version)
                      (release-version)))
         (tag (~ "v~a" version))
         (notes (release-notes-text version notes)))
    (when (member tag (release-git-tags))
      (task-error "release: ~a is already a tag; bump the version first"
                  #:args (list tag)
                  #:hint "Run `maak release X.Y.Z' with the next version."))
    (log-info "Releasing ~a ~a." package-name version)
    (release-sync! version)
    (release-refresh!)
    (release-rename! version)
    (release-changelog! version notes)
    (release-debian! version notes)
    (release-spec! version notes)
    (let ((wrong (release-disagreements version)))
      (unless (null? wrong)
        (for-each (lambda (each) (log-error "~a says ~a" (car each) (cdr each)))
                  wrong)
        (task-error "release: the copies do not agree on ~a" #:args (list version))))
    (release-gate!)
    (release-commit! version notes)
    (release-tag! version)
    (release-publish! version notes)))

;; The procedures above are what the tasks are made of, not tasks of their own:
;; the module's export list names the four tasks a project runs, and maak reads
;; the task list from it.
