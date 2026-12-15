#
# spec file for package sift
#
# Copyright (c) 2026 SUSE LLC and contributors
#
# All modifications and additions to the file contributed by third parties
# remain the property of their copyright owners, unless otherwise agreed
# upon. The license for this file, and modifications and additions to the
# file, is the same license as for the pristine package itself (unless the
# license for the pristine package is not an Open Source License, in which
# case the license is the MIT License). An "Open Source License" is a
# license that conforms to the Open Source Definition (Version 1.9)
# published by the Open Source Initiative.

# Please submit bugfixes or comments via http://bugs.opensuse.org/
#

# Scheme sources plus a POSIX sh launcher: there is no compiled binary to
# debug, so the empty -debugsource package is skipped.
%global debug_package %{nil}

Name:           sift
Version:        1.46.5
Release:        0
Summary:        Formatter and linter for Scheme, Racket, Emacs Lisp and Common Lisp
License:        MIT
URL:            https://github.com/jjba23/sift
Source0:        %{name}-%{version}.tar.gz
BuildRequires:  pkgconfig(guile-3.0)
Requires:       guile
Requires:       bash
Requires:       coreutils

# Guile is the whole interpreter sift needs.  bash and coreutils are what the
# pre-commit hook `sift install-hooks' writes and the pipelines its output is
# meant for assume.  gzip, curl and tar buy one feature each -- reading a
# compressed source, and fetching a standard library the documentation names as
# an archive -- and sift reports a missing program and skips the feature, so
# they are not required here.

%description
sift formats and lints Scheme, Racket, Emacs Lisp and Common Lisp without
losing a byte: every comment, blank line and reader prefix is read into a node
of its own, so formatting is reversible and idempotent, and the dialect a file
is written in decides which rules apply to it.

The same tree answers a pipeline and an editor: reports as text, JSON, SARIF or
GitHub annotations, YAML configuration that is data rather than code, a
catalogue of checkers that can be queried one by one, a pre-commit hook, and a
language server over the reader.

%prep
%autosetup -n %{name}-%{version}

%build
# Nothing to build: the program is Scheme sources plus a launcher, and the
# sources are byte-compiled during %install so that they land in the
# interpreter's compiled-module directory.

%install
# Both directories are asked of Guile's pkg-config file rather than assumed, so
# the modules land where this distribution's Guile looks for them.
SITE_PATH="$(pkg-config --variable=sitedir guile-3.0)"
SITE_DIR="%{buildroot}$SITE_PATH"
CCACHE_DIR="%{buildroot}$(pkg-config --variable=siteccachedir guile-3.0)"

mkdir -p "$SITE_DIR/sift" "$CCACHE_DIR/sift"
cp -r src/sift/. "$SITE_DIR/sift/"

# Byte-compile every module so that loading it does not compile it again on
# first use.
find "$SITE_DIR/sift" -name '*.scm' | while read -r scm_file; do
  rel_path="${scm_file#$SITE_DIR/}"
  go_file="$CCACHE_DIR/${rel_path%.scm}.go"
  mkdir -p "$(dirname "$go_file")"
  guild compile -L "$SITE_DIR" -o "$go_file" "$scm_file"
done

install -D -m 0755 bin/sift %{buildroot}%{_bindir}/sift
install -D -m 0644 packaging/sift.1 %{buildroot}%{_mandir}/man1/sift.1

# The launcher puts $here/../src on Guile's load path, which is right in a
# checkout and wrong under /usr/bin; the installed copy names the directory its
# modules went to instead, and $SIFT_LOAD_PATH still takes precedence.
sed -i "s|\"\$here/../src\"|\"$SITE_PATH\"|" %{buildroot}%{_bindir}/sift

# Upstream's suite needs Veritas, which is not packaged here, so there is no
# %check: the sources are byte-compiled above and that is the whole build.

%files
%license LICENSE
%doc README.org docs
%{_bindir}/sift
# openSUSE compresses the page during the build, so the name it has in the
# package is sift.1.gz.
%{_mandir}/man1/sift.1*
%dir %{_datadir}/guile
%dir %{_datadir}/guile/site
%dir %{_datadir}/guile/site/3.0
%{_datadir}/guile/site/3.0/sift
%dir %{_libdir}/guile
%dir %{_libdir}/guile/3.0
%dir %{_libdir}/guile/3.0/site-ccache
%{_libdir}/guile/3.0/site-ccache/sift

%changelog
* Tue Dec 15 2026 Josep Bigorra <jjbigorra@gmail.com> - 1.46.5
- The language server keeps no copy of the buffer alive after a check, so a session left open for a long time stops growing without bound; thanks to @FuncProgLinux, whose report and patch this is (#38). The browser build compiles again under Hoot 0.10.0: the core asks `(sift strings)` for the four names Hoot's SRFI-13 re-exports without binding.
* Mon Dec 14 2026 Josep Bigorra <jjbigorra@gmail.com> - 1.46.4
- A file with a bare `:' in a parameter list crashed `sift lint' in `docstring-texinfo': the reader kept `#<unspecified>' as that atom's package marker, and every `string=?' over a marker died on it. A colon at the front of a name is no package marker now.
* Sun Dec 13 2026 Josep Bigorra <jjbigorra@gmail.com> - 1.46.3
- The formatter and the language server read and write source files as UTF-8 by name, so a Guile whose locale did not install no longer turns the © of a copyright line or a non-ASCII string literal into ?? on `sift format --write`. A regression test runs the launcher under LC_ALL=C. `maak fmt` now formats with the pinned sift, and `maak release` runs the checks the pipeline runs -- test, check, self-check and fixture-check -- before it commits and tags, so a release cannot ship a tree CI rejects.
* Sun Dec 13 2026 Josep Bigorra <jjbigorra@gmail.com> - 1.46.2
- The manual moves into docs/: the README becomes a front page, and the installation chapter, the first session and the browser report become pages of their own. New pages cover AI agents and the deterministic loop they run, lint budgets and the sift.yaml a team standardises on -- heks-linux's maak lint is the worked example -- and the tools sift reads, feeds and ships through, each linked to its own documentation.
* Fri Dec 11 2026 Josep Bigorra <jjbigorra@gmail.com> - 1.46.1
- guile-dokgen 0.26.0: the reference this repository publishes is generated by a page that opens in about an eighth of the time it did, says where the reader is, and fits the map of a library to the page.
* Fri Dec 11 2026 Josep Bigorra <jjbigorra@gmail.com> - 1.46.0
- A new flag, `--compiler`, adds the dialect's own compiler's opinion to `sift lint` and `sift ci`: a name nothing binds, a call with the wrong number of arguments, the two questions no rule can answer from one form at a time. Its findings take the name `compiler`, so `--severity`, `--exclude-checker compiler`, a `;; sift:disable-next-line compiler` comment and the JSON and SARIF documents treat them like any other finding. The flag is off by default, because the rules answer without running another program, and the compiler runs once per file. Thanks to Zhen-LinHuo (@Zhen-LinHuo), whose patch this is.
* Mon Dec 07 2026 Josep Bigorra <jjbigorra@gmail.com> - 1.45.1
- Pin Guix master and the channel that carries jointhefreeworld 2.0.14, relock the flake inputs, and name v1.45.0 in the formula and the Void template.
* Sun Dec 06 2026 Josep Bigorra <jjbigorra@gmail.com> - 1.45.0
- The browser build answers both of its questions from one read of the buffer: analyze returns the formatted text, whether it differs, and the findings, and Format asks it once instead of formatting and then linting the same buffer. A Check button (Ctrl-Shift-K) says whether the buffer would be reformatted without touching it, the status bar is a live region, and the footer names the extract shortcuts. Underneath, a rule that walked the top level of the file once per definition is gone: sift lint over this repository goes from 1198 ms to 938 ms, and lint of src/sift/lsp.scm from 445 ms to 363 ms.
* Sun Dec 06 2026 Josep Bigorra <jjbigorra@gmail.com> - 1.44.0
- Thirteen Emacs Lisp rules covering what package-lint asks of a package before it is published: the descriptor a package menu reads (commentary, summary, URL, version, keywords, Package-Requires, and the name provide has to repeat), a lexical-binding declaration below the first line, an autoload cookie on a private name, the key sequences the manual reserves, eval-after-load, and a literal .emacs.d written into a package. The tab lints elisp too, which the browser probe now asks.
* Sun Dec 06 2026 Josep Bigorra <jjbigorra@gmail.com> - 1.43.0
- A Debian, an openSUSE and a Void Linux recipe in packaging/: each byte-compiles the modules into the interpreter's site-ccache and installs the launcher and a manual page. maak release now writes the version into the recipes and their changelogs, and maak checksums writes the published archive's sha256 into the Homebrew formula and the Void template.
* Thu Dec 03 2026 Josep Bigorra <jjbigorra@gmail.com> - 1.42.4
- New upstream release: Common Lisp name resolution with package qualifiers and a 2,081-symbol SBCL index, `#'name` navigation, `defpackage`-aware linting and compiler diagnostics, `sift indent-rules --emacs`, unknown elisp `#` tokens kept whole, and the WebAssembly build fixed.

* Thu Dec 03 2026 Josep Bigorra <jjbigorra@gmail.com> - 1.41.2
- The demo GIF in the README now plays two Emacs acts: the executable answering a buffer through Flymake and `sift-fix-buffer`, and then the same buffer with Eglot - the hover, the inlay hints, `M-.` to the definition and `M-x eglot-format`.

* Wed Dec 02 2026 Josep Bigorra <jjbigorra@gmail.com> - 1.40.7
- First openSUSE package: the modules go under /usr/share/guile/site/3.0/sift and are byte-compiled into Guile's site-ccache, the launcher in /usr/bin/sift is upstream's with the load path it computed from its own location rewritten to the installed directory, and the guide under docs/ ships beside it.
