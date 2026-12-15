;; sift --- the string procedures sift keeps for itself
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; (sift strings) carries the handful of SRFI-13 procedures the core names so
;; that the browser build does not depend on the whole of SRFI-13 for four of
;; them.  The stand-in a browser gets for the rest of the library is compared
;; with Guile's in tests/web.scm; this suite is about these four and the
;; answers the core asks them for.

(define-module (tests strings)
  #:declarative? #t
  #:use-module (veritas veritas)
  #:use-module (sift strings)
  #:export (spec))

(define (spec)
  (suite "strings: the four SRFI-13 procedures the core keeps for itself"

    (test "string-find answers the index of a needle, or nothing"
      (assert-equal #:expect 2 #:got (string-find "abcdef" "cd"))
      (assert-equal #:expect 0 #:got (string-find "abcdef" "abc"))
      (assert-equal #:expect #f #:got (string-find "abcdef" "xy"))
      (assert-equal #:expect 3 #:got (string-find "abcdef" "" 3))
      (assert-equal #:expect 4 #:got (string-find "abcdef" "e" 3)))

    (test "every-char answers the last question it asked"
      (assert-true (every-char (lambda (c) (char=? c #\a)) "aaa"))
      (assert-equal #:expect #f
        #:got (every-char (lambda (c) (char=? c #\a)) "aab"))
      (assert-true (every-char #\space "  ")
        #:name "a character stands for the predicate that is that character"))

    (test "pad-right widens only what is narrower than the column"
      (assert-equal #:expect "abc  " #:got (pad-right "abc" 5))
      (assert-equal #:expect "abc--" #:got (pad-right "abc" 5 #\-))
      (assert-equal #:expect "abcdef" #:got (pad-right "abcdef" 3)))

    (test "drop-chars-right removes the characters counted from the end"
      (assert-equal #:expect "a.scm" #:got (drop-chars-right "a.scm.gz" 3))
      (assert-equal #:expect "" #:got (drop-chars-right "abc" 3))
      (assert-equal #:expect "abc" #:got (drop-chars-right "abc" 0)))

    (test "drop-chars-right refuses a count past the end of the string"
      (assert-error
        (lambda () (drop-chars-right "abc" 4))
        #:name "a count past the end is an error and not an empty string"))))
