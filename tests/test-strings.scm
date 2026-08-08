;; Copyright (C) 2026 Tom Waddington
;; SPDX-License-Identifier: MIT

;;; test-strings.scm - unit tests for strings.scm
;;;
;;; Run in file mode: steel tests/test-strings.scm

(require "steel-test/test.scm")
(require "../strings.scm")

(deftest strings
  (testing "split-lines / non-empty-lines / blank?"
    (is (= '("a" "b") (split-lines "a\nb\n")) "split-lines trailing newline")
    (is (= '("a" "b") (split-lines "a\nb")) "split-lines no trailing")
    (is (= '() (split-lines "")) "split-lines empty")
    (is (= '("a" "b") (non-empty-lines "a\n \nb\n")) "non-empty-lines drops blanks")
    (is (string-blank? "  ") "string-blank? spaces")
    (is (not (string-blank? " x ")) "string-blank? text")
    (is (= '("") (split-lines "\n")) "split-lines lone newline is one empty line")
    (is (blank? #f) "blank? #f")
    (is (blank? "") "blank? empty string")
    (is (not (blank? "x")) "blank? text"))
  (testing "trim / pad"
    (is (= "hi " (trim-start "  hi ")) "trim-start")
    (is (= " hi" (trim-end " hi  ")) "trim-end")
    (is (= "hi" (string-trim "  hi  ")) "string-trim")
    (is (= "ab  " (pad-right "ab" 4)) "pad-right")
    (is (= "abcd" (pad-right "abcd" 4)) "pad-right at width")
    (is (= "  ab" (pad-left "ab" 4)) "pad-left")
    (is (= "abcd" (pad-left "abcd" 4)) "pad-left at width")
    (is (= "abcde" (pad-left "abcde" 4)) "pad-left past width"))
  (testing "truncate"
    (is (= "abc…" (truncate-string "abcdef" 4)) "truncate-string")
    (is (= "abc" (truncate-string "abc" 4)) "truncate-string fits")
    (is (= "…" (truncate-string "abc" 1)) "truncate-string width 1")
    (is (= "" (truncate-string "abc" 0)) "truncate-string width 0")
    (is (= "abc..." (truncate-string/dots "abcdefgh" 6)) "truncate-string/dots")
    (is (= "abc" (truncate-string/dots "abc" 6)) "truncate-string/dots fits")
    (is (= "ab" (truncate-string/dots "abcdef" 2)) "truncate-string/dots narrow")
    (is (= "..." (truncate-string/dots "abcdef" 3)) "truncate-string/dots at ellipsis width")
    (is (= "...file.scm" (truncate-left "path/to/file.scm" 11)) "truncate-left keeps tail")
    (is (= "a.scm" (truncate-left "a.scm" 11)) "truncate-left fits")
    (is (= "ef" (truncate-left "abcdef" 2)) "truncate-left narrow"))
  (testing "prefix / suffix / take / drop"
    (is (string-prefix? "ab" "abc") "string-prefix? yes")
    (is (not (string-prefix? "bc" "abc")) "string-prefix? no")
    (is (string-prefix-ci? "AB" "abc") "string-prefix-ci? ignores case")
    (is (string-prefix-ci? "" "abc") "string-prefix-ci? empty prefix")
    (is (not (string-prefix-ci? "abcd" "abc")) "string-prefix-ci? longer than string")
    (is (string-suffix? "bc" "abc") "string-suffix? yes")
    (is (not (string-suffix? "ab" "abc")) "string-suffix? no")
    (is (= "ab" (string-take "abc" 2)) "string-take")
    (is (= "abc" (string-take "abc" 9)) "string-take clamps")
    (is (= "bc" (string-drop "abc" 1)) "string-drop")
    (is (= "" (string-drop "abc" 9)) "string-drop clamps"))
  (testing "contains-ci / filter-map / count-label / confirmed?"
    (is (string-contains-ci? "Hello World" "WORLD") "string-contains-ci? match")
    (is (not (string-contains-ci? "foo" "bar")) "string-contains-ci? miss")
    (is (string-contains-ci? "foo" "") "string-contains-ci? empty needle")
    (is (= '(10 30) (filter-map (lambda (x) (if (odd? x) (* x 10) #f)) '(1 2 3))) "filter-map")
    (is (= "1 item" (count-label 1)) "count-label singular")
    (is (= "3 items" (count-label 3)) "count-label plural")
    (is (confirmed? "y") "confirmed? y")
    (is (confirmed? " yes ") "confirmed? yes")
    (is (not (confirmed? "n")) "confirmed? n")
    (is (not (confirmed? #f)) "confirmed? #f"))
  (testing "word-wrap"
    (is (= '("ab cd") (word-wrap-line "ab cd" 10)) "word-wrap-line short")
    (is (= '("aa bb" "cc") (word-wrap-line "aa bb cc" 5)) "word-wrap-line wraps")
    (is (= '("abc..." "xy") (word-wrap-line "abcdefgh xy" 6)) "word-wrap-line overlong word")
    (is (= '("aa bb" "cc") (word-wrap "aa bb\ncc" 5)) "word-wrap reflows paragraph")
    (is (= '("aa" "" "bb") (word-wrap "aa\n\nbb" 10)) "word-wrap preserves paragraph break")
    ;; A whitespace-only paragraph contributes its own blank line and is
    ;; separated from its neighbours by one each, so three blanks in all.
    (is (= '("aa" "" "" "" "bb") (word-wrap "aa\n\n \n\nbb" 10))
      "word-wrap keeps a whitespace-only paragraph as a blank line")
    (is (= '("") (word-wrap "" 10)) "word-wrap of the empty string")))

(run-tests!)
