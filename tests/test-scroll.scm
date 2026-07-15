;; Copyright (C) 2026 Tom Waddington
;; SPDX-License-Identifier: MIT

;;; test-scroll.scm - unit tests for scroll.scm
;;;
;;; Run in file mode: steel tests/test-scroll.scm

(require "steel-test/test.scm")
(require "../scroll.scm")

(deftest scroll
  (testing "clamp-top"
    (is (= 0 (clamp-top 0 3 10 20)) "cursor in view")
    (is (= 6 (clamp-top 0 15 10 20)) "cursor below view")
    (is (= 2 (clamp-top 5 2 10 20)) "cursor above top")
    (is (= 10 (clamp-top 100 19 10 20)) "never past end")
    (is (= 0 (clamp-top 0 0 10 3)) "total under height"))
  (testing "scroll-offset-with-padding"
    (is (= 5 (scroll-offset-with-padding 10)) "keeps padding")
    (is (= 0 (scroll-offset-with-padding 2)) "at top")
    (is (= 7 (scroll-offset-with-padding 10 3)) "custom padding")))

(run-tests!)
