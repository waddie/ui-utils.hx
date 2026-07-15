;; Copyright (C) 2026 Tom Waddington
;; SPDX-License-Identifier: MIT

;;; test-selection.scm - unit tests for selection.scm
;;;
;;; Run in file mode: steel tests/test-selection.scm

(require "steel-test/test.scm")
(require "../selection.scm")

(deftest selection
  (testing "toggle-index"
    (is (= '(3) (toggle-index '() 3)) "adds")
    (is (= '(1) (toggle-index '(3 1) 3)) "removes"))
  (testing "toggle-value"
    (is (= '("b" "a") (toggle-value '("a") "b")) "adds")
    (is (= '("a") (toggle-value '("b" "a") "b")) "removes"))
  (testing "action-indices"
    (is (= '(2 5) (action-indices '(2 5) 0)) "marked set")
    (is (= '(4) (action-indices '() 4)) "cursor fallback")))

(run-tests!)
