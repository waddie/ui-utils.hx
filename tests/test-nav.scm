;; Copyright (C) 2026 Tom Waddington
;; SPDX-License-Identifier: MIT

;;; test-nav.scm - unit tests for nav.scm
;;;
;;; Run in file mode: steel tests/test-nav.scm

(require "steel-test/test.scm")
(require "../nav.scm")

(define (nav-row type text selectable)
  (hash 'type type 'text text 'selectable selectable))
(define (nav-section? r) (eq? (hash-ref r 'type) 'section))
(define (nav-selectable? r) (hash-ref r 'selectable))
(define (nav-text r) (hash-ref r 'text))
(define NAV-ROWS
  (list
    (nav-row 'header "Head:" #f) ; 0
    (nav-row 'blank "" #f) ; 1
    (nav-row 'section "Untracked" #t) ; 2
    (nav-row 'file "  a.txt" #t) ; 3
    (nav-row 'section "Staged" #t) ; 4
    (nav-row 'file "  b.txt" #t) ; 5
    (nav-row 'commit "  c1 subject" #t))) ; 6
(define NO-SECTIONS
  (list (nav-row 'file "  a.txt" #t) (nav-row 'file "  b.txt" #t)))

(deftest nav
  (testing "section navigation"
    (is (= '(2 4) (section-row-indices NAV-ROWS nav-section?)) "section indices")
    (is (= 2 (next-section-index NAV-ROWS 0 nav-section?)) "next section from top")
    (is (= 4 (next-section-index NAV-ROWS 3 nav-section?)) "next section from file")
    (is (= 6 (next-section-index NAV-ROWS 6 nav-section?)) "next section at last clamps")
    (is (= 4 (prev-section-index NAV-ROWS 6 nav-section?)) "prev section from end")
    (is (= 2 (prev-section-index NAV-ROWS 3 nav-section?)) "prev section from file")
    (is (= 2 (prev-section-index NAV-ROWS 2 nav-section?)) "prev section at first clamps")
    (is (= 4 (parent-section-index NAV-ROWS 5 nav-section?)) "parent from file")
    (is (= 4 (parent-section-index NAV-ROWS 4 nav-section?)) "parent from section is self")
    (is (= 1 (parent-section-index NAV-ROWS 1 nav-section?)) "parent before first section clamps"))
  ;; With no section rows at all every jump is a no-op at `from`.
  (testing "section navigation with no sections"
    (is (= '() (section-row-indices NO-SECTIONS nav-section?)) "no section indices")
    (is (= 1 (next-section-index NO-SECTIONS 1 nav-section?)) "next stays put")
    (is (= 1 (prev-section-index NO-SECTIONS 1 nav-section?)) "prev stays put")
    (is (= 1 (parent-section-index NO-SECTIONS 1 nav-section?)) "parent stays put")
    (is (= 0 (next-section-index '() 0 nav-section?)) "next over an empty row list")
    (is (= 0 (parent-section-index '() 0 nav-section?)) "parent over an empty row list"))
  (testing "search-matches"
    (is (= '(3 5) (search-matches NAV-ROWS "txt" nav-text)) "search by substring")
    (is (= '(3 5) (search-matches NAV-ROWS "TXT" nav-text)) "search case-insensitive")
    (is (= '(4) (search-matches NAV-ROWS "staged" nav-text)) "search header text")
    (is (= '() (search-matches NAV-ROWS "" nav-text)) "search blank query")
    (is (= '() (search-matches NAV-ROWS "zzz" nav-text)) "search no match"))
  (testing "nearest-selectable-index"
    (is (= 3 (nearest-selectable-index NAV-ROWS 3 1 nav-selectable?)) "selectable row is itself")
    (is (= 2 (nearest-selectable-index NAV-ROWS 0 1 nav-selectable?)) "scans forward")
    (is (= 2 (nearest-selectable-index NAV-ROWS 1 -1 nav-selectable?)) "falls back opposite")
    (is (= 6 (nearest-selectable-index NAV-ROWS 99 1 nav-selectable?)) "clamps past end")
    (is (not (nearest-selectable-index (list (nav-row 'blank "" #f)) 0 1 nav-selectable?)) "none selectable")))

(run-tests!)
