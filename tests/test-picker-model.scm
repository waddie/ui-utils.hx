;; Copyright (C) 2026 Tom Waddington
;; SPDX-License-Identifier: MIT

;;; test-picker-model.scm - unit tests for picker-model.scm
;;;
;;; Run in file mode: steel tests/test-picker-model.scm

(require "steel-test/test.scm")
(require "../picker-model.scm")
(require "../strings.scm") ; string-contains-ci? for the stub fuzzy fn

;; The string filter takes an injected fuzzy fn (Helix's fuzzy-match builtin
;; does not exist headlessly); the stub is a plain substring filter.
(define stub-fuzzy
  (lambda (text candidates)
    (filter (lambda (s) (string-contains-ci? s text)) candidates)))
(define flt (make-string-filter stub-fuzzy))

(deftest picker-model
  (testing "picker-move"
    (is (= 1 (picker-move 0 1 3)) "move down")
    (is (= 0 (picker-move 2 1 3)) "move wraps at end")
    (is (= 2 (picker-move 0 -1 3)) "move wraps at start")
    (is (= 0 (picker-move 0 1 0)) "move empty list"))
  (testing "picker-page"
    (is (= 10 (picker-page 0 1 15 10)) "page down clamps")
    (is (= 14 (picker-page 12 1 15 10)) "page down at end")
    (is (= 0 (picker-page 3 -1 15 10)) "page up clamps")
    (is (= 0 (picker-page 0 1 0 10)) "page empty list"))
  (testing "picker-boundary"
    (is (= 0 (picker-boundary 'first 5)) "boundary first")
    (is (= 4 (picker-boundary 'last 5)) "boundary last")
    (is (= 0 (picker-boundary 'last 0)) "boundary empty"))
  (testing "clamp-scroll"
    (is (= 10 (clamp-scroll 0 10 40 20)) "within")
    (is (= 20 (clamp-scroll 15 10 40 20)) "at max")
    (is (= 0 (clamp-scroll 5 -10 40 20)) "at min")
    (is (= 0 (clamp-scroll 0 10 5 20)) "fits window"))
  (testing "make-string-filter"
    (is (= '("ab" "cd") (flt '("ab" "cd") "")) "empty text keeps all")
    (is (= '("abc") (flt '("abc" "xyz") "ab")) "narrows")
    ;; Above FUZZY-PREFILTER-THRESHOLD a substring pre-filter bounds the
    ;; candidate set before the fuzzy fn sees it. Build a list over the
    ;; threshold where only one entry can survive the pre-filter.
    (is (= '("needle")
         (flt (cons "needle" (map (lambda (i) "hay") (range 0 FUZZY-PREFILTER-THRESHOLD)))
           "needle"))
      "prefilters above the threshold"))
  (testing "labels->items"
    (is (= '(1 2) (labels->items '("a" "b") '(("a" . 1) ("b" . 2)))) "maps in ranked order")
    (is (= '(2 1) (labels->items '("b" "a") '(("a" . 1) ("b" . 2)))) "honours ranking")
    (is (= '(1) (labels->items '("a") '(("a" . 1) ("b" . 2)))) "drops unranked pairs")
    ;; The reason this is not an assoc: duplicates must stay distinct.
    (is (= '(1 2) (labels->items '("dup" "dup") '(("dup" . 1) ("dup" . 2))))
      "equal labels claim distinct items")
    (is (= '(1) (labels->items '("dup") '(("dup" . 1) ("dup" . 2))))
      "one ranked duplicate claims only the first")
    (is (= '() (labels->items '("missing") '(("a" . 1)))) "unmatched label is dropped")
    (is (= '() (labels->items '() '(("a" . 1)))) "no ranked labels")
    (is (= '(#f) (labels->items '("a") '(("a" . #f)))) "a #f item is still claimed")))

;; Column formatting, modelled on the nrepl.hx lookup picker: a flex Symbol
;; column, fixed Namespace (20) and Type (10) columns, min display width 30,
;; spacing 2.
(define COLS
  (list
    (picker-column "Symbol" 'flex (lambda (item) (hash-ref item 'sym)))
    (picker-column "Namespace" 20 (lambda (item) (hash-ref item 'ns)))
    (picker-column "Type" 10 (lambda (item) (hash-ref item 'type)))))
(define ITEM (hash 'sym "map-indexed" 'ns "clojure.core" 'type "function"))

;; Two-column file-picker shape: flex path column truncating from the left.
(define FCOLS
  (list
    (picker-column "Project File" 'flex (lambda (item) item) 'left)
    (picker-column "Type" 16 (lambda (item) "Clojure CLI"))))

(deftest picker-columns
  (testing "column-widths"
    (is (= '(48 20 10) (column-widths COLS 80 30 2)) "flex takes remainder")
    (is (= '(10 20 10) (column-widths COLS 32 30 2)) "flex floors at 10")
    (is (= '(25 0 0) (column-widths COLS 25 30 2)) "narrow collapses fixed")
    ;; With no 'flex column the leftover width is simply unused.
    (is (= '(20 10) (column-widths (cdr COLS) 80 30 2)) "all-fixed columns keep their widths")
    (is (= '(0 0) (column-widths (cdr COLS) 25 30 2)) "all-fixed columns collapse when narrow"))
  (testing "format-column-row"
    (is (= "> map-indexed        clojure.core         function"
         (format-column-row "> " COLS '(20 20 10) ITEM))
      "columns padded and joined")
    (is (= "  map... clojure.core         function"
         (format-column-row "  " COLS '(8 20 10) ITEM))
      "cell truncates")
    (is (= "> .../deps.edn Clojure CLI"
         (format-column-row "> " FCOLS '(14 16) "sub/dir/deps.edn"))
      "left truncation keeps path tail"))
  (testing "format-column-header"
    (is (= "  Symbol             Namespace            Type"
         (format-column-header COLS '(20 20 10)))
      "padded labels")
    (is (= "  Symbol                 "
         (format-column-header COLS '(25 0 0)))
      "drops collapsed columns")
    ;; COLS collapses columns 2 and 3 only, its flex column being first. A
    ;; fixed first column collapses too, and kept its label until the width
    ;; guard preceded the padding branch, heading a column that was not drawn.
    (is (= "  " (format-column-header (cdr COLS) '(0 0)))
      "drops a collapsed first column"))
  (testing "fit-spans"
    (is (= '(("ab" . k) ("cd" . s)) (fit-spans '(("ab" . k) ("cd" . s)) 10))
      "all spans fit")
    (is (= '(("ab" . k) ("cd" . s)) (fit-spans '(("ab" . k) ("cd" . s)) 4))
      "exact fit keeps both whole")
    (is (= '(("ab" . k) ("c" . s)) (fit-spans '(("ab" . k) ("cd" . s)) 3))
      "straddling span is cut without ellipsis")
    (is (= '(("ab" . k)) (fit-spans '(("ab" . k) ("cd" . s)) 2))
      "spans past the edge are dropped")
    (is (= '(("ab" . k)) (fit-spans '(("abcd" . k) ("ef" . s)) 2))
      "first span longer than width is cut alone")
    (is (= '() (fit-spans '(("ab" . k)) 0)) "width 0 yields no spans")
    (is (= '() (fit-spans '(("ab" . k)) -3)) "negative width yields no spans")
    (is (= '() (fit-spans '() 10)) "empty span list")
    (is (= '(("" . k) ("ab" . s)) (fit-spans '(("" . k) ("ab" . s)) 10))
      "empty-text span is preserved")))

;; Query parsing is a port of PickerQuery::parse in helix-term, and these cases
;; are its parse_query_test with the column names it uses (the ambiguous
;; "another"/"anode" pair included, to pin the shortest-match rule).
(define NAMES '("primary" "field1" "field2" "another" "anode"))
(define (q text) (parse-column-query text NAMES "primary"))

(deftest picker-column-query
  (testing "splitting"
    (is (= '(("primary" . "hello world")) (q "hello world")) "bare text is the primary column")
    (is (= '(("primary" . "hello") ("field1" . "world") ("field2" . "!"))
         (q "hello %field1 world %field2 !"))
      "each %name takes the text after it")
    (is (= '(("field1" . "abc") ("field2" . "def xyz")) (q "%field1 abc %field2 def xyz"))
      "a column pattern runs to the next %name")
    (is (= '(("primary" . "hello") ("field1" . "a b c")) (q "hello %field1 a b c"))
      "spaces inside a pattern are kept")
    (is (= '(("primary" . "hello")) (q "hello ")) "one trailing space is trimmed")
    (is (= '() (q "")) "empty text has no patterns")
    ;; Returned in column order however the query was typed, so that a caller
    ;; applies the patterns the same way every time.
    (is (= '(("primary" . "b") ("field2" . "a")) (q "%field2 a %primary b"))
      "columns come back in column order"))
  (testing "column names"
    (is (= '(("primary" . "hello") ("another" . "abc")) (q "hello %anot abc"))
      "a prefix names the column")
    (is (= '(("primary" . "hello") ("anode" . "abc")) (q "hello %ano abc"))
      "the shortest match wins an ambiguous prefix")
    (is (= '(("primary" . "hello") ("field1" . "abc")) (q "hello %FIE abc"))
      "names match case-insensitively")
    (is (= '(("primary" . "hello")) (q "hello %foo")) "a trailing unknown name is dropped")
    ;; As in Helix: only the name token goes, and its text falls back to the
    ;; primary column rather than vanishing.
    (is (= '(("primary" . "hello abc")) (q "hello %foo abc"))
      "text under an unknown name falls back to primary")
    (is (= '(("primary" . "hello") ("field1" . "xyz abc")) (q "hello %field1 xyz %fie abc"))
      "a column named twice concatenates its patterns")
    (is (= '(("primary" . "hello world") ("field1" . "abc")) (q "hello %fie abc %prim world"))
      "the primary column can be named explicitly"))
  (testing "escaping"
    (is (= '(("primary" . "hello %field1 world")) (q "hello \\%field1 world"))
      "an escaped percent is literal")
    (is (= '(("primary" . "hello\\ world")) (q "hello\\ world"))
      "other escapes reach the matcher intact")
    (is (= '(("primary" . "\\bfoo\\b")) (q "\\bfoo\\b")) "word boundaries survive")
    (is (= '(("field1" . "hello\\ world")) (q "%field1 hello\\ world"))
      "escapes inside a column pattern survive")))

;; Three items over the COLS fixture, with duplicate cells in the Type column
;; (the case a set of matched items rather than matched cells would collapse).
(define CITEMS
  (list
    (hash 'sym "map" 'ns "clojure.core" 'type "function")
    (hash 'sym "mapv" 'ns "clojure.core" 'type "function")
    (hash 'sym "map?" 'ns "clojure.core" 'type "macro")))
(define cfilter (make-column-filter stub-fuzzy COLS 0))
(define (syms items) (map (lambda (i) (hash-ref i 'sym)) items))

(deftest picker-column-filter
  (testing "filtering"
    (is (= '("map" "mapv" "map?") (syms (cfilter CITEMS "")))
      "empty text keeps everything")
    (is (= '("mapv") (syms (cfilter CITEMS "mapv")))
      "bare text filters the primary column")
    (is (= '("map" "mapv") (syms (cfilter CITEMS "%t function")))
      "a column pattern narrows, duplicate cells included")
    (is (= '("map?") (syms (cfilter CITEMS "map %ty macro")))
      "column patterns compose")
    (is (= '() (syms (cfilter CITEMS "%ns missing"))) "an unmatched column empties the list")
    (is (= '("map" "mapv" "map?") (syms (cfilter CITEMS "%zz map")))
      "text under an unknown column filters the primary column"))
  (testing "ordering"
    ;; stub-fuzzy is a substring filter and so preserves order; what is under
    ;; test is that the primary pass is the one that reorders, which shows up
    ;; as the narrowing pass leaving the caller's order alone.
    (is (= '("map?" "mapv" "map")
         (syms ((make-column-filter (lambda (text candidates) (reverse (stub-fuzzy text candidates)))
                  COLS
                  0)
                CITEMS
                "map")))
      "the primary column decides the ranking")
    (is (= '("map" "mapv")
         (syms ((make-column-filter (lambda (text candidates) (reverse (stub-fuzzy text candidates)))
                  COLS
                  0)
                CITEMS
                "%t function")))
      "a narrowing column keeps the order it was given")))

(run-tests!)
