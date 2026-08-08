;; Copyright (C) 2026 Tom Waddington
;; SPDX-License-Identifier: MIT

;;; test-geometry-model.scm - unit tests for geometry-model.scm
;;;
;;; Run in file mode: steel tests/test-geometry-model.scm

(require "steel-test/test.scm")
(require "../geometry-model.scm")

(deftest geometry-clamp-scale
  (testing "clamp-scale"
    (is (= 90 (clamp-scale 90)) "in range")
    (is (= 10 (clamp-scale 0)) "clamps to floor")
    (is (= 100 (clamp-scale 500)) "clamps to ceiling")
    (is (= 10 (clamp-scale 10)) "at floor")
    (is (= 100 (clamp-scale 100)) "at ceiling")
    (is (= 50 (clamp-scale "50")) "accepts a string")
    (is (= 10 (clamp-scale "5")) "clamps a string")))

(deftest geometry-overlay-rect
  (testing "overlay-rect"
    ;; 100x50 terminal, 90%: height clips 2 rows first (48), so 90 x 43,
    ;; centred with equal margins ((100-90)/2 = 5, (48-43)/2 = 2).
    (is (= '(5 2 90 43) (overlay-rect 0 0 100 50 90)) "centred with bottom clip")
    (is (= '(0 0 100 48) (overlay-rect 0 0 100 50 100)) "full scale keeps the clip")
    (is (= '(45 22 10 4) (overlay-rect 0 0 100 50 10)) "minimum scale")
    (is (= '(15 12 90 43) (overlay-rect 10 10 100 50 90)) "offset rect is respected")
    (is (= '(0 0 100 48) (overlay-rect 0 0 100 50 500)) "scale clamps to 100")
    (is (= '(0 0 0 0) (overlay-rect 0 0 0 0 90)) "degenerate terminal")
    (is (= '(0 0 1 0) (overlay-rect 0 0 1 2 100)) "height clips to zero")))

(deftest geometry-two-pane-split
  (testing "two-pane-split"
    (is (= '(50 50) (two-pane-split 100 72)) "wide enough splits in half")
    (is (= '(40 41) (two-pane-split 81 72)) "odd width gives the remainder to preview")
    (is (= '(36 37) (two-pane-split 73 72)) "one column over the threshold")
    (is (= '(72 0) (two-pane-split 72 72)) "at the threshold the preview is off")
    (is (= '(40 0) (two-pane-split 40 72)) "below the threshold the preview is off")
    (is (= '(0 0) (two-pane-split 0 72)) "zero width")))

(define (flex n) (hash 'flex n))
(define (fixed n) (hash 'width n))

(deftest geometry-layout-spans
  (testing "flexing columns"
    (is (= '((0 . 50) (50 . 50)) (layout-spans (list (flex 1) (flex 1)) 100))
      "two equal columns")
    (is (= '((0 . 34) (34 . 33) (67 . 33))
         (layout-spans (list (flex 1) (flex 1) (flex 1)) 100))
      "leftover goes to the first column")
    (is (= '((0 . 75) (75 . 25)) (layout-spans (list (flex 3) (flex 1)) 100))
      "weighted shares")
    (is (= '((0 . 0) (0 . 0)) (layout-spans (list (flex 1) (flex 1)) 0))
      "no width to give"))
  (testing "fixed columns"
    (is (= '((0 . 5) (5 . 1) (6 . 4)) (layout-spans (list (fixed 5) (fixed 1) (fixed 4)) 100))
      "fixed columns take their width and no more")
    (is (= '((0 . 6) (6 . 4)) (layout-spans (list (fixed 6) (fixed 8)) 10))
      "the overflowing column clamps to the room left")
    (is (= '((0 . 4) (4 . 0) (4 . 0)) (layout-spans (list (fixed 6) (fixed 2) (flex 1)) 4))
      "columns past the end are zero wide"))
  (testing "mixed"
    ;; 5 + 1 + 5 fixed = 11; 89 left, split evenly with the odd column first.
    (is (= '((0 . 5) (5 . 45) (50 . 1) (51 . 5) (56 . 44))
         (layout-spans (list (fixed 5) (flex 1) (fixed 1) (fixed 5) (flex 1)) 100))
      "gutters and line numbers around two text columns")
    (is (= '((0 . 3) (3 . 97)) (layout-spans (list (fixed 3) (hash)) 100))
      "a span with neither key flexes with weight 1"))
  (testing "degenerate"
    (is (= '() (layout-spans '() 100)) "no spans")
    (is (= '((0 . 0)) (layout-spans (list (flex 0)) 100)) "zero weight takes nothing")))

(run-tests!)
