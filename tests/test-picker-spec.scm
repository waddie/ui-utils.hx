;; Copyright (C) 2026 Tom Waddington
;; SPDX-License-Identifier: MIT

;;; test-picker-spec.scm - make-picker keyword/field correspondence
;;;
;;; picker-spec has 31 positional fields and make-picker fills them in order,
;;; so a reordered field or argument would silently mis-assign values of the
;;; same shape (the many #f-defaulted hooks especially). Every keyword is given
;;; a distinct sentinel here and read back through its accessor, so any such
;;; reorder fails loudly.
;;;
;;; Run in file mode: steel tests/test-picker-spec.scm

(require "steel-test/test.scm")
(require "../picker-model.scm")

(define SPEC
  (make-picker #:name "sentinel-name"
    #:items
    '("sentinel-items")
    #:item-label
    (lambda (item) "sentinel-item-label")
    #:columns
    '("sentinel-columns")
    #:min-display-width
    901
    #:column-spacing
    902
    #:filter?
    'sentinel-filter?
    #:filter-columns?
    'sentinel-filter-columns?
    #:primary-column
    906
    #:filter-fn
    (lambda (items text) "sentinel-filter-fn")
    #:on-filter-change
    (lambda (text) "sentinel-on-filter-change")
    #:preview
    (lambda (item width) "sentinel-preview")
    #:preview-empty
    "sentinel-preview-empty"
    #:preview-missing
    "sentinel-preview-missing"
    #:preview-scroll-window
    903
    #:preview-scrollbar?
    'sentinel-preview-scrollbar?
    #:multi-select?
    'sentinel-multi-select?
    #:initial-selection
    '("sentinel-initial-selection")
    #:title
    "sentinel-title"
    #:instructions
    "sentinel-instructions"
    #:selected-style
    'sentinel-selected-style
    #:item-style
    (lambda (item) "sentinel-item-style")
    #:on-accept
    (lambda (payload) "sentinel-on-accept")
    #:accept-actions
    '("sentinel-accept-actions")
    #:keys
    (lambda (state-box event) "sentinel-keys")
    #:close-mode
    'sentinel-close-mode
    #:empty-message
    "sentinel-empty-message"
    #:no-match-message
    "sentinel-no-match-message"
    #:allow-empty?
    'sentinel-allow-empty?
    #:page-size
    904
    #:scroll-padding
    905
    #:overlay-scale
    (lambda () "sentinel-overlay-scale")))

(deftest picker-spec-fields
  (testing "scalar fields land in their own slot"
    (is (= "sentinel-name" (picker-spec-name SPEC)) "name")
    (is (= '("sentinel-items") (picker-spec-items SPEC)) "items")
    (is (= '("sentinel-columns") (picker-spec-columns SPEC)) "columns")
    (is (= 901 (picker-spec-min-display-width SPEC)) "min-display-width")
    (is (= 902 (picker-spec-column-spacing SPEC)) "column-spacing")
    (is (= 'sentinel-filter? (picker-spec-filter? SPEC)) "filter?")
    (is (= 'sentinel-filter-columns? (picker-spec-filter-columns? SPEC)) "filter-columns?")
    (is (= 906 (picker-spec-primary-column SPEC)) "primary-column")
    (is (= "sentinel-preview-empty" (picker-spec-preview-empty SPEC)) "preview-empty")
    (is (= "sentinel-preview-missing" (picker-spec-preview-missing SPEC)) "preview-missing")
    (is (= 903 (picker-spec-preview-scroll-window SPEC)) "preview-scroll-window")
    (is (= 'sentinel-preview-scrollbar? (picker-spec-preview-scrollbar? SPEC))
      "preview-scrollbar?")
    (is (= 'sentinel-multi-select? (picker-spec-multi-select? SPEC)) "multi-select?")
    (is (= '("sentinel-initial-selection") (picker-spec-initial-selection SPEC))
      "initial-selection")
    (is (= "sentinel-title" (picker-spec-title SPEC)) "title")
    (is (= "sentinel-instructions" (picker-spec-instructions SPEC)) "instructions")
    (is (= 'sentinel-selected-style (picker-spec-selected-style SPEC)) "selected-style")
    (is (= '("sentinel-accept-actions") (picker-spec-accept-actions SPEC)) "accept-actions")
    (is (= 'sentinel-close-mode (picker-spec-close-mode SPEC)) "close-mode")
    (is (= "sentinel-empty-message" (picker-spec-empty-message SPEC)) "empty-message")
    (is (= "sentinel-no-match-message" (picker-spec-no-match-message SPEC)) "no-match-message")
    (is (= 'sentinel-allow-empty? (picker-spec-allow-empty? SPEC)) "allow-empty?")
    (is (= 904 (picker-spec-page-size SPEC)) "page-size")
    (is (= 905 (picker-spec-scroll-padding SPEC)) "scroll-padding"))
  ;; The hook fields are all procedures, so a swap between them is exactly what
  ;; a positional constructor loses silently. Each returns its own name.
  (testing "procedure fields land in their own slot"
    (is (= "sentinel-item-label" ((picker-spec-item-label SPEC) 'x)) "item-label")
    (is (= "sentinel-filter-fn" ((picker-spec-filter-fn SPEC) '() "")) "filter-fn")
    (is (= "sentinel-on-filter-change" ((picker-spec-on-filter-change SPEC) ""))
      "on-filter-change")
    (is (= "sentinel-preview" ((picker-spec-preview SPEC) 'x 10)) "preview")
    (is (= "sentinel-item-style" ((picker-spec-item-style SPEC) 'x)) "item-style")
    (is (= "sentinel-on-accept" ((picker-spec-on-accept SPEC) 'x)) "on-accept")
    (is (= "sentinel-keys" ((picker-spec-keys SPEC) 'box 'event)) "keys")
    (is (= "sentinel-overlay-scale" ((picker-spec-overlay-scale SPEC))) "overlay-scale")))

;; Defaults matter too: an omitted keyword must not shift later arguments.
(define MINIMAL (make-picker #:name "m" #:items '()))

(deftest picker-spec-defaults
  (testing "omitted keywords keep their documented defaults"
    (is (= "m" (picker-spec-name MINIMAL)) "name")
    (is (= '() (picker-spec-items MINIMAL)) "items")
    (is (not (picker-spec-columns MINIMAL)) "columns defaults #f")
    (is (= 30 (picker-spec-min-display-width MINIMAL)) "min-display-width defaults 30")
    (is (= 2 (picker-spec-column-spacing MINIMAL)) "column-spacing defaults 2")
    (is (not (picker-spec-filter? MINIMAL)) "filter? defaults #f")
    (is (not (picker-spec-filter-columns? MINIMAL)) "filter-columns? defaults #f")
    (is (= 0 (picker-spec-primary-column MINIMAL)) "primary-column defaults 0")
    (is (not (picker-spec-filter-fn MINIMAL)) "filter-fn defaults #f")
    (is (not (picker-spec-preview MINIMAL)) "preview defaults #f")
    (is (= "Nothing selected" (picker-spec-preview-empty MINIMAL)) "preview-empty default")
    (is (= "Loading..." (picker-spec-preview-missing MINIMAL)) "preview-missing default")
    (is (= '() (picker-spec-initial-selection MINIMAL)) "initial-selection defaults '()")
    (is (= 'blue (picker-spec-selected-style MINIMAL)) "selected-style defaults 'blue")
    (is (= 'return-close (picker-spec-close-mode MINIMAL)) "close-mode default")
    (is (= "Nothing to select" (picker-spec-empty-message MINIMAL)) "empty-message default")
    (is (= "No matches" (picker-spec-no-match-message MINIMAL)) "no-match-message default")
    (is (not (picker-spec-allow-empty? MINIMAL)) "allow-empty? defaults #f")
    (is (= PAGE-SIZE (picker-spec-page-size MINIMAL)) "page-size defaults PAGE-SIZE")
    (is (= 'auto ((picker-spec-overlay-scale MINIMAL))) "overlay-scale defaults to auto")))

(run-tests!)
