;; Copyright (C) 2026 Tom Waddington
;; SPDX-License-Identifier: MIT

;;; picker-model.scm - pure state transitions behind the list picker
;;;
;;; Index movement, filtering, and scroll clamping as data-in data-out
;;; functions, so the picker component stays a thin shell and this logic is
;;; unit-testable headlessly. Filtering over string items normally uses
;;; Helix's `fuzzy-match` builtin, which does not exist under the bare `steel`
;;; CLI, so the fuzzy function is injected (`make-string-filter`); tests pass
;;; a stub.

(require "strings.scm")

(provide PAGE-SIZE
  PREVIEW-SCROLL-DELTA
  FUZZY-PREFILTER-THRESHOLD
  picker-move
  picker-page
  picker-boundary
  clamp-scroll
  make-string-filter
  picker-column
  column-label
  column-accessor
  column-widths
  format-column-row
  format-column-header
  fit-spans)

;; Items to skip on Ctrl-u/Ctrl-d paging.
(define PAGE-SIZE 10)

;; Lines to scroll on PageUp/PageDown in a preview pane.
(define PREVIEW-SCROLL-DELTA 10)

;; Above this many items, fuzzy matching (which runs on the UI thread and is
;; poor on huge sets) is preceded by a cheap case-insensitive substring
;; pre-filter to bound the candidate set.
(define FUZZY-PREFILTER-THRESHOLD 2000)

;;@doc
;; Move `current` by `delta` within `count` items, wrapping at both ends.
;; Returns 0 when the list is empty.
(define (picker-move current delta count)
  (if (<= count 0)
    0
    (let ([next (+ current delta)])
      (cond
        [(< next 0) (- count 1)]
        [(>= next count) 0]
        [else next]))))

;;@doc
;; Move `current` by `direction` (+1/-1) pages of `page-size` within `count`
;; items, clamped (no wrap). Returns 0 when the list is empty.
(define (picker-page current direction count page-size)
  (if (<= count 0)
    0
    (max 0 (min (- count 1) (+ current (* direction page-size))))))

;;@doc
;; The index of the `'first` or `'last` entry of `count` items. Returns 0 when
;; the list is empty.
(define (picker-boundary boundary count)
  (cond
    [(<= count 0) 0]
    [(eq? boundary 'first) 0]
    [else (- count 1)]))

;;@doc
;; `current` scroll moved by `delta`, clamped to [0, total - window] (for a
;; preview pane of `window` visible lines over `total` lines).
(define (clamp-scroll current delta total window)
  (let ([max-scroll (max 0 (- total window))])
    (max 0 (min max-scroll (+ current delta)))))

;;@doc
;; A filter function over string items: (lambda (items text) ...) returning
;; the ranked subset matching `text` ("" keeps the full list). `fuzzy` is
;; Helix's `fuzzy-match` (or a stub in tests); above
;; FUZZY-PREFILTER-THRESHOLD items a case-insensitive substring pre-filter
;; bounds the candidate set first.
(define (make-string-filter fuzzy)
  (lambda (items text)
    (if (string=? text "")
      items
      (let ([candidates (if (> (length items) FUZZY-PREFILTER-THRESHOLD)
                         (filter (lambda (s) (string-contains-ci? s text)) items)
                         items)])
        (fuzzy text candidates)))))

;;; Columns ;;;
;;;
;;; A column list describes a picker's row layout: one 'flex column (usually
;;; first) takes the width left over by the fixed ones. Below a minimum total
;;; width the fixed columns collapse to zero and the flex column takes
;;; everything, so narrow terminals still show the primary column.

;;@doc
;; A column spec: `label` heads the column, `width` is an integer or 'flex,
;; `accessor` maps an item to the column's text. Optional trailing 'left
;; truncates cell text from the left (for file paths).
(define (picker-column label width accessor . opt)
  (hash 'label label
    'width
    width
    'accessor
    accessor
    'truncate
    (if (pair? opt) (car opt) 'right)))

(define (column-label col) (hash-ref col 'label))
(define (column-accessor col) (hash-ref col 'accessor))

;;@doc
;; Resolve `cols` to concrete widths within `total-width`. When `total-width`
;; is below `min-display-width`, fixed columns (and the inter-column
;; `spacing` allowance) collapse to 0. The 'flex column gets what is left,
;; floored at 10.
(define (column-widths cols total-width min-display-width spacing)
  (let* ([narrow (< total-width min-display-width)]
         [fixed-sum (foldl
                     (lambda (c acc)
                       (let ([w (hash-ref c 'width)])
                         (if (eq? w 'flex) acc (+ acc (if narrow 0 w)))))
                     0
                     cols)]
         [gap (if narrow 0 spacing)]
         [flex (max 10 (- total-width fixed-sum gap))])
    (map
      (lambda (c)
        (let ([w (hash-ref c 'width)])
          (cond
            [(eq? w 'flex) flex]
            [narrow 0]
            [else w])))
      cols)))

(define (truncate-by mode text width)
  (if (eq? mode 'left)
    (truncate-left text width)
    (truncate-string/dots text width)))

;;@doc
;; One row's text: `prefix` (the cursor cell, e.g. "> "), then each column's
;; cell truncated and padded to its width, joined by single spaces. The first
;; column cedes the prefix width; the last is not padded. The caller truncates
;; the result to the pane width.
(define (format-column-row prefix cols widths item)
  (let ([plen (string-length prefix)])
    (let loop ([cs cols] [ws widths] [first? #t] [acc prefix])
      (if (null? cs)
        acc
        (let* ([col (car cs)]
               [w (if first? (max 0 (- (car ws) plen)) (car ws))]
               [text (truncate-by (hash-ref col 'truncate)
                      ((hash-ref col 'accessor) item)
                      w)]
               [cell (if (null? (cdr cs)) text (pad-right text w))]
               [sep (if first? "" " ")])
          (loop (cdr cs) (cdr ws) #f (string-append acc sep cell)))))))

;;@doc
;; The header row: column labels padded to their widths (the first cedes the
;; prefix width, the last is bare), zero-width columns dropped, joined by
;; single spaces under a two-space prefix.
(define (format-column-header cols widths)
  (let loop ([cs cols] [ws widths] [first? #t] [parts '()])
    (if (null? cs)
      (let ([kept (filter (lambda (p) (not (string=? p ""))) (reverse parts))])
        (string-append "  "
          (let join ([ps kept] [acc ""])
            (cond
              [(null? ps) acc]
              [(string=? acc "") (join (cdr ps) (car ps))]
              [else (join (cdr ps) (string-append acc " " (car ps)))]))))
      (let* ([col (car cs)]
             [w (car ws)]
             [label (hash-ref col 'label)]
             [part (cond
                    [first? (if (> w (string-length label))
                             (pad-right label (max 0 (- w 2)))
                             label)]
                    [(null? (cdr cs)) (if (> w 0) label "")]
                    [else (if (> w 0) (pad-right label w) "")])])
        (loop (cdr cs) (cdr ws) #f (cons part parts))))))

;;; Preview spans ;;;
;;;
;;; A preview line can be a list of (text . style) spans drawn left to right
;;; rather than one styled string. Clipping them to the pane width is pure
;;; string work, so it lives here and is unit-tested; the drawing itself is in
;;; picker.scm.

;;@doc
;; Clip `spans`, a list of (text . style) pairs read left to right, to `width`
;; columns. Spans that fit are kept whole, the span straddling the edge is cut,
;; and everything past it is dropped. The cut is hard, with no ellipsis: unlike
;; a single-styled line, the boundary here falls inside one span's styling, so
;; appended dots would take on that span's colour and read as content. Styles
;; are opaque and only carried through. Width <= 0 yields '().
(define (fit-spans spans width)
  (let loop ([ss spans]
             [remaining width]
             [acc '()])
    (if (or (null? ss) (<= remaining 0))
      (reverse acc)
      (let* ([span (car ss)]
             [text (car span)]
             [len (string-length text)])
        (if (<= len remaining)
          (loop (cdr ss) (- remaining len) (cons span acc))
          (reverse (cons (cons (substring text 0 remaining) (cdr span)) acc)))))))
