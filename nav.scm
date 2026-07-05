;; Copyright (C) 2026 Tom Waddington
;; SPDX-License-Identifier: MIT

;;; nav.scm - list-index navigation over row lists
;;;
;;; Pure reads over a flat row list: section jumps, selectable-row scans, and
;;; in-buffer search. Indices are positions in the row list, so the caller can
;;; drop the result straight into its cursor. The library knows nothing about
;;; row shapes: callers pass predicates (`section?`, `selectable?`) and an
;;; accessor (`row-text`) over their own rows.

(require "strings.scm")

(provide section-row-indices
  next-section-index
  prev-section-index
  parent-section-index
  nearest-selectable-index
  search-matches)

;;@doc
;; The indices of rows satisfying `section?` in `rows`.
(define (section-row-indices rows section?)
  (let loop ([rs rows] [i 0] [acc '()])
    (cond
      [(null? rs) (reverse acc)]
      [(section? (car rs)) (loop (cdr rs) (+ i 1) (cons i acc))]
      [else (loop (cdr rs) (+ i 1) acc)])))

;;@doc
;; The nearest section index after `from`, or `from` when none (no wrap).
(define (next-section-index rows from section?)
  (let loop ([is (section-row-indices rows section?)])
    (cond
      [(null? is) from]
      [(> (car is) from) (car is)]
      [else (loop (cdr is))])))

;;@doc
;; The nearest section index before `from`, or `from` when none (no wrap).
(define (prev-section-index rows from section?)
  (let loop ([is (reverse (section-row-indices rows section?))])
    (cond
      [(null? is) from]
      [(< (car is) from) (car is)]
      [else (loop (cdr is))])))

;;@doc
;; The enclosing section index at or before `from` (so a child row jumps up to
;; its section). `from` itself when it precedes the first section.
(define (parent-section-index rows from section?)
  (let ([n (length rows)])
    (let loop ([i (min from (- n 1))])
      (cond
        [(< i 0) from]
        [(section? (list-ref rows i)) i]
        [else (loop (- i 1))]))))

;;@doc
;; Index of the nearest row satisfying `selectable?`, scanning from `from`
;; (inclusive, clamped into range) in direction `dir` (+1/-1), falling back to
;; the opposite direction, or #f when no row qualifies. Backs page movement
;; that must land on a selectable row even when the jump overshoots the list.
(define (nearest-selectable-index rows from dir selectable?)
  (let ([n (length rows)])
    (if (= n 0)
      #f
      (let ([start (max 0 (min from (- n 1)))])
        (let ([hit (scan-selectable rows start dir n selectable?)])
          (if hit hit (scan-selectable rows start (- 0 dir) n selectable?)))))))

(define (scan-selectable rows i dir n selectable?)
  (cond
    [(or (< i 0) (>= i n)) #f]
    [(selectable? (list-ref rows i)) i]
    [else (scan-selectable rows (+ i dir) dir n selectable?)]))

;;@doc
;; The indices of rows whose `row-text` contains `query`, case-insensitive.
;; '() for a blank query.
(define (search-matches rows query row-text)
  (if (or (not query) (string=? (string-trim query) ""))
    '()
    (let loop ([rs rows] [i 0] [acc '()])
      (cond
        [(null? rs) (reverse acc)]
        [(string-contains-ci? (row-text (car rs)) query)
          (loop (cdr rs) (+ i 1) (cons i acc))]
        [else (loop (cdr rs) (+ i 1) acc)]))))
