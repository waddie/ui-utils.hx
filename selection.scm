;; Copyright (C) 2026 Tom Waddington
;; SPDX-License-Identifier: MIT

;;; selection.scm - the marked-set selection model
;;;
;;; Pure transitions on a list of marked entries. Views keep a selection list
;;; in their state; actions operate on the marked set, or - when nothing is
;;; marked - on the entry under the cursor, so the common single-target case
;;; needs no marking.
;;;
;;; That cursor fallback (`action-indices`) is the row-list policy the
;;; overlay views use. It is deliberately not what the picker does with a
;;; multi-select payload: there an empty selection is a meaningful answer that
;;; the accept callback receives as '(), not a request to act on the cursor.

(provide toggle-index
  toggle-value
  action-indices)

;;@doc
;; `sel` with index `i` toggled in or out.
(define (toggle-index sel i)
  (if (member i sel)
    (filter (lambda (x) (not (= x i))) sel)
    (cons i sel)))

;;@doc
;; `lst` with value `v` toggled in or out (equal? comparison).
(define (toggle-value lst v)
  (if (member v lst)
    (filter (lambda (x) (not (equal? x v))) lst)
    (cons v lst)))

;;@doc
;; The indices an action applies to: the marked set, else the cursor alone.
(define (action-indices sel cursor)
  (if (null? sel) (list cursor) sel))
