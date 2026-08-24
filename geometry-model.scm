;; Copyright (C) 2026 Tom Waddington
;; SPDX-License-Identifier: MIT

;;; geometry-model.scm - overlay and pane geometry, as plain integers
;;;
;;; The arithmetic behind geometry.scm: centring a modal overlay in the
;;; terminal, splitting it into two panes, and laying a row out into columns.
;;; Rects are passed and returned as (list x y w h) rather than
;;; helix/components `area` structs, so this module has no Helix dependency and
;;; is unit-testable headlessly. geometry.scm wraps these in `area`.

(provide OVERLAY-BOTTOM-CLIP
  FULL-OVERLAY-MAX-WIDTH
  MIN-AREA-WIDTH-FOR-PREVIEW
  clamp-scale
  resolve-scale
  overlay-rect
  two-pane-split
  layout-spans)

;; Rows clipped from the bottom of the terminal so the editor status line
;; stays visible under the overlay.
(define OVERLAY-BOTTOM-CLIP 2)

;; Terminal width below which an 'auto overlay fills the rect rather than
;; leaving a margin, matching Helix's own overlays (FULL_OVERLAID_MAX_WIDTH in
;; helix-term/src/ui/overlay.rs).
(define FULL-OVERLAY-MAX-WIDTH 200)

;; Scale an 'auto overlay takes at or above FULL-OVERLAY-MAX-WIDTH.
(define AUTO-OVERLAY-SCALE 90)

;; Minimum overlay width to show a preview pane (otherwise single-pane mode).
(define MIN-AREA-WIDTH-FOR-PREVIEW 72)

;;@doc
;; Clamp an overlay scale to 10-100 percent, accepting a string (as read from
;; config) or an integer.
(define (clamp-scale scale)
  (max 10 (min 100 (if (string? scale)
                    (string->int scale)
                    scale))))

(define (auto-scale? scale)
  (or (eq? scale 'auto) (equal? scale "auto")))

;;@doc
;; Resolve an overlay scale against terminal width `tw`. 'auto (or "auto", as
;; read from config) is 100 below FULL-OVERLAY-MAX-WIDTH and AUTO-OVERLAY-SCALE
;; at or above it; any other value is clamped to 10-100 and used as given.
(define (resolve-scale scale tw)
  (if (auto-scale? scale)
    (if (< tw FULL-OVERLAY-MAX-WIDTH) 100 AUTO-OVERLAY-SCALE)
    (clamp-scale scale)))

;;@doc
;; Centre a modal overlay within the terminal rect `tx` `ty` `tw` `th`:
;; `scale`% of the width and height, clipping OVERLAY-BOTTOM-CLIP rows from the
;; bottom for the editor status line, centred with equal margins. `scale` is a
;; percentage (clamped 10-100) or 'auto, which fills a terminal narrower than
;; FULL-OVERLAY-MAX-WIDTH. Returns (list x y w h).
(define (overlay-rect tx ty tw th scale)
  (let* ([s (resolve-scale scale tw)]
         [clipped-h (max 0 (- th OVERLAY-BOTTOM-CLIP))]
         [w (quotient (* tw s) 100)]
         [h (quotient (* clipped-h s) 100)]
         [ox (quotient (- tw w) 2)]
         [oy (quotient (- clipped-h h) 2)])
    (list (+ tx ox) (+ ty oy) w h)))

;;@doc
;; Picker and preview pane widths for an overlay of `width`. At or below
;; `min-width` the preview is disabled: the picker takes the full width and the
;; preview width is 0. Returns (list picker-width preview-width).
(define (two-pane-split width min-width)
  (if (> width min-width)
    (let ([picker-width (quotient width 2)])
      (list picker-width (- width picker-width)))
    (list width 0)))

;;; Span layout ;;;
;;;
;;; A row drawn in columns (draw.scm's span rows) declares each column as a
;;; hash: `'width` for a fixed column, `'flex` for a weighted share of what is
;;; left, neither for `'flex` 1. This turns that declaration into concrete
;;; positions, so the caller need not know the drawing width when it builds
;;; the row.

(define (span-fixed? s) (hash-contains? s 'width))

(define (span-flex-weight s)
  (cond
    [(span-fixed? s) 0]
    [(hash-contains? s 'flex) (max 0 (hash-ref s 'flex))]
    [else 1]))

;;@doc
;; Lay `spans` out left to right across `total-width`. Returns one
;; (cons x width) per span, in order, x relative to the start of the row.
;; Fixed columns are taken first; the remainder is split among the flexing
;; columns by weight, with the division leftover going to the first of them so
;; the row fills exactly. When the fixed columns alone overflow, later columns
;; clamp to zero width rather than running past the end.
(define (layout-spans spans total-width)
  (let* ([w (max 0 total-width)]
         [remaining (max 0 (- w (fixed-total spans)))]
         [weight (weight-total spans)])
    (place-spans spans (flex-widths spans remaining weight) w)))

(define (fixed-total spans)
  (foldl (lambda (s acc) (if (span-fixed? s) (+ acc (max 0 (hash-ref s 'width))) acc))
    0
    spans))

(define (weight-total spans)
  (foldl (lambda (s acc) (+ acc (span-flex-weight s))) 0 spans))

;; Widths for the flexing spans only, in order.
(define (flex-widths spans remaining weight)
  (if (<= weight 0)
    '()
    (let loop ([ss spans] [acc '()] [used 0])
      (if (null? ss)
        (add-leftover (reverse acc) (- remaining used))
        (if (span-fixed? (car ss))
          (loop (cdr ss) acc used)
          (let ([share (quotient (* remaining (span-flex-weight (car ss))) weight)])
            (loop (cdr ss) (cons share acc) (+ used share))))))))

(define (add-leftover widths extra)
  (if (or (null? widths) (<= extra 0))
    widths
    (cons (+ (car widths) extra) (cdr widths))))

;; Walk the spans, consuming a flex width per flexing span, and clamp each to
;; the room left so the row never exceeds `w`.
(define (place-spans spans widths w)
  (let loop ([ss spans] [ws widths] [x 0] [acc '()])
    (if (null? ss)
      (reverse acc)
      (let* ([fixed? (span-fixed? (car ss))]
             [want (if fixed?
                    (max 0 (hash-ref (car ss) 'width))
                    (if (null? ws) 0 (car ws)))]
             [width (min want (max 0 (- w x)))])
        (loop (cdr ss)
          (if (or fixed? (null? ws)) ws (cdr ws))
          (+ x width)
          (cons (cons x width) acc))))))
