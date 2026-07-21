;; Copyright (C) 2026 Tom Waddington
;; SPDX-License-Identifier: MIT

;;; geometry-model.scm - overlay and pane geometry, as plain integers
;;;
;;; The arithmetic behind geometry.scm: centring a modal overlay in the
;;; terminal and splitting it into two panes. Rects are passed and returned as
;;; (list x y w h) rather than helix/components `area` structs, so this module
;;; has no Helix dependency and is unit-testable headlessly. geometry.scm wraps
;;; these in `area`.

(provide OVERLAY-BOTTOM-CLIP
  MIN-AREA-WIDTH-FOR-PREVIEW
  clamp-scale
  overlay-rect
  two-pane-split)

;; Rows clipped from the bottom of the terminal so the editor status line
;; stays visible under the overlay.
(define OVERLAY-BOTTOM-CLIP 2)

;; Minimum overlay width to show a preview pane (otherwise single-pane mode).
(define MIN-AREA-WIDTH-FOR-PREVIEW 72)

;;@doc
;; Clamp an overlay scale to 10-100 percent, accepting a string (as read from
;; config) or an integer.
(define (clamp-scale scale)
  (max 10 (min 100 (if (string? scale)
                    (string->int scale)
                    scale))))

;;@doc
;; Centre a modal overlay within the terminal rect `tx` `ty` `tw` `th`:
;; `scale`% (clamped 10-100) of the width and height, clipping
;; OVERLAY-BOTTOM-CLIP rows from the bottom for the editor status line, centred
;; with equal margins. Returns (list x y w h).
(define (overlay-rect tx ty tw th scale)
  (let* ([s (clamp-scale scale)]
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
