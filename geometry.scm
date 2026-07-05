;; Copyright (C) 2026 Tom Waddington
;; SPDX-License-Identifier: MIT

;;; geometry.scm - overlay and pane geometry
;;;
;;; Rect math over helix/components `area` structs: the centred modal overlay
;;; every component floats in, and the two-pane picker split. Requires
;;; helix/components (for the `area` constructor/accessors).
(require-builtin helix/components)

(provide OVERLAY-BOTTOM-CLIP
  MIN-AREA-WIDTH-FOR-PREVIEW
  overlay-area
  two-pane-layout)

;; Rows clipped from the bottom of the terminal so the editor status line
;; stays visible under the overlay.
(define OVERLAY-BOTTOM-CLIP 2)

;; Minimum overlay width to show a preview pane (otherwise single-pane mode).
(define MIN-AREA-WIDTH-FOR-PREVIEW 72)

(define (clamp-scale scale)
  (max 10 (min 100 (if (string? scale)
                    (string->int scale)
                    scale))))

;;@doc
;; Centre a modal overlay within `rect`: `scale`% (default 90, clamped
;; 10-100) of the terminal width/height, clipping OVERLAY-BOTTOM-CLIP rows
;; from the bottom for the editor status line, centred with equal margins.
(define (overlay-area rect . opt)
  (let* ([scale (clamp-scale (if (pair? opt) (car opt) 90))]
         [tw (area-width rect)]
         [th (area-height rect)]
         [tx (area-x rect)]
         [ty (area-y rect)]
         [clipped-h (max 0 (- th OVERLAY-BOTTOM-CLIP))]
         [w (quotient (* tw scale) 100)]
         [h (quotient (* clipped-h scale) 100)]
         [ox (quotient (- tw w) 2)]
         [oy (quotient (- clipped-h h) 2)])
    (area (+ tx ox) (+ ty oy) w h)))

;;@doc
;; Split `overlay` into picker and preview panes. Below
;; `min-width` (default MIN-AREA-WIDTH-FOR-PREVIEW) the preview is disabled
;; and the picker takes the full width. Returns a hash:
;;   '#:show-preview  boolean
;;   '#:picker-area   area for the picker pane
;;   '#:preview-area  area for the preview pane, or #f
;;   '#:picker-width  width of the picker pane
;;   '#:preview-width width of the preview pane, or 0
(define (two-pane-layout overlay . opt)
  (let* ([min-width (if (pair? opt) (car opt) MIN-AREA-WIDTH-FOR-PREVIEW)]
         [overlay-width (area-width overlay)]
         [overlay-height (area-height overlay)]
         [overlay-x (area-x overlay)]
         [overlay-y (area-y overlay)]
         [show-preview (> overlay-width min-width)]
         [picker-width (if show-preview
                        (quotient overlay-width 2)
                        overlay-width)]
         [picker-area (area overlay-x overlay-y picker-width overlay-height)]
         [preview-area (if show-preview
                        (area (+ overlay-x picker-width)
                          overlay-y
                          (- overlay-width picker-width)
                          overlay-height)
                        #f)]
         [preview-width (if show-preview
                         (- overlay-width picker-width)
                         0)])
    (hash '#:show-preview
      show-preview
      '#:picker-area
      picker-area
      '#:preview-area
      preview-area
      '#:picker-width
      picker-width
      '#:preview-width
      preview-width)))
