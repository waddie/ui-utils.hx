;; Copyright (C) 2026 Tom Waddington
;; SPDX-License-Identifier: MIT

;;; geometry.scm - overlay and pane geometry over `area` structs
;;;
;;; A thin `area` wrapper over geometry-model.scm: the centred modal overlay
;;; every component floats in, and the two-pane picker split. The arithmetic
;;; lives in geometry-model.scm, which is Helix-free and tested headlessly;
;;; this module only requires helix/components for the `area`
;;; constructor/accessors, so it loads only inside Helix.
(require-builtin helix/components)
(require "geometry-model.scm")

(provide OVERLAY-BOTTOM-CLIP
  FULL-OVERLAY-MAX-WIDTH
  MIN-AREA-WIDTH-FOR-PREVIEW
  overlay-area
  two-pane-layout)

;;@doc
;; Centre a modal overlay within `rect`: `scale`% of the terminal width/height,
;; clipping OVERLAY-BOTTOM-CLIP rows from the bottom for the editor status
;; line, centred with equal margins. `scale` is a percentage (clamped 10-100)
;; or 'auto (the default), which fills a terminal narrower than
;; FULL-OVERLAY-MAX-WIDTH and uses 90% above it.
(define (overlay-area rect . opt)
  (let ([r (overlay-rect (area-x rect)
            (area-y rect)
            (area-width rect)
            (area-height rect)
            (if (pair? opt) (car opt) 'auto))])
    (area (list-ref r 0) (list-ref r 1) (list-ref r 2) (list-ref r 3))))

;;@doc
;; Split `overlay` into picker and preview panes. At or below `min-width`
;; (default MIN-AREA-WIDTH-FOR-PREVIEW) the preview is disabled and the picker
;; takes the full width. Returns a hash:
;;   '#:show-preview  boolean
;;   '#:picker-area   area for the picker pane
;;   '#:preview-area  area for the preview pane, or #f
;;   '#:picker-width  width of the picker pane
;;   '#:preview-width width of the preview pane, or 0
(define (two-pane-layout overlay . opt)
  (let* ([min-width (if (pair? opt) (car opt) MIN-AREA-WIDTH-FOR-PREVIEW)]
         [split (two-pane-split (area-width overlay) min-width)]
         [picker-width (car split)]
         [preview-width (car (cdr split))]
         [show-preview (> preview-width 0)]
         [overlay-x (area-x overlay)]
         [overlay-y (area-y overlay)]
         [overlay-height (area-height overlay)]
         [picker-area (area overlay-x overlay-y picker-width overlay-height)]
         [preview-area (if show-preview
                        (area (+ overlay-x picker-width)
                          overlay-y
                          preview-width
                          overlay-height)
                        #f)])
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
