;; Copyright (C) 2026 Tom Waddington
;; SPDX-License-Identifier: MIT

;;; scroll.scm - scroll-position math shared by overlay components
;;;
;;; Pure integer arithmetic, no component or process dependencies, so it is
;;; unit-testable in isolation. Two strategies:
;;;
;;; - `clamp-top`: the view keeps a `top` (first visible row) and a `cursor`,
;;;   and calls this each render to keep the cursor on screen without
;;;   scrolling past the end of the list (juju's overlay views).
;;; - `scroll-offset-with-padding`: derive the offset from the selection
;;;   alone, keeping a fixed number of items visible above it (nrepl.hx's
;;;   pickers).

(provide clamp-top
  SCROLL-PADDING
  scroll-offset-with-padding)

;;@doc
;; Clamp the scroll `top` so `cursor` stays visible within `height` rows and
;; the list of `total` rows never scrolls past its end. Returns the new top.
(define (clamp-top top cursor height total)
  (let* ([max-top (max 0 (- total height))]
         [t (cond
             [(< cursor top) cursor]
             [(>= cursor (+ top height)) (+ (- cursor height) 1)]
             [else top])])
    (max 0 (min t max-top))))

;; Default number of items to keep above the selection when scrolling.
(define SCROLL-PADDING 5)

;;@doc
;; Scroll offset that keeps `padding` items (default SCROLL-PADDING) visible
;; above the selected `index` when possible. Conservative: not viewport-aware.
(define (scroll-offset-with-padding index . opt)
  (let ([padding (if (pair? opt) (car opt) SCROLL-PADDING)])
    (max 0 (- index padding))))
