;; Copyright (C) 2026 Tom Waddington
;; SPDX-License-Identifier: MIT

;;; style.scm - row-tag styling
;;;
;;; Maps a row's style tag (and whether it is the cursor row or marked) to a
;;; concrete helix style. There is no library-level style registry: plugins
;;; share one Steel VM inside Helix, so a mutable table here would leak one
;;; plugin's styling into another. Plugins needing different base styles build
;;; a tag->style function with `make-tag->style` and pass it to the drawing
;;; helpers per call. Requires helix/components; only loads inside Helix.

(require-builtin helix/components)

(provide color-for-name
  default-tag->style
  make-tag->style)

;;@doc
;; Map a colour symbol to a concrete helix Color, or #f for an unknown name
;; (the caller's base style then applies unchanged).
(define (color-for-name sym)
  (cond
    [(eq? sym 'yellow) Color/Yellow]
    [(eq? sym 'green) Color/Green]
    [(eq? sym 'cyan) Color/Cyan]
    [(eq? sym 'blue) Color/LightBlue]
    [(eq? sym 'magenta) Color/Magenta]
    [(eq? sym 'red) Color/Red]
    [(eq? sym 'white) Color/White]
    [else #f]))

;; The default base style per tag. Unknown tags fall back to the plain style.
(define (base-style-for-tag tag)
  (cond
    [(eq? tag 'title) (style-with-bold (style))]
    [(eq? tag 'header-label) (style-with-bold (style))]
    [(eq? tag 'section) (style-with-bold (style))]
    [(eq? tag 'file) (style)]
    [(eq? tag 'diff-add) (style-fg (style) Color/Green)]
    [(eq? tag 'diff-del) (style-fg (style) Color/Red)]
    [(eq? tag 'diff-header) (style-fg (style) Color/Cyan)]
    [(eq? tag 'diff-context) (style-with-dim (style))]
    [(eq? tag 'diff-meta) (style-with-dim (style))]
    [(eq? tag 'commit) (style-fg (style) Color/LightBlue)]
    [(eq? tag 'info) (style-with-dim (style))]
    [(eq? tag 'error) (style-fg (style) Color/Red)]
    [else (style)]))

;; The cursor row is drawn reversed so it reads clearly under any theme; a
;; marked (but non-cursor) row is bolded.
(define (finish-style base selected? marked?)
  (cond
    [selected? (style-with-reversed base)]
    [marked? (style-with-bold base)]
    [else base]))

;;@doc
;; The default (tag selected? [marked?]) -> style function used by the drawing
;; helpers when the caller passes none.
(define (default-tag->style tag selected? . opt)
  (finish-style (base-style-for-tag tag) selected? (and (pair? opt) (car opt))))

;;@doc
;; A tag->style function with per-tag base-style overrides. `overrides` maps a
;; tag symbol to a thunk returning its base style (a thunk, so the style is
;; recomputed per render and live config changes take effect). Tags not in
;; `overrides` use the default table; the selected/marked post-processing is
;; applied either way.
(define (make-tag->style overrides)
  (lambda (tag selected? . opt)
    (let ([base (if (hash-contains? overrides tag)
                 ((hash-ref overrides tag))
                 (base-style-for-tag tag))])
      (finish-style base selected? (and (pair? opt) (car opt))))))
