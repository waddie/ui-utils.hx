;; Copyright (C) 2026 Tom Waddington
;; SPDX-License-Identifier: MIT

;;; picker-preview.scm - a picker whose preview lines carry styled spans
;;;
;;; The #:preview closure returns one entry per line, and a line takes either
;;; of two shapes: a (text . style) pair styled as a whole, or a list of such
;;; pairs drawn left to right. The second shape is what syntax highlighting
;;; needs, since a line of code carries several colours.
;;;
;;; To try it, require this file from a plugin (or init.scm) and run
;;; :example-picker-preview.

(require (only-in "ui-utils.hx/picker.scm" make-picker show-picker!))
(require-builtin helix/components)

(provide example-picker-preview)

;; Styles are built per call, not cached, so a theme change takes effect.
(define (key-style) (style-fg (style) Color/Magenta))
(define (str-style) (style-fg (style) Color/Green))
(define (dim-style) (style-with-dim (style)))

;; A stand-in for a highlighter: three lines of pretend EDN, where the first
;; two are span lists and the last is a plain pair.
(define (preview-lines name)
  (list
    (list (cons ":paths " (key-style)) (cons "[\"src\"]" (str-style)))
    (list (cons ":deps " (key-style))
      (cons "{" (style))
      (cons "\"" (str-style))
      (cons name (str-style))
      (cons "\"" (str-style))
      (cons "}" (style)))
    (cons ";; one plain, single-styled line" (dim-style))))

;;@doc
;; Open a picker whose preview pane mixes span lines and plain lines.
(define (example-picker-preview)
  (show-picker!
    (make-picker #:name
      "example-picker-preview"
      #:items
      (list "alpha" "beta" "gamma")
      #:item-label
      (lambda (item) item)
      #:preview
      (lambda (item width) (preview-lines item))
      #:preview-empty
      "No item selected"
      #:on-accept
      (lambda (item) item)))
  ;; Return void so the state box is not echoed onto the status line.
  (if #f #f))
