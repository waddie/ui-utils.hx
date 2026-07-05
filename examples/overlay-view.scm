;; Copyright (C) 2026 Tom Waddington
;; SPDX-License-Identifier: MIT

;;; overlay-view.scm - a minimal scrollable read-only overlay
;;;
;;; The overlay-view shell (overlay-view.scm) is the frame every list-shaped
;;; overlay shares: a centred bordered modal over a flat list of rows, with a
;;; cursor, clamp-to-view scrolling, a status line, and the j/k/arrow movement
;;; and q/Esc close keys already wired up. It never mutates editor buffers.
;;;
;;; You supply a state struct plus a spec of accessors over it. This example
;;; shows the smallest useful case: a fixed list of text lines you can scroll
;;; through. To try it, require this file from a plugin (or init.scm) and run
;;; :example-lines.

;; A consuming plugin requires the module by its installed name. Inside this
;; repo the file is a sibling; the "ui-utils.hx/" prefix is how a plugin sees it.
(require "ui-utils.hx/overlay-view.scm")

(provide example-lines)

;; The view owns a mutable state struct. The shell reads it through the
;; accessors in the spec and mutates cursor/top in place as you scroll. Fields
;; you want the shell to move (cursor, top) must be mutable.
(struct lines-state (title rows cursor top) #:mutable #:transparent)

;; Each row is a hash of 'text (the string to draw) and 'tag (a style tag; see
;; style.scm for the tag table - 'file is the plain default).
(define (line->row line)
  (hash 'text line 'tag 'file))

;; The spec binds the shell's generic hooks to this view's state struct. Only
;; the required fields are set here; every optional hook keeps its default
;; (default movement clamps the cursor, q/Esc close, C-u/C-d page).
(define example-spec
  (make-overlay-view
    #:name ; component name and close handle
    "example-lines"
    #:title
    (lambda (state) (lines-state-title state))
    #:rows
    (lambda (state) (lines-state-rows state))
    #:cursor
    lines-state-cursor
    #:set-cursor!
    set-lines-state-cursor!
    #:top
    lines-state-top
    #:set-top!
    set-lines-state-top!
    ;; The bottom line: (cons text tag). 'info is dimmed.
    #:status
    (lambda (state) (cons "j/k move   q quit" 'info))))

;;@doc
;; Open a scrollable overlay listing twenty numbered lines.
(define (example-lines)
  (let ([lines (map (lambda (n) (string-append "line " (to-string n)))
                (range 1 21))])
    ;; open-overlay-view! pushes the component with a fresh state struct. It
    ;; ends in push-component! so a typed command invoking it echoes nothing.
    (open-overlay-view! example-spec
      (lines-state " Example lines " (map line->row lines) 0 0))))
