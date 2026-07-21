;; Copyright (C) 2026 Tom Waddington
;; SPDX-License-Identifier: MIT

;;; component.scm - the shared component handler table
;;;
;;; Every overlay in this library installs the same three handlers and differs
;;; only in how it handles events: the cursor is always hidden (these are
;;; read-only overlays, so Helix should not draw a caret into them) and the
;;; required size is whatever Helix offers. Builds a plain hash of closures and
;;; touches no Helix binding, so it loads headlessly.

(provide component-handlers)

;;@doc
;; The handler table for an overlay component. `handle-event` is the
;; component's (state-box event) -> event-result function.
(define (component-handlers handle-event)
  (hash "handle_event" handle-event
    "cursor"
    (lambda (state-box rect) #f)
    "required_size"
    (lambda (state-box size) size)))
