;; Copyright (C) 2026 Tom Waddington
;; SPDX-License-Identifier: MIT

;;; overlay-view.scm - the scrollable read-only overlay shell
;;;
;;; The frame every list-shaped overlay shares: a centred bordered modal, a
;;; cursor over a flat row list, clamp-to-view scrolling, a status line, and
;;; the movement/close key skeleton. The view owns its keys: every event is
;;; consumed while it is open, and it never mutates editor buffers.
;;;
;;; The shell knows nothing of the caller's model. A view supplies a spec
;;; (`make-overlay-view`) of accessors over its own state struct plus hooks:
;;; `#:rows` projects state to drawable row hashes, `#:on-key` handles the
;;; view's action keys (consulted before the shell's defaults, so a view can
;;; rebind anything), `#:move!`/`#:page!`/`#:edge!` override movement (e.g. to
;;; skip non-selectable rows), `#:on-close` runs side effects before the pop.
;;; State lives mutable in a box for the component's lifetime; handlers mutate
;;; it in place, Helix re-renders any layer that consumed an event, and render
;;; reads the same box.

(require-builtin helix/components)
(require "helix/misc.scm")
(require "geometry.scm")
(require "scroll.scm")
(require "keys.scm")
(require "style.scm")
(require "draw.scm")

(provide make-overlay-view
  open-overlay-view!
  close-overlay-view!)

(struct overlay-view
  (name title rows get-cursor set-cursor! get-top set-top! status marked
    on-key
    move!
    page!
    edge!
    page-size
    on-close
    tag->style
    overlay-scale)
  #:transparent)

;;@doc
;; Build an overlay-view spec. Required: `#:name` (component name, also the
;; close handle), `#:title` (state -> string), `#:rows` (state -> list of
;; (hash 'text .. 'tag ..)), the cursor and top accessors over the view's
;; state struct, and `#:status` (state -> (cons text tag)) for the bottom
;; line. Optional hooks and their defaults:
;;   #:marked        state -> marked row indices ('())
;;   #:on-key        (state-box event) -> event-result or #f to fall through
;;   #:move!         (state delta) -> any; default clamps cursor into range
;;   #:page!         (state delta) -> any; default delegates to #:move!
;;   #:edge!         (state 'top|'bottom) -> any; default jumps to first/last
;;   #:page-size     rows per C-u/C-d page (10)
;;   #:on-close      state-box -> any; runs before the component pops
;;   #:tag->style    style function (default-tag->style)
;;   #:overlay-scale thunk -> percent, evaluated per render (90)
(define (make-overlay-view #:name name
         #:title
         title
         #:rows
         rows
         #:cursor
         get-cursor
         #:set-cursor!
         set-cursor!
         #:top
         get-top
         #:set-top!
         set-top!
         #:status
         status
         #:marked
         [marked (lambda (state) '())]
         #:on-key
         [on-key (lambda (state-box event) #f)]
         #:move!
         [move! #f]
         #:page!
         [page! #f]
         #:edge!
         [edge! #f]
         #:page-size
         [page-size 10]
         #:on-close
         [on-close (lambda (state-box) #t)]
         #:tag->style
         [tag->style default-tag->style]
         #:overlay-scale
         [overlay-scale (lambda () 90)])
  (let* ([move-fn (or move! (default-move rows get-cursor set-cursor!))]
         [page-fn (or page! move-fn)]
         [edge-fn (or edge! (default-edge rows set-cursor!))])
    (overlay-view name title rows get-cursor set-cursor! get-top set-top!
      status
      marked
      on-key
      move-fn
      page-fn
      edge-fn
      page-size
      on-close
      tag->style
      overlay-scale)))

;; Each branch returns a real value, never bare (void): Steel miscompiles a
;; function whose every tail branch evaluates to void (see QUIRKS.md).
(define (default-move rows get-cursor set-cursor!)
  (lambda (state delta)
    (let* ([n (length (rows state))]
           [c (+ (get-cursor state) delta)])
      (if (> n 0)
        (begin
          (set-cursor! state (max 0 (min c (- n 1))))
          #t)
        #t))))

(define (default-edge rows set-cursor!)
  (lambda (state which)
    (let ([n (length (rows state))])
      (if (> n 0)
        (begin
          (set-cursor! state (if (eq? which 'top) 0 (- n 1)))
          #t)
        #t))))

;;; Rendering ;;;

(define (render-overlay spec state-box rect buffer)
  (let* ([state (unbox state-box)]
         [content (draw-frame buffer
                   (overlay-area rect ((overlay-view-overlay-scale spec)))
                   ((overlay-view-title spec) state)
                   (overlay-view-tag->style spec))]
         [rows ((overlay-view-rows spec) state)]
         [height (visible-row-count content)]
         [top (clamp-top ((overlay-view-get-top spec) state)
               ((overlay-view-get-cursor spec) state)
               height
               (length rows))])
    ((overlay-view-set-top! spec) state top)
    (draw-rows buffer content rows
      ((overlay-view-get-cursor spec) state)
      top
      ((overlay-view-marked spec) state)
      (overlay-view-tag->style spec))
    (let ([st ((overlay-view-status spec) state)])
      (draw-status-line buffer content (car st) (cdr st)
        (overlay-view-tag->style spec)))))

;;; Event handling ;;;

;; `#:on-key` runs first so views can bind action keys (including rebinding
;; the shell's); a #f result falls through to the movement/close defaults.
;; The final else consumes: the view owns all input while open.
(define (handle-overlay spec state-box event)
  (let ([custom ((overlay-view-on-key spec) state-box event)])
    (if custom
      custom
      (let ([state (unbox state-box)])
        (cond
          [(key-event-escape? event)
            (close-overlay-view! spec state-box)
            event-result/close]
          [(char-is? event #\q)
            (close-overlay-view! spec state-box)
            event-result/close]
          [(or (key-event-up? event) (char-is? event #\k))
            ((overlay-view-move! spec) state -1)
            event-result/consume]
          [(or (key-event-down? event) (char-is? event #\j))
            ((overlay-view-move! spec) state 1)
            event-result/consume]
          [(ctrl-char? event #\u)
            ((overlay-view-page! spec) state (- (overlay-view-page-size spec)))
            event-result/consume]
          [(ctrl-char? event #\d)
            ((overlay-view-page! spec) state (overlay-view-page-size spec))
            event-result/consume]
          [(key-event-home? event)
            ((overlay-view-edge! spec) state 'top)
            event-result/consume]
          [(key-event-end? event)
            ((overlay-view-edge! spec) state 'bottom)
            event-result/consume]
          [else event-result/consume])))))

;;; Lifecycle ;;;

(define (overlay-handlers spec)
  (hash "handle_event"
    (lambda (state-box event) (handle-overlay spec state-box event))
    "cursor"
    (lambda (state-box rect) #f)
    "required_size"
    (lambda (state-box size) size)))

;;@doc
;; Push the overlay for `spec` with `state` (a fresh state struct). An optional
;; `on-open` is called with the state box before the push, for a view that
;; needs to keep the box (e.g. to refresh out-of-band); it must not return the
;; box. This function ends in `push-component!` so a typed command invoking it
;; returns a value Helix does not echo.
(define (open-overlay-view! spec state . opt)
  (let* ([state-box (box state)]
         [on-open (if (pair? opt) (car opt) #f)]
         [component (new-component! (overlay-view-name spec)
                     state-box
                     (lambda (sb rect buffer) (render-overlay spec sb rect buffer))
                     (overlay-handlers spec))])
    (when on-open (on-open state-box))
    (push-component! component)))

;;@doc
;; Run the spec's #:on-close hook, then pop the component by name.
(define (close-overlay-view! spec state-box)
  ((overlay-view-on-close spec) state-box)
  (pop-last-component-by-name! (overlay-view-name spec)))
