;; Copyright (C) 2026 Tom Waddington
;; SPDX-License-Identifier: MIT

;;; menu.scm - a transient-style popup menu (like Magit transients)
;;;
;;; A key-dispatch popup: it lists switches and actions, each bound to a
;;; single key. Pressing a switch key toggles a flag (the menu stays open); an
;;; arg key prompts for a value (the menu stays open); an action key closes
;;; the menu and runs the action with the current switch state.
;;;
;;; The component is generic: callers build entries with menu-info /
;;; menu-switch / menu-arg / menu-action (menu-model.scm) and pass action
;;; thunks that close over whatever they need. The pure entries->rows
;;; projection lives in menu-model.scm. A menu is short and never scrolls; it
;;; draws from the top with no cursor row.

(require-builtin helix/components)
(require "helix/misc.scm")
(require "geometry.scm")
(require "menu-model.scm")
(require "style.scm")
(require "draw.scm")
(require "keys.scm")
(require "component.scm")

(provide show-menu)

(struct menu-state (title entries switches name tag->style overlay-scale)
  #:mutable
  #:transparent)

;;; Rendering ;;;

(define (render-menu state-box rect buffer)
  (let* ([state (unbox state-box)]
         [tag->style (menu-state-tag->style state)]
         [content (draw-frame buffer
                   (overlay-area rect ((menu-state-overlay-scale state)))
                   (menu-state-title state)
                   tag->style)]
         [rows (menu-rows (menu-state-entries state) (menu-state-switches state))])
    ;; No cursor row: -1 never matches a row index.
    (draw-rows buffer content rows -1 0 '() tag->style)
    (draw-status-line buffer content "press a key   q quit" 'info tag->style)))

;;; Event handling ;;;

;; Find the interactive entry whose key matches `event`, or #f.
(define (entry-for-key entries event)
  (let loop ([es entries])
    (cond
      [(null? es) #f]
      [(let ([k (menu-entry-key (car es))]) (and k (char-is? event k))) (car es)]
      [else (loop (cdr es))])))

(define (toggle-switch! state flag)
  (let ([sw (menu-state-switches state)])
    (set-menu-state-switches! state
      (hash-insert sw flag (not (hash-ref sw flag))))))

(define (set-arg! state flag value)
  (set-menu-state-switches! state
    (hash-insert (menu-state-switches state) flag value)))

;; Prompt for an arg entry's value and store it, leaving the menu open. The
;; menu state-struct is shared with the box render reads, so the new value
;; shows on the next frame.
(define (prompt-arg! state entry)
  (push-component!
    (prompt (string-append (hash-ref entry 'label) ": ")
      (lambda (input) (set-arg! state (hash-ref entry 'flag) (or input ""))))))

;; Pops this component by name, so the caller returns event-result/consume
;; rather than event-result/close. Close removes the component by its own name
;; since Helix 969f07d8, but before that it popped whatever was top of the
;; stack, which after this pop is the layer beneath (or, on the action path,
;; whatever the action thunk has just pushed). Same convention as
;; close-picker! in picker.scm.
(define (close-menu state)
  (pop-last-component-by-name! (menu-state-name state)))

(define (handle-menu state-box event)
  (let ([state (unbox state-box)])
    (cond
      [(key-event-escape? event) (close-menu state) event-result/consume]
      [(char-is? event #\q) (close-menu state) event-result/consume]
      [else
        (let ([e (entry-for-key (menu-state-entries state) event)])
          (cond
            [(not e) event-result/consume]
            [(eq? (hash-ref e 'kind) 'switch)
              (toggle-switch! state (hash-ref e 'flag))
              event-result/consume]
            [(eq? (hash-ref e 'kind) 'arg)
              (prompt-arg! state e)
              event-result/consume]
            [else ; action: close, then run with the current switch state
              (let ([thunk (hash-ref e 'action)]
                    [switches (menu-state-switches state)])
                (close-menu state)
                (thunk switches)
                event-result/consume)]))])))

;;; Lifecycle ;;;

;;@doc
;; Open a transient menu titled `title` listing `entries` (built with
;; menu-info / menu-switch / menu-arg / menu-action). Switch keys toggle in
;; place; an action key closes the menu and runs its thunk with the current
;; switch-state hash. Options: `#:name` the component name, `#:tag->style`
;; the styling function, `#:overlay-scale` a thunk -> percent or 'auto per
;; render ('auto fills a terminal under 200 columns, 90% above).
(define (show-menu title entries
         #:name
         [name "ui-menu"]
         #:tag->style
         [tag->style default-tag->style]
         #:overlay-scale
         [overlay-scale (lambda () 'auto)])
  (let* ([state-box (box (menu-state title entries (initial-switches entries)
                          name
                          tag->style
                          overlay-scale))]
         [component (new-component! name state-box render-menu
                     (component-handlers handle-menu))])
    (push-component! component)))
