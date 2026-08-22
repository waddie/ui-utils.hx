;; Copyright (C) 2026 Tom Waddington
;; SPDX-License-Identifier: MIT

;;; picker.scm - a filterable list-picker component
;;;
;;; A centred modal list with optional type-to-filter, optional column layout,
;;; optional multi-select checkboxes, and an optional preview pane (shown only
;;; when the overlay is wide enough). The picker owns its keys while open and
;;; never mutates editor buffers; accepting invokes a caller-supplied
;;; callback.
;;;
;;; The filter line is a one-line text input with a caret, editable under
;;; Helix's prompt keys. The caret arithmetic is line-edit.scm; this file owns
;;; the key map and the state. Helix draws no cursor into an overlay
;;; component, so the block in the filter bar is ours to place.
;;;
;;; The component knows nothing of what it lists: items are opaque, and the
;;; spec (`make-picker`) supplies accessors and hooks. Preview caching belongs
;;; in the caller's `#:preview` closure (memoize there if fetching is
;;; expensive), which keeps sessions/FFI out of this library.
;;;
;;; Two close conventions exist in the wild and both are preserved
;;; (`#:close-mode`): 'pop pops this component by name before running the
;;; accept callback; 'return-close runs the callback and returns
;;; event-result/close, which removes this component by its own name. Helix
;;; popped whatever was top of the stack instead before 969f07d8, so 'pop is
;;; the safer choice on older builds, and the clearer one when the accept
;;; callback pushes a replacement component.

(require-builtin helix/components)
(require "helix/misc.scm")
(require "geometry.scm")
(require "scroll.scm")
(require "keys.scm")
(require "strings.scm")
(require "selection.scm")
(require "picker-model.scm")
(require "line-edit.scm")
(require "draw.scm")
(require "component.scm")

;; make-picker and the picker-spec struct live in picker-model.scm so that spec
;; construction stays Helix-free and testable; they are re-exported here so
;; consumers keep requiring one module.
(provide make-picker
  show-picker!
  picker-refilter!
  picker-current-item)

;; filtered/cursor/scroll/preview-scroll/filter-text/filter-caret/selected
;; mutate in place; preview-width tracks the pane width across renders so
;; preview scrolling can re-derive line counts. filter-caret is a character
;; index into filter-text, and has to live here rather than in the spec: it is
;; per-session state, and the draw reads it to place the cursor.
(struct picker-state
  (spec filtered cursor scroll preview-scroll filter-text filter-caret selected preview-width)
  #:mutable
  #:transparent)

;; The spec's filter function, defaulting to fuzzy-match over item labels (or,
;; under #:filter-columns?, per column over the `%name pattern` query syntax)
;; when the spec asked for filtering without supplying one. Resolved here at
;; use rather than in make-picker so that spec construction touches no Helix
;; builtin and stays headlessly testable.
(define (spec-filter-fn spec)
  (let ([given (picker-spec-filter-fn spec)])
    (cond
      [given given]
      [(not (picker-spec-filter? spec)) #f]
      ;; pair?, not truthiness: an empty column list has no primary column.
      [(and (picker-spec-filter-columns? spec) (pair? (picker-spec-columns spec)))
        (make-column-filter fuzzy-match
          (picker-spec-columns spec)
          (picker-spec-primary-column spec))]
      [else (make-item-filter fuzzy-match (picker-spec-item-label spec))])))

;;; State reads ;;;

(define (picker-current-item state)
  (let ([filtered (picker-state-filtered state)]
        [c (picker-state-cursor state)])
    (if (and (>= c 0) (< c (length filtered)))
      (list-ref filtered c)
      #f)))

;;; State transitions ;;;

(define (move-cursor! spec state delta)
  (let ([c (picker-move (picker-state-cursor state) delta (length (picker-state-filtered state)))])
    (after-cursor-change! spec state c)))

(define (page-cursor! spec state direction)
  (let ([c (picker-page (picker-state-cursor state)
            direction
            (length (picker-state-filtered state))
            (picker-spec-page-size spec))])
    (after-cursor-change! spec state c)))

(define (boundary-cursor! spec state which)
  (let ([c (picker-boundary which (length (picker-state-filtered state)))])
    (after-cursor-change! spec state c)))

(define (after-cursor-change! spec state c)
  (set-picker-state-cursor! state c)
  (set-picker-state-scroll! state
    (scroll-offset-with-padding c (picker-spec-scroll-padding spec)))
  (set-picker-state-preview-scroll! state 0)
  c)

(define (set-filter! spec state text caret)
  (let ([old-text (picker-state-filter-text state)])
    (set-picker-state-filtered! state ((spec-filter-fn spec) (picker-spec-items spec) text))
    (set-picker-state-filter-text! state text)
    (set-picker-state-filter-caret! state (max 0 (min caret (string-length text))))
    (set-picker-state-cursor! state 0)
    (set-picker-state-scroll! state 0)
    (set-picker-state-preview-scroll! state 0)
    ;; Only on a genuine text change: picker-refilter! re-enters with the same
    ;; text and must not re-trigger the callback.
    (when (and (picker-spec-on-filter-change spec) (not (equal? old-text text)))
      ((picker-spec-on-filter-change spec) text))))

;;@doc
;; Re-run the current filter over the spec's items (after the caller mutates
;; item-derived data). A no-op for pickers without a filter.
(define (picker-refilter! state)
  (let ([spec (picker-state-spec state)])
    (when (spec-filter-fn spec)
      (set-filter! spec state (picker-state-filter-text state) (picker-state-filter-caret state)))
    #t))

(define (scroll-preview! spec state delta)
  (let ( ;; The windowed branch re-derives the line count from the preview
        ;; closure, so it needs both: a window set without a preview would
        ;; otherwise apply #f.
        [window (and (picker-spec-preview-scroll-window spec)
                 (picker-spec-preview spec)
                 (picker-spec-preview-scroll-window spec))]
        [cur (picker-state-preview-scroll state)])
    (if (not window)
      (set-picker-state-preview-scroll! state (max 0 (+ cur delta)))
      (let* ([item (picker-current-item state)]
             [lines (and item
                     ((picker-spec-preview spec) item (picker-state-preview-width state)))])
        (when (list? lines)
          (set-picker-state-preview-scroll! state
            (clamp-scroll cur delta (length lines) window)))))
    #t))

;;; Rendering ;;;

(define (cursor-row-style spec)
  (if (eq? (picker-spec-selected-style spec) 'theme)
    (theme-scope *helix.cx* "ui.menu.selected")
    (style-fg (style) Color/Blue)))

(define (row-style spec item cursor?)
  (if cursor?
    (cursor-row-style spec)
    (let ([s ((picker-spec-item-style spec) item)])
      (if s s (style)))))

(define (simple-row-text spec state item cursor?)
  (let ([prefix (if cursor? "> " "  ")]
        [checkbox (if (picker-spec-multi-select? spec)
                   (if (member item (picker-state-selected state)) "[✓] " "[ ] ")
                   "")])
    (string-append prefix checkbox ((picker-spec-item-label spec) item))))

(define (render-picker state-box rect buffer)
  (let* ([state (unbox state-box)]
         [spec (picker-state-spec state)]
         [overlay (overlay-area rect ((picker-spec-overlay-scale spec)))]
         [two-pane (and (picker-spec-preview spec) #t)]
         [layout (if two-pane (two-pane-layout overlay) #f)]
         [show-preview (and layout (hash-ref layout '#:show-preview))]
         [picker-pane (if layout (hash-ref layout '#:picker-area) overlay)]
         [preview-pane (and layout (hash-ref layout '#:preview-area))])
    (buffer/clear buffer overlay)
    (block/render buffer picker-pane (bordered-block 'quiet))
    (when show-preview
      (block/render buffer preview-pane (bordered-block 'quiet)))
    (let* ([px (+ (area-x picker-pane) 2)]
           [py (+ (area-y picker-pane) 1)]
           [content-width (max 0 (- (area-width picker-pane) 4))]
           [content-height (max 0 (- (area-height picker-pane) 2))]
           [list-y (draw-picker-header buffer px py content-width state spec)]
           [list-height (max 0 (- content-height (- list-y py)))])
      (draw-picker-list buffer px list-y content-width list-height state spec)
      (when show-preview
        (let ([prx (+ (area-x preview-pane) 2)]
              [pry (+ (area-y preview-pane) 1)]
              [pw (max 0 (- (area-width preview-pane) 4))]
              [ph (max 0 (- (area-height preview-pane) 2))])
          (set-picker-state-preview-width! state pw)
          (draw-picker-preview buffer prx pry pw ph state spec))))))

;; Draw the stacked header lines (title, instructions, filter bar + separator,
;; column header) and return the y where the list starts.
(define (draw-picker-header buffer px py width state spec)
  (let* ([y py]
         [y (if (picker-spec-title spec)
             (begin
               (frame-set-string! buffer px y (picker-spec-title spec) (style))
               (+ y 1))
             y)]
         [y (if (picker-spec-instructions spec)
             (begin
               (frame-set-string! buffer px y (picker-spec-instructions spec)
                 (style-fg (style) Color/Gray))
               (+ y 1))
             y)]
         ;; A blank line separates the header text from the list.
         [y (if (> y py) (+ y 1) y)]
         [y (if (picker-spec-filter? spec)
             (begin
               ;; Dynamic pickers (items behind #:filter-fn) keep spec items
               ;; empty, so never show a total below the match count.
               (draw-filter-bar buffer px y width
                 (picker-state-filter-text state)
                 (length (picker-state-filtered state))
                 (max (length (picker-state-filtered state))
                   (length (picker-spec-items (picker-state-spec state))))
                 (picker-state-filter-caret state))
               (frame-set-string! buffer px (+ y 1) (make-string width #\─) (style))
               (+ y 2))
             y)]
         [y (if (picker-spec-columns spec)
             (begin
               (frame-set-string! buffer px y
                 (truncate-string/dots
                   (format-column-header (picker-spec-columns spec)
                     (column-widths (picker-spec-columns spec)
                       width
                       (picker-spec-min-display-width spec)
                       (picker-spec-column-spacing spec)))
                   width)
                 (style))
               (+ y 1))
             y)])
    y))

;; Both messages key off the *filtered* list (not the spec items), so dynamic
;; pickers whose items live behind #:filter-fn render one too instead of
;; showing a blank body. Which one turns on the filter text rather than the
;; item count: an empty list under a filter is the filter's doing, and saying
;; there is nothing to select reads as though the history itself were empty.
(define (draw-picker-list buffer x y width height state spec)
  (if (null? (picker-state-filtered state))
    (frame-set-string! buffer x y
      (truncate-string/dots
        (if (equal? "" (picker-state-filter-text state))
          (picker-spec-empty-message spec)
          (picker-spec-no-match-message spec))
        width)
      (style-fg (style) Color/Gray))
    (let* ([filtered (picker-state-filtered state)]
           [cursor (picker-state-cursor state)]
           [scroll (picker-state-scroll state)]
           [total (length filtered)]
           [end (min total (+ scroll (max 0 height)))]
           [widths (and (picker-spec-columns spec)
                    (column-widths (picker-spec-columns spec)
                      width
                      (picker-spec-min-display-width spec)
                      (picker-spec-column-spacing spec)))])
      (let loop ([i scroll])
        (when (< i end)
          (let* ([item (list-ref filtered i)]
                 [cursor? (= i cursor)]
                 [text (if widths
                        (format-column-row (if cursor? "> " "  ")
                          (picker-spec-columns spec)
                          widths
                          item)
                        (simple-row-text spec state item cursor?))])
            (frame-set-string! buffer x (+ y (- i scroll))
              (truncate-string/dots text width)
              (row-style spec item cursor?))
            (loop (+ i 1))))))))

;; One preview line, in either of the two shapes the #:preview contract allows:
;; a (text . style) pair styled as a whole, or a list of such pairs drawn left
;; to right as spans. An empty span list draws nothing.
(define (draw-preview-line buffer x y width line)
  (cond
    [(null? line) void]
    [(string? (car line))
      (frame-set-string! buffer x y
        (truncate-string/dots (car line) width)
        (cdr line))]
    [else
      (let loop ([spans (fit-spans line width)]
                 [dx 0])
        (when (not (null? spans))
          (let ([text (car (car spans))])
            (frame-set-string! buffer (+ x dx) y text (cdr (car spans)))
            (loop (cdr spans) (+ dx (string-length text))))))]))

(define (draw-picker-preview buffer x y width height state spec)
  (let ([item (picker-current-item state)])
    (if (not item)
      (frame-set-string! buffer x y (picker-spec-preview-empty spec)
        (style-fg (style) Color/Gray))
      (let ([lines ((picker-spec-preview spec) item width)])
        (if (not lines)
          (frame-set-string! buffer x y (picker-spec-preview-missing spec) (style))
          (let* ([scroll (picker-state-preview-scroll state)]
                 [total (length lines)]
                 [end (min total (+ scroll height))])
            (let loop ([i scroll])
              (when (< i end)
                (draw-preview-line buffer x (+ y (- i scroll)) width
                  (list-ref lines i))
                (loop (+ i 1))))
            (when (and (picker-spec-preview-scrollbar? spec) (> total height))
              (draw-scroll-indicator buffer (+ x width) y height scroll total
                (min height total)))))))))

;;; Accepting ;;;

;; Close per the spec's mode, invoking `action` with the accept payload. See
;; the module header for the two conventions.
(define (accept! spec state action)
  (let ([payload (if (picker-spec-multi-select? spec)
                  (picker-state-selected state)
                  (picker-current-item state))])
    (if (eq? (picker-spec-close-mode spec) 'pop)
      (begin
        (pop-last-component-by-name! (picker-spec-name spec))
        (run-accept action payload (picker-spec-multi-select? spec))
        event-result/consume)
      (begin
        (run-accept action payload (picker-spec-multi-select? spec))
        event-result/close))))

;; Single-select callbacks are only invoked with an item; multi-select always
;; receives the (possibly empty) selection list.
(define (run-accept action payload multi?)
  (if (or multi? payload)
    (begin (action payload) #t)
    #t))

;;; Event handling ;;;

(define (matching-accept-action spec event)
  (let loop ([as (picker-spec-accept-actions spec)])
    (cond
      [(null? as) #f]
      [((car (car as)) event) (cdr (car as))]
      [else (loop (cdr as))])))

(define (close-picker! spec)
  (if (eq? (picker-spec-close-mode spec) 'pop)
    (begin (pop-last-component-by-name! (picker-spec-name spec)) event-result/consume)
    event-result/close))

(define (handle-picker state-box event)
  (let* ([state (unbox state-box)]
         [spec (picker-state-spec state)]
         [custom ((picker-spec-keys spec) state-box event)])
    (if custom
      custom
      (let ([action (matching-accept-action spec event)])
        (cond
          [action (accept! spec state action)]
          [(key-event-escape? event) (close-picker! spec)]
          [(and (picker-spec-filter? spec) (ctrl-char? event #\c)) (close-picker! spec)]
          [(key-event-enter? event) (accept! spec state (picker-spec-on-accept spec))]
          [(picker-spec-filter? spec) (handle-filter-keys spec state state-box event)]
          [else (handle-plain-keys spec state state-box event)])))))

;; Move the caret and nothing else. An edit re-runs the filter and sends the
;; list cursor back to the top; a motion within the line must do neither.
(define (move-caret! state caret)
  (set-picker-state-filter-caret! state caret)
  event-result/consume)

;; Apply a line-edit result, which is (text . caret).
(define (edit-filter! spec state result)
  (set-filter! spec state (car result) (cdr result))
  event-result/consume)

;; The type-to-filter profile (the lookup-picker key map): navigation on
;; arrows/C-p/C-n/Tab, paging on C-u/C-d, list boundaries on Home/End, preview
;; scrolling on S-Up/S-Down and PageUp/PageDown, and the filter line itself
;; edited under Helix's own prompt keys (book/src/keymap.md), less the ones a
;; picker spends on its list. C-u and C-d page here as they do in Helix's
;; picker, so the prompt's kill-to-start is unreachable and forward deletion
;; lives on Delete alone.
;;
;; Order matters twice over. The key-code predicates ignore modifiers, so the
;; Ctrl and Alt forms of Left, Right, Backspace and Delete have to be tested
;; before the bare ones or they never fire. And the character fallback comes
;; last, because a modified keypress still carries its character.
(define (handle-filter-keys spec state state-box event)
  (define text (picker-state-filter-text state))
  (define caret (picker-state-filter-caret state))
  (cond
    ;; Word motions and word deletions: the modified forms, first.
    [(or (alt-char? event #\b) (and (key-event-left? event) (ctrl-modifier? event)))
      (move-caret! state (line-move-word text caret 'back))]
    [(or (alt-char? event #\f) (and (key-event-right? event) (ctrl-modifier? event)))
      (move-caret! state (line-move-word text caret 'forward))]
    [(or (ctrl-char? event #\w)
        (and (key-event-backspace? event) (or (alt-modifier? event) (ctrl-modifier? event))))
      (edit-filter! spec state (line-delete-word-back text caret))]
    [(or (alt-char? event #\d)
        (and (key-event-delete? event) (or (alt-modifier? event) (ctrl-modifier? event))))
      (edit-filter! spec state (line-delete-word-forward text caret))]
    ;; Character motions, line boundaries, and the deletions.
    [(or (key-event-left? event) (ctrl-char? event #\b))
      (move-caret! state (line-move-char text caret -1))]
    [(or (key-event-right? event) (ctrl-char? event #\f))
      (move-caret! state (line-move-char text caret 1))]
    [(ctrl-char? event #\a) (move-caret! state (line-boundary text 'start))]
    [(ctrl-char? event #\e) (move-caret! state (line-boundary text 'end))]
    [(ctrl-char? event #\k) (edit-filter! spec state (line-kill-to-end text caret))]
    [(key-event-backspace? event) (edit-filter! spec state (line-delete-back text caret))]
    [(key-event-delete? event) (edit-filter! spec state (line-delete-forward text caret))]
    [(and (key-event-up? event) (shift-modifier? event))
      (scroll-preview! spec state -1)
      event-result/consume]
    [(and (key-event-down? event) (shift-modifier? event))
      (scroll-preview! spec state 1)
      event-result/consume]
    [(or (key-event-up? event)
        (ctrl-char? event #\p)
        (and (key-event-tab? event) (shift-modifier? event)))
      (move-cursor! spec state -1)
      event-result/consume]
    [(or (key-event-down? event)
        (ctrl-char? event #\n)
        (and (key-event-tab? event) (no-modifier? event)))
      (move-cursor! spec state 1)
      event-result/consume]
    [(ctrl-char? event #\u) (page-cursor! spec state -1) event-result/consume]
    [(ctrl-char? event #\d) (page-cursor! spec state 1) event-result/consume]
    [(key-event-page-up? event)
      (scroll-preview! spec state (- PREVIEW-SCROLL-DELTA))
      event-result/consume]
    [(key-event-page-down? event)
      (scroll-preview! spec state PREVIEW-SCROLL-DELTA)
      event-result/consume]
    [(key-event-home? event) (boundary-cursor! spec state 'first) event-result/consume]
    [(key-event-end? event) (boundary-cursor! spec state 'last) event-result/consume]
    [else
      ;; Modified keys still carry a char (that is how ctrl-char? works), so an
      ;; unhandled Ctrl-a or Alt-f would otherwise insert a bare letter into the
      ;; filter. Only unmodified and shifted keypresses are text.
      (let ([ch (key-event-char event)])
        (when (and ch (or (no-modifier? event) (shift-modifier? event)))
          (edit-filter! spec state (line-insert text caret ch))))
      event-result/consume]))

;; The plain profile (server/alias pickers): j/k movement and, under
;; multi-select, Space/Tab toggles. Keys go through char-is?, so a modified
;; keypress (Ctrl-j) no longer moves the cursor the way the older bare
;; key-event-char comparison allowed.
(define (handle-plain-keys spec state state-box event)
  (cond
    [(or (key-event-up? event) (char-is? event #\k))
      (move-cursor! spec state -1)
      event-result/consume]
    [(or (key-event-down? event) (char-is? event #\j))
      (move-cursor! spec state 1)
      event-result/consume]
    [(and (picker-spec-multi-select? spec) (char-is? event #\space))
      (toggle-current! state)
      event-result/consume]
    [(and (picker-spec-multi-select? spec) (key-event-tab? event))
      (toggle-current! state)
      (move-cursor! spec state 1)
      event-result/consume]
    [else event-result/consume]))

(define (toggle-current! state)
  (let ([item (picker-current-item state)])
    (when item
      (set-picker-state-selected! state
        (toggle-value (picker-state-selected state) item)))
    #t))

;;; Lifecycle ;;;

;;@doc
;; Open the picker for `spec`. Echoes the spec's empty-message and does not
;; open when there are no items, unless the spec allows empty pickers (then
;; the message is rendered in the list body). Returns the state box (or #f).
(define (show-picker! spec)
  (if (and (null? (picker-spec-items spec)) (not (picker-spec-allow-empty? spec)))
    (begin
      (set-status! (picker-spec-empty-message spec))
      #f)
    (let* ([state (picker-state spec
                   (picker-spec-items spec)
                   0
                   0
                   0
                   ""
                   0
                   (picker-spec-initial-selection spec)
                   INITIAL-PREVIEW-WIDTH)]
           [state-box (box state)]
           [component (new-component! (picker-spec-name spec)
                       state-box
                       render-picker
                       (component-handlers handle-picker))])
      (push-component! component)
      state-box)))
