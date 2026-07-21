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
;;; The component knows nothing of what it lists: items are opaque, and the
;;; spec (`make-picker`) supplies accessors and hooks. Preview caching belongs
;;; in the caller's `#:preview` closure (memoize there if fetching is
;;; expensive), which keeps sessions/FFI out of this library.
;;;
;;; Two close conventions exist in the wild and both are preserved
;;; (`#:close-mode`): 'pop pops this component by name before running the
;;; accept callback, which is deterministic when the callback pushes another
;;; component; 'return-close runs the callback and returns
;;; event-result/close, popping whatever is then top of the stack.

(require-builtin helix/components)
(require "helix/misc.scm")
(require "geometry.scm")
(require "scroll.scm")
(require "keys.scm")
(require "strings.scm")
(require "selection.scm")
(require "picker-model.scm")
(require "draw.scm")

(provide make-picker
  show-picker!
  picker-refilter!
  picker-current-item)

(struct picker-spec
  (name items item-label columns min-display-width column-spacing
    filter?
    filter-fn
    on-filter-change
    preview
    preview-empty
    preview-missing
    preview-scroll-window
    preview-scrollbar?
    multi-select?
    initial-selection
    title
    instructions
    selected-style
    item-style
    on-accept
    accept-actions
    keys
    close-mode
    empty-message
    allow-empty?
    page-size
    scroll-padding
    overlay-scale)
  #:transparent)

;; filtered/cursor/scroll/preview-scroll/filter-text/selected mutate in place;
;; preview-width tracks the pane width across renders so preview scrolling can
;; re-derive line counts.
(struct picker-state (spec filtered cursor scroll preview-scroll filter-text selected preview-width)
  #:mutable
  #:transparent)

;;@doc
;; Build a picker spec. Required: `#:name` (component name), `#:items` (an
;; opaque list). Options:
;;   #:item-label      item -> string for simple rows and the default filter
;;   #:columns         list of picker-column for a columned list (#f: simple)
;;   #:min-display-width / #:column-spacing  column collapse threshold / gap
;;   #:filter?         type-to-filter with a filter bar (#f)
;;   #:filter-fn       (items text) -> items; default fuzzy over item-label
;;   #:on-filter-change  (text) -> any; called after the filter text actually
;;                     changes (not on refilter), e.g. to refetch items
;;   #:preview         (item width) -> list of preview lines, or #f=loading;
;;                     enables the two-pane layout. A line is either a
;;                     (text . style) pair, styled as a whole, or a list of
;;                     such pairs drawn left to right as spans (for syntax
;;                     highlighting); '() draws a blank line
;;   #:preview-empty / #:preview-missing   pane text when no item / #f lines
;;   #:preview-scroll-window  clamp preview scroolling to this window (#f: unbounded)
;;   #:preview-scrollbar?     draw a scrollbar when lines overflow (#f)
;;   #:multi-select?   Space/Tab checkbox selection; accept passes item list
;;   #:initial-selection      pre-selected items (multi-select)
;;   #:title / #:instructions  header lines above the list
;;   #:selected-style  'blue or 'theme (ui.menu.selected) for the cursor row
;;   #:item-style      item -> style or #f (non-cursor rows, e.g. warnings)
;;   #:on-accept       payload -> any; item, or item list when multi-select
;;   #:accept-actions  list of (cons event-pred (item -> any)) before Enter
;;   #:keys            (state-box event) -> event-result or #f (checked first)
;;   #:close-mode      'return-close or 'pop
;;   #:empty-message   echoed when opened with no items, or rendered in the
;;                     body under #:allow-empty?
;;   #:allow-empty?    open even with zero items, rendering empty-message in
;;                     the list body (#f)
;;   #:page-size / #:scroll-padding / #:overlay-scale  geometry tuning
(define (make-picker #:name name
         #:items
         items
         #:item-label
         [item-label (lambda (item) (to-string item))]
         #:columns
         [columns #f]
         #:min-display-width
         [min-display-width 30]
         #:column-spacing
         [column-spacing 2]
         #:filter?
         [filter? #f]
         #:filter-fn
         [filter-fn #f]
         #:on-filter-change
         [on-filter-change #f]
         #:preview
         [preview #f]
         #:preview-empty
         [preview-empty "Nothing selected"]
         #:preview-missing
         [preview-missing "Loading..."]
         #:preview-scroll-window
         [preview-scroll-window #f]
         #:preview-scrollbar?
         [preview-scrollbar? #f]
         #:multi-select?
         [multi-select? #f]
         #:initial-selection
         [initial-selection '()]
         #:title
         [title #f]
         #:instructions
         [instructions #f]
         #:selected-style
         [selected-style 'blue]
         #:item-style
         [item-style (lambda (item) #f)]
         #:on-accept
         [on-accept (lambda (payload) #t)]
         #:accept-actions
         [accept-actions '()]
         #:keys
         [keys (lambda (state-box event) #f)]
         #:close-mode
         [close-mode 'return-close]
         #:empty-message
         [empty-message "Nothing to select"]
         #:allow-empty?
         [allow-empty? #f]
         #:page-size
         [page-size PAGE-SIZE]
         #:scroll-padding
         [scroll-padding SCROLL-PADDING]
         #:overlay-scale
         [overlay-scale (lambda () 90)])
  (let ([resolved-filter (if (and filter? (not filter-fn))
                          (label-fuzzy-filter item-label)
                          filter-fn)])
    (picker-spec name items item-label columns min-display-width column-spacing
      filter?
      resolved-filter
      on-filter-change
      preview
      preview-empty
      preview-missing
      preview-scroll-window
      preview-scrollbar?
      multi-select?
      initial-selection
      title
      instructions
      selected-style
      item-style
      on-accept
      accept-actions
      keys
      close-mode
      empty-message
      allow-empty?
      page-size
      scroll-padding
      overlay-scale)))

;; The default filter: fuzzy-match (a Helix builtin) over item labels, mapped
;; back to items. When items are their own labels this reduces to the plain
;; string filter.
(define (label-fuzzy-filter item-label)
  (let ([string-filter (make-string-filter fuzzy-match)])
    (lambda (items text)
      (if (string=? text "")
        items
        (let* ([label->item (map (lambda (item) (cons (item-label item) item)) items)]
               [labels (map car label->item)]
               [ranked (string-filter labels text)])
          ;; ranked is a subset of labels, so assoc always resolves.
          (map (lambda (l) (cdr (assoc l label->item))) ranked))))))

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

(define (set-filter! spec state text)
  (let ([old-text (picker-state-filter-text state)])
    (set-picker-state-filtered! state ((picker-spec-filter-fn spec) (picker-spec-items spec) text))
    (set-picker-state-filter-text! state text)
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
    (if (picker-spec-filter-fn spec)
      (begin (set-filter! spec state (picker-state-filter-text state)) #t)
      #t)))

(define (scroll-preview! spec state delta)
  (let ([item (picker-current-item state)]
        [window (picker-spec-preview-scroll-window spec)]
        [cur (picker-state-preview-scroll state)])
    (if (not window)
      (begin (set-picker-state-preview-scroll! state (max 0 (+ cur delta))) #t)
      (let ([lines (and item
                    ((picker-spec-preview spec) item (picker-state-preview-width state)))])
        (if (list? lines)
          (begin
            (set-picker-state-preview-scroll! state
              (clamp-scroll cur delta (length lines) window))
            #t)
          #t)))))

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
                   (length (picker-spec-items (picker-state-spec state)))))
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

;; The empty-message keys off the *filtered* list (not the spec items), so
;; dynamic pickers whose items live behind #:filter-fn render it too, and a
;; filter with zero matches explains itself instead of showing a blank body.
(define (draw-picker-list buffer x y width height state spec)
  (if (null? (picker-state-filtered state))
    (frame-set-string! buffer x y
      (truncate-string/dots (picker-spec-empty-message spec) width)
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
                 [end (min total (+ scroll (min height total)))])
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

;; The type-to-filter profile (the lookup-picker key map): navigation on
;; arrows/C-p/C-n/Tab, paging on C-u/C-d, boundaries on Home/End, preview
;; scrolling on S-Up/S-Down and PageUp/PageDown, Backspace edits the filter,
;; and any other character lands in it.
(define (handle-filter-keys spec state state-box event)
  (cond
    [(key-event-backspace? event)
      (let ([text (picker-state-filter-text state)])
        (when (> (string-length text) 0)
          (set-filter! spec state (substring text 0 (- (string-length text) 1)))))
      event-result/consume]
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
      (let ([ch (key-event-char event)])
        (when ch
          (set-filter! spec state
            (string-append (picker-state-filter-text state) (string ch)))))
      event-result/consume]))

;; The plain profile (server/alias pickers): j/k tested as bare chars (the
;; historical loose check, which also matches with Ctrl held), Space/Tab
;; multi-select toggles.
(define (handle-plain-keys spec state state-box event)
  (cond
    [(or (key-event-up? event)
        (and (key-event-char event) (equal? (key-event-char event) #\k)))
      (move-cursor! spec state -1)
      event-result/consume]
    [(or (key-event-down? event)
        (and (key-event-char event) (equal? (key-event-char event) #\j)))
      (move-cursor! spec state 1)
      event-result/consume]
    [(and (picker-spec-multi-select? spec)
        (key-event-char event)
        (equal? (key-event-char event) #\space))
      (toggle-current! state)
      event-result/consume]
    [(and (picker-spec-multi-select? spec) (key-event-tab? event))
      (toggle-current! state)
      (move-cursor! spec state 1)
      event-result/consume]
    [else event-result/consume]))

(define (toggle-current! state)
  (let ([item (picker-current-item state)])
    (if item
      (begin
        (set-picker-state-selected! state
          (toggle-value (picker-state-selected state) item))
        #t)
      #t)))

;;; Lifecycle ;;;

(define (picker-handlers)
  (hash "handle_event" handle-picker
    "cursor"
    (lambda (state-box rect) #f)
    "required_size"
    (lambda (state-box size) size)))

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
                   (picker-spec-initial-selection spec)
                   60)]
           [state-box (box state)]
           [component (new-component! (picker-spec-name spec)
                       state-box
                       render-picker
                       (picker-handlers))])
      (push-component! component)
      state-box)))
