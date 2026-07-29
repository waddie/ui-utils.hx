;; Copyright (C) 2026 Tom Waddington
;; SPDX-License-Identifier: MIT

;;; picker-model.scm - pure state transitions behind the list picker
;;;
;;; Index movement, filtering, scroll clamping, and the picker spec itself as
;;; data-in data-out definitions, so the picker component stays a thin shell
;;; and this logic is unit-testable headlessly. Filtering over string items
;;; normally uses Helix's `fuzzy-match` builtin, which does not exist under the
;;; bare `steel` CLI, so the fuzzy function is injected (`make-string-filter`);
;;; tests pass a stub. `make-picker` lives here rather than in picker.scm for
;;; the same reason: it stores `filter?`/`filter-fn` as given and picker.scm
;;; resolves the fuzzy default lazily, which keeps spec construction Helix-free
;;; and therefore testable.

(require "strings.scm")
(require "scroll.scm")

(provide PAGE-SIZE
  PREVIEW-SCROLL-DELTA
  FUZZY-PREFILTER-THRESHOLD
  INITIAL-PREVIEW-WIDTH
  picker-move
  picker-page
  picker-boundary
  clamp-scroll
  make-string-filter
  labels->items
  picker-column
  column-label
  column-accessor
  column-widths
  format-column-row
  format-column-header
  fit-spans
  make-picker
  ;; Every generated binding a consumer touches must be listed: providing only
  ;; the struct name does not export the predicate or the accessors across a
  ;; module boundary.
  picker-spec
  picker-spec?
  picker-spec-name
  picker-spec-items
  picker-spec-item-label
  picker-spec-columns
  picker-spec-min-display-width
  picker-spec-column-spacing
  picker-spec-filter?
  picker-spec-filter-fn
  picker-spec-on-filter-change
  picker-spec-preview
  picker-spec-preview-empty
  picker-spec-preview-missing
  picker-spec-preview-scroll-window
  picker-spec-preview-scrollbar?
  picker-spec-multi-select?
  picker-spec-initial-selection
  picker-spec-title
  picker-spec-instructions
  picker-spec-selected-style
  picker-spec-item-style
  picker-spec-on-accept
  picker-spec-accept-actions
  picker-spec-keys
  picker-spec-close-mode
  picker-spec-empty-message
  picker-spec-no-match-message
  picker-spec-allow-empty?
  picker-spec-page-size
  picker-spec-scroll-padding
  picker-spec-overlay-scale)

;; Items to skip on Ctrl-u/Ctrl-d paging.
(define PAGE-SIZE 10)

;; Lines to scroll on PageUp/PageDown in a preview pane.
(define PREVIEW-SCROLL-DELTA 10)

;; Above this many items, fuzzy matching (which runs on the UI thread and is
;; poor on huge sets) is preceded by a cheap case-insensitive substring
;; pre-filter to bound the candidate set.
(define FUZZY-PREFILTER-THRESHOLD 2000)

;; Placeholder preview-pane width, used only until the first render measures
;; the real pane. Preview scrolling re-derives line counts from this width, so
;; it needs some value before a frame has been drawn.
(define INITIAL-PREVIEW-WIDTH 60)

;;@doc
;; Move `current` by `delta` within `count` items, wrapping at both ends.
;; Returns 0 when the list is empty.
(define (picker-move current delta count)
  (if (<= count 0)
    0
    (let ([next (+ current delta)])
      (cond
        [(< next 0) (- count 1)]
        [(>= next count) 0]
        [else next]))))

;;@doc
;; Move `current` by `direction` (+1/-1) pages of `page-size` within `count`
;; items, clamped (no wrap). Returns 0 when the list is empty.
(define (picker-page current direction count page-size)
  (if (<= count 0)
    0
    (max 0 (min (- count 1) (+ current (* direction page-size))))))

;;@doc
;; The index of the `'first` or `'last` entry of `count` items. Returns 0 when
;; the list is empty.
(define (picker-boundary boundary count)
  (cond
    [(<= count 0) 0]
    [(eq? boundary 'first) 0]
    [else (- count 1)]))

;;@doc
;; `current` scroll moved by `delta`, clamped to [0, total - window] (for a
;; preview pane of `window` visible lines over `total` lines).
(define (clamp-scroll current delta total window)
  (let ([max-scroll (max 0 (- total window))])
    (max 0 (min max-scroll (+ current delta)))))

;;@doc
;; A filter function over string items: (lambda (items text) ...) returning
;; the ranked subset matching `text` ("" keeps the full list). `fuzzy` is
;; Helix's `fuzzy-match` (or a stub in tests); above
;; FUZZY-PREFILTER-THRESHOLD items a case-insensitive substring pre-filter
;; bounds the candidate set first.
(define (make-string-filter fuzzy)
  (lambda (items text)
    (if (string=? text "")
      items
      (let ([candidates (if (> (length items) FUZZY-PREFILTER-THRESHOLD)
                         (filter (lambda (s) (string-contains-ci? s text)) items)
                         items)])
        (fuzzy text candidates)))))

;; Remove the first pair in `pairs` whose car is `label`, returning
;; (cons item remaining-pairs), or #f when no pair matches. An item may itself
;; be #f, so absence is signalled by the whole result rather than by the car.
(define (claim-label label pairs)
  (let loop ([ps pairs] [seen '()])
    (cond
      [(null? ps) #f]
      [(equal? (car (car ps)) label)
        (cons (cdr (car ps)) (append (reverse seen) (cdr ps)))]
      [else (loop (cdr ps) (cons (car ps) seen))])))

;;@doc
;; Map a list of `ranked` labels back to items, given `pairs` of (label . item)
;; in item order. Each label claims a distinct pair, so items sharing a label
;; stay individually reachable: a plain assoc would resolve every duplicate to
;; the first item, making the later ones unselectable. Labels with no pair left
;; to claim are dropped.
(define (labels->items ranked pairs)
  (let loop ([ls ranked] [ps pairs] [acc '()])
    (if (null? ls)
      (reverse acc)
      (let ([claimed (claim-label (car ls) ps)])
        (if claimed
          (loop (cdr ls) (cdr claimed) (cons (car claimed) acc))
          (loop (cdr ls) ps acc))))))

;;; Columns ;;;
;;;
;;; A column list describes a picker's row layout: one 'flex column (usually
;;; first) takes the width left over by the fixed ones. Below a minimum total
;;; width the fixed columns collapse to zero and the flex column takes
;;; everything, so narrow terminals still show the primary column.

;;@doc
;; A column spec: `label` heads the column, `width` is an integer or 'flex,
;; `accessor` maps an item to the column's text. Optional trailing 'left
;; truncates cell text from the left (for file paths).
(define (picker-column label width accessor . opt)
  (hash 'label label
    'width
    width
    'accessor
    accessor
    'truncate
    (if (pair? opt) (car opt) 'right)))

(define (column-label col) (hash-ref col 'label))
(define (column-accessor col) (hash-ref col 'accessor))

;;@doc
;; Resolve `cols` to concrete widths within `total-width`. When `total-width`
;; is below `min-display-width`, fixed columns (and the inter-column
;; `spacing` allowance) collapse to 0. The 'flex column gets what is left,
;; floored at 10.
(define (column-widths cols total-width min-display-width spacing)
  (let* ([narrow (< total-width min-display-width)]
         [fixed-sum (foldl
                     (lambda (c acc)
                       (let ([w (hash-ref c 'width)])
                         (if (eq? w 'flex) acc (+ acc (if narrow 0 w)))))
                     0
                     cols)]
         [gap (if narrow 0 spacing)]
         [flex (max 10 (- total-width fixed-sum gap))])
    (map
      (lambda (c)
        (let ([w (hash-ref c 'width)])
          (cond
            [(eq? w 'flex) flex]
            [narrow 0]
            [else w])))
      cols)))

(define (truncate-by mode text width)
  (if (eq? mode 'left)
    (truncate-left text width)
    (truncate-string/dots text width)))

;;@doc
;; One row's text: `prefix` (the cursor cell, e.g. "> "), then each column's
;; cell truncated and padded to its width, joined by single spaces. The first
;; column cedes the prefix width; the last is not padded. The caller truncates
;; the result to the pane width.
(define (format-column-row prefix cols widths item)
  (let ([plen (string-length prefix)])
    (let loop ([cs cols] [ws widths] [first? #t] [cells '()])
      (if (null? cs)
        (string-append prefix (string-join (reverse cells) " "))
        (let* ([col (car cs)]
               [w (if first? (max 0 (- (car ws) plen)) (car ws))]
               [text (truncate-by (hash-ref col 'truncate)
                      ((hash-ref col 'accessor) item)
                      w)]
               [cell (if (null? (cdr cs)) text (pad-right text w))])
          (loop (cdr cs) (cdr ws) #f (cons cell cells)))))))

;;@doc
;; The header row: column labels padded to their widths (the first cedes the
;; prefix width, the last is bare), zero-width columns dropped, joined by
;; single spaces under a two-space prefix.
(define (format-column-header cols widths)
  (let loop ([cs cols] [ws widths] [first? #t] [parts '()])
    (if (null? cs)
      (let ([kept (filter (lambda (p) (not (string=? p ""))) (reverse parts))])
        (string-append "  " (string-join kept " ")))
      (let* ([col (car cs)]
             [w (car ws)]
             [label (hash-ref col 'label)]
             [part (cond
                    ;; Ahead of the first? branch, which pads to w - 2 only
                    ;; when the label already fits and otherwise returns it
                    ;; bare. A collapsed first column would keep its label
                    ;; that way and push the header right of its rows.
                    [(= w 0) ""]
                    [first? (if (> w (string-length label))
                             (pad-right label (max 0 (- w 2)))
                             label)]
                    [(null? (cdr cs)) (if (> w 0) label "")]
                    [else (if (> w 0) (pad-right label w) "")])])
        (loop (cdr cs) (cdr ws) #f (cons part parts))))))

;;; The picker spec ;;;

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
    no-match-message
    allow-empty?
    page-size
    scroll-padding
    overlay-scale)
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
;;   #:preview-scroll-window  clamp preview scrolling to this window (#f: unbounded)
;;   #:preview-scrollbar?     draw a scrollbar when lines overflow (#f)
;;   #:multi-select?   Space/Tab checkbox selection; accept passes item list
;;   #:initial-selection      pre-selected items (multi-select)
;;   #:title / #:instructions  header lines above the list
;;   #:selected-style  'blue or 'theme (ui.menu.selected) for the cursor row
;;   #:item-style      item -> style or #f (non-cursor rows, e.g. warnings)
;;   #:on-accept       payload -> any; item, or item list when multi-select
;;   #:accept-actions  list of (cons event-pred (item -> any)) checked before
;;                     the shell's own keys, Escape and Enter included
;;   #:keys            (state-box event) -> event-result or #f (checked first)
;;   #:close-mode      'return-close or 'pop
;;   #:empty-message   echoed when opened with no items, or rendered in the
;;                     body under #:allow-empty?
;;   #:no-match-message  rendered in the body when a filter matches nothing.
;;                     Separate from empty-message because the two states read
;;                     alike but are not: one says the list is empty, the
;;                     other that the filter emptied it ("No matches")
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
         #:no-match-message
         [no-match-message "No matches"]
         #:allow-empty?
         [allow-empty? #f]
         #:page-size
         [page-size PAGE-SIZE]
         #:scroll-padding
         [scroll-padding SCROLL-PADDING]
         #:overlay-scale
         [overlay-scale (lambda () 90)])
  ;; filter-fn is stored as given: picker.scm resolves the fuzzy default at
  ;; use, so nothing here touches a Helix builtin.
  (picker-spec name items item-label columns min-display-width column-spacing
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
    no-match-message
    allow-empty?
    page-size
    scroll-padding
    overlay-scale))

;;; Preview spans ;;;
;;;
;;; A preview line can be a list of (text . style) spans drawn left to right
;;; rather than one styled string. Clipping them to the pane width is pure
;;; string work, so it lives here and is unit-tested; the drawing itself is in
;;; picker.scm.

;;@doc
;; Clip `spans`, a list of (text . style) pairs read left to right, to `width`
;; columns. Spans that fit are kept whole, the span straddling the edge is cut,
;; and everything past it is dropped. The cut is hard, with no ellipsis: unlike
;; a single-styled line, the boundary here falls inside one span's styling, so
;; appended dots would take on that span's colour and read as content. Styles
;; are opaque and only carried through. Width <= 0 yields '().
(define (fit-spans spans width)
  (let loop ([ss spans]
             [remaining width]
             [acc '()])
    (if (or (null? ss) (<= remaining 0))
      (reverse acc)
      (let* ([span (car ss)]
             [text (car span)]
             [len (string-length text)])
        (if (<= len remaining)
          (loop (cdr ss) (- remaining len) (cons span acc))
          (reverse (cons (cons (substring text 0 remaining) (cdr span)) acc)))))))
