;; Copyright (C) 2026 Tom Waddington
;; SPDX-License-Identifier: MIT

;;; draw.scm - buffer drawing helpers
;;;
;;; Pure presentation: it knows nothing of the caller's model. The caller
;;; hands over a list of "rows" plus cursor and scroll positions, and these
;;; helpers paint them into the component buffer with a border, a title, and a
;;; status line. Styling is injected: every function takes an optional trailing
;;; tag->style (see style.scm), defaulting to `default-tag->style`. Requires
;;; helix/components.
;;;
;;; A row is one of two shapes:
;;;
;;;   (hash 'text "..." 'tag 'file)          one style across the whole line
;;;   (hash 'spans (list span ...))          columns, each styled separately
;;;
;;; where a span is (hash 'text "..." 'tag <tag> 'width N) for a fixed column
;;; or (hash 'text "..." 'tag <tag> 'flex N) for a weighted share of what is
;;; left (see `layout-spans`). Span rows exist for content that needs two
;;; colours on one line, a side-by-side diff being the motivating case; the
;;; column widths are resolved here, where the drawing width is known, so the
;;; caller can build rows without it.

(require-builtin helix/components)
(require "strings.scm")
(require "style.scm")
(require "line-edit.scm")
(require "geometry-model.scm")

(provide bordered-block
  draw-frame
  visible-row-count
  draw-rows
  draw-status-line
  draw-filter-bar
  draw-scroll-indicator)

;;@doc
;; A plain full border block in the theme's colours. `(bordered-block 'quiet)`
;; uses the background colour for the border lines too (the nrepl.hx picker
;; idiom, a near-invisible frame); the default uses the foreground colour.
(define (bordered-block . opt)
  (let ([line-color (if (and (pair? opt) (eq? (car opt) 'quiet))
                     (theme->bg *helix.cx*)
                     (theme->fg *helix.cx*))])
    (make-block (theme->bg *helix.cx*) line-color "all" "plain")))

;;@doc
;; Draw a bordered frame over `rect` with `title` centred on the top border.
;; Returns the inner content area (rect minus the one-cell border).
(define (draw-frame buffer rect title . opt)
  (let ([tag->style (if (pair? opt) (car opt) default-tag->style)])
    (buffer/clear buffer rect)
    (block/render buffer rect (bordered-block))
    (let ([x (area-x rect)]
          [y (area-y rect)]
          [w (area-width rect)])
      (when (> w 4)
        (frame-set-string! buffer (+ x 2) y
          (truncate-string title (- w 4))
          (tag->style 'title #f))))
    (area (+ (area-x rect) 2)
      (+ (area-y rect) 1)
      (max 0 (- (area-width rect) 4))
      (max 0 (- (area-height rect) 2)))))

;;@doc
;; Rows that fit in `area`, reserving the last line for the status line.
(define (visible-row-count area)
  (max 1 (- (area-height area) 1)))

;;@doc
;; Draw the visible slice of `rows` into `area`, starting at scroll `top`,
;; highlighting the `cursor` row. A row carries either 'text and 'tag, or
;; 'spans (see the module header); the two shapes can be mixed in one list.
;;
;; The two optionals are positional and must be passed together: `marked`, a
;; list of marked row indices drawn bold, then `tag->style`. Passing a
;; tag->style alone binds it to `marked` and fails inside `member`; pass '()
;; for marked when there is nothing marked.
(define (draw-rows buffer area rows cursor top . opt)
  (let* ([marked (if (pair? opt) (car opt) '())]
         [tag->style (if (and (pair? opt) (pair? (cdr opt))) (cadr opt) default-tag->style)]
         [x (area-x area)]
         [y (area-y area)]
         [w (area-width area)]
         [height (visible-row-count area)]
         [total (length rows)]
         [end (min total (+ top height))])
    (let loop ([i top])
      (when (< i end)
        (let* ([row (list-ref rows i)]
               [selected? (= i cursor)]
               [marked? (and (not selected?) (member i marked) #t)]
               [screen-y (+ y (- i top))])
          (if (hash-contains? row 'spans)
            (draw-span-row buffer x screen-y w (hash-ref row 'spans) selected? marked? tag->style)
            (frame-set-string! buffer x screen-y
              (pad-right (truncate-string (hash-ref row 'text) w) w)
              (tag->style (hash-ref row 'tag) selected? marked?)))
          (loop (+ i 1)))))))

;; One span row: resolve the column positions for the drawing width, then paint
;; each column separately so it carries its own style. Zero-width columns (the
;; row is narrower than its fixed parts) are skipped.
(define (draw-span-row buffer x y w spans selected? marked? tag->style)
  (let loop ([ss spans] [places (layout-spans spans w)])
    (when (and (pair? ss) (pair? places))
      (let ([span (car ss)]
            [sx (car (car places))]
            [sw (cdr (car places))])
        (when (> sw 0)
          (frame-set-string! buffer (+ x sx) y
            (pad-right (truncate-string (hash-ref span 'text) sw) sw)
            (tag->style (hash-ref span 'tag) selected? marked?)))
        (loop (cdr ss) (cdr places))))))

;;@doc
;; Draw `text` on the bottom line of `area` (the status/echo line), styled by
;; `tag` (through the optional `tag->style`).
(define (draw-status-line buffer area text tag . opt)
  (let ([tag->style (if (pair? opt) (car opt) default-tag->style)]
        [x (area-x area)]
        [y (+ (area-y area) (- (area-height area) 1))]
        [w (area-width area)])
    (when (> w 0)
      (frame-set-string! buffer x y
        (pad-right (truncate-string text w) w)
        (tag->style tag #f)))))

;;@doc
;; Draw a Helix-style filter input line: filter text with a block cursor on the
;; left, "filtered/total" count right-aligned. The optional trailing argument is
;; the caret's character index, defaulting to the end of the text.
;;
;; Past the last character the cursor is a block of its own; over a character it
;; is that cell drawn reversed, so the character under it stays readable. The
;; text scrolls to keep the caret in the field (see `line-window`), which is
;; why nothing here truncates: the window has already done it.
(define (draw-filter-bar buffer x y width filter-text filtered-count total-count . opt)
  (let* ([caret (if (pair? opt) (car opt) (string-length filter-text))]
         [cursor-char "█"]
         [count-text (string-append (number->string filtered-count) "/" (number->string total-count))]
         [count-len (string-length count-text)]
         [text-style (style)]
         ;; One column beyond the text for the cursor at the end of the line.
         [max-filter-width (- width count-len 1)]
         [window (line-window filter-text caret max-filter-width)]
         [visible (car window)]
         [column (cdr window)])
    ;; Clear the line
    (frame-set-string! buffer x y (make-string width #\space) (style))
    (when (> max-filter-width 0)
      ;; Filter text (left side)
      (frame-set-string! buffer x y visible text-style)
      ;; Cursor, over the character at the caret or past the end of the text
      (if (< column (string-length visible))
        (frame-set-string! buffer (+ x column) y
          (substring visible column (+ column 1))
          (style-with-reversed text-style))
        (frame-set-string! buffer (+ x column) y cursor-char text-style)))
    ;; Count (right side)
    (frame-set-string! buffer (+ x (- width count-len)) y count-text text-style)))

;;@doc
;; Draw a vertical scrollbar at column `x`: a full-height track with a thumb
;; sized and positioned for `scroll`/`total`/`visible`. A `total` of 0 draws
;; nothing (there is nothing to scroll, and the thumb maths divides by it).
(define (draw-scroll-indicator buffer x y height scroll total visible)
  (when (> total 0)
    (draw-scroll-indicator* buffer x y height scroll total visible)))

(define (draw-scroll-indicator* buffer x y height scroll total visible)
  (let* ([scrollbar-height (max 1 (quotient (* height visible) total))]
         [scrollbar-pos (quotient (* scroll height) total)]
         [track-style (style-fg (style) Color/Gray)])
    ;; Track
    (let loop ([i 0])
      (when (< i height)
        (frame-set-string! buffer x (+ y i) "│" track-style)
        (loop (+ i 1))))
    ;; Thumb
    (let loop ([i scrollbar-pos])
      (when (< i (min height (+ scrollbar-pos scrollbar-height)))
        (frame-set-string! buffer x (+ y i) "█" (style-fg (style) Color/Blue))
        (loop (+ i 1))))))
