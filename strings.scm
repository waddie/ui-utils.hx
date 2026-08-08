;; Copyright (C) 2026 Tom Waddington
;; SPDX-License-Identifier: MIT

;;; strings.scm - pure string helpers
;;;
;;; Splitting, trimming, padding, truncating, wrapping. No process or
;;; component dependencies, so everything here is unit-testable in isolation.
;;;
;;; Two truncation flavours exist because the consuming plugins predate this
;;; library: `truncate-string` appends a one-character ellipsis (juju),
;;; `truncate-string/dots` appends "..." (nrepl.hx). Callers keep their
;;; historical output byte-for-byte.

(provide split-lines
  non-empty-lines
  string-blank?
  blank?
  trim-end
  trim-start
  string-trim
  pad-right
  pad-left
  truncate-string
  truncate-string/dots
  truncate-left
  string-prefix?
  string-prefix-ci?
  string-suffix?
  string-take
  string-drop
  string-contains-ci?
  filter-map
  count-label
  confirmed?
  word-wrap
  word-wrap-line)

;; `split-many` and `string-join` (used throughout this module) are Steel
;; prelude globals, always in scope without a require - the same way
;; `map`/`filter` are.
;;
;; `trim-start` and `trim-end` are also prelude globals, and the definitions
;; below shadow them. The shadowing is deliberate (this module owns its
;; whitespace set) and the behaviour matches, but note that a consumer
;; requiring this module gets these rather than the prelude's.

;;@doc
;; Split a string into a list of lines on newline. A trailing newline does not
;; produce a final empty line. Returns '() for the empty string.
(define (split-lines str)
  (if (= (string-length str) 0)
    '()
    (let ([parts (split-many str "\n")])
      ;; split-many on "a\nb\n" yields ("a" "b" ""); drop a single trailing
      ;; empty produced by the terminating newline.
      (let ([rev (reverse parts)])
        (if (and (not (null? rev)) (string=? (car rev) ""))
          (reverse (cdr rev))
          parts)))))

;;@doc
;; Lines of `str` with blank lines removed.
(define (non-empty-lines str)
  (filter (lambda (l) (not (string-blank? l))) (split-lines str)))

;;@doc
;; #t when the string is empty or only whitespace.
(define (string-blank? str)
  (string=? "" (string-trim str)))

;;@doc
;; #t when `s` is #f, empty, or only whitespace. Like `string-blank?` but
;; tolerates #f, for optional inputs.
(define (blank? s)
  (or (not s) (string=? (string-trim s) "")))

(define (whitespace-char? c)
  (or (char=? c #\space) (char=? c #\tab) (char=? c #\newline) (char=? c #\return)))

;;@doc
;; Remove trailing whitespace.
(define (trim-end str)
  (let loop ([end (string-length str)])
    (if (and (> end 0) (whitespace-char? (string-ref str (- end 1))))
      (loop (- end 1))
      (substring str 0 end))))

;;@doc
;; Remove leading whitespace.
(define (trim-start str)
  (let ([len (string-length str)])
    (let loop ([start 0])
      (if (and (< start len) (whitespace-char? (string-ref str start)))
        (loop (+ start 1))
        (substring str start len)))))

;;@doc
;; Remove leading and trailing whitespace.
(define (string-trim str)
  (trim-end (trim-start str)))

;;@doc
;; Pad `str` on the right with spaces to at least `width` columns. Strings
;; already at or beyond `width` are returned unchanged (not truncated).
(define (pad-right str width)
  (let ([len (string-length str)])
    (if (>= len width)
      str
      (string-append str (make-string (- width len) #\space)))))

;;@doc
;; Pad `str` on the left with spaces to at least `width` columns, right-aligning
;; it. Strings already at or beyond `width` are returned unchanged. The counter-
;; part to `pad-right`, for right-aligned columns such as line numbers.
(define (pad-left str width)
  (let ([len (string-length str)])
    (if (>= len width)
      str
      (string-append (make-string (- width len) #\space) str))))

;;@doc
;; Truncate `str` to at most `width` characters, appending a single-character
;; ellipsis when it overflows. Width <= 0 yields the empty string.
(define (truncate-string str width)
  (cond
    [(<= width 0) ""]
    [(<= (string-length str) width) str]
    [(= width 1) "…"]
    [else (string-append (substring str 0 (- width 1)) "…")]))

;;@doc
;; Truncate `str` to at most `width` characters, appending "..." when it
;; overflows. Degrades to a hard cut when `width` is too small for the
;; ellipsis.
(define (truncate-string/dots str width)
  (cond
    [(<= width 0) ""]
    [(<= (string-length str) width) str]
    [(< width 3) (substring str 0 width)]
    [else (string-append (substring str 0 (- width 3)) "...")]))

;;@doc
;; Truncate `str` from the left to at most `width` characters, keeping the
;; tail and prepending "..." (for file paths, where the filename matters).
;; Degrades to a hard cut when `width` is too small for the ellipsis.
(define (truncate-left str width)
  (cond
    [(<= width 0) ""]
    [(<= (string-length str) width) str]
    [(< width 3) (substring str (- (string-length str) width) (string-length str))]
    [else (string-append "..." (substring str (- (string-length str) (- width 3))))]))

;;@doc
;; #t when `str` starts with `prefix`.
(define (string-prefix? prefix str)
  (let ([pl (string-length prefix)]
        [sl (string-length str)])
    (and (>= sl pl) (string=? (substring str 0 pl) prefix))))

;;@doc
;; #t when `str` starts with `prefix`, ignoring case.
(define (string-prefix-ci? prefix str)
  (let ([pl (string-length prefix)]
        [sl (string-length str)])
    (and (>= sl pl) (string-ci=? (substring str 0 pl) prefix))))

;;@doc
;; #t when `str` ends with `suffix`.
(define (string-suffix? suffix str)
  (let ([fl (string-length suffix)]
        [sl (string-length str)])
    (and (>= sl fl) (string=? (substring str (- sl fl) sl) suffix))))

;;@doc
;; First `n` characters of `str` (clamped).
(define (string-take str n)
  (substring str 0 (min n (string-length str))))

;;@doc
;; `str` with its first `n` characters removed (clamped).
(define (string-drop str n)
  (let ([len (string-length str)])
    (if (>= n len) "" (substring str n len))))

;;@doc
;; Case-insensitive substring search. An empty needle always matches.
(define (string-contains-ci? haystack needle)
  (let ([hay-len (string-length haystack)]
        [needle-len (string-length needle)])
    (if (= needle-len 0)
      #t
      (let loop ([i 0])
        (cond
          [(> (+ i needle-len) hay-len) #f]
          [(string-ci=? (substring haystack i (+ i needle-len)) needle) #t]
          [else (loop (+ i 1))])))))

;;@doc
;; Map `f` over `xs`, dropping results that are #f. (Steel has no built-in.)
(define (filter-map f xs)
  (foldr (lambda (x acc) (let ([v (f x)]) (if v (cons v acc) acc))) '() xs))

;;@doc
;; A count with a pluralised noun: "1 item", "3 items".
(define (count-label n)
  (string-append (number->string n) (if (= n 1) " item" " items")))

;;@doc
;; #t when `input` is an affirmative answer to a y/N prompt ("y", "Y", "yes").
(define (confirmed? input)
  (and input
    (let ([s (string-trim input)])
      (or (string=? s "y") (string=? s "Y") (string=? s "yes")))))

;; Cons each element of `lst` onto `acc`, in order (left-to-right), so a
;; reverse-accumulated `acc` stays in document order after a final `reverse`.
(define (cons-all lst acc)
  (if (null? lst)
    acc
    (cons-all (cdr lst) (cons (car lst) acc))))

;; Join `lines` into one string, each trimmed and space-separated.
(define (join-trimmed lines)
  (string-join (map string-trim lines) " "))

;;@doc
;; Word-wrap `text` to `max-width` with full reflow, preserving blank lines
;; (paragraph breaks on double newlines).
(define (word-wrap text max-width)
  (let ([paragraphs (split-many text "\n\n")])
    ;; `acc` accumulates lines in reverse; a blank separator is inserted
    ;; before every paragraph except the first.
    (let loop ([remaining paragraphs]
               [acc (list)]
               [first? #t])
      (if (null? remaining)
        (reverse acc)
        (let* ([para (car remaining)]
               [rest (cdr remaining)]
               ;; Join all lines in the paragraph into one string, then reflow
               [lines (split-many para "\n")]
               [joined (string-trim (join-trimmed lines))]
               [wrapped (if (string=? joined "")
                         (list "") ; empty paragraph becomes a blank line
                         (word-wrap-line joined max-width))]
               [acc-with-sep (if first? acc (cons "" acc))])
          (loop rest (cons-all wrapped acc-with-sep) #f))))))

;;@doc
;; Word-wrap a single line to `max-width` (greedy fill; an overlong word is
;; truncated with "...").
(define (word-wrap-line line max-width)
  (if (<= (string-length line) max-width)
    (list line)
    (let ([words (split-many line " ")])
      (let loop ([remaining words]
                 [current-line ""]
                 [result (list)])
        (if (null? remaining)
          (if (string=? current-line "")
            (reverse result)
            (reverse (cons current-line result)))
          (let* ([word (car remaining)]
                 [test-line (if (string=? current-line "")
                             word
                             (string-append current-line " " word))])
            (cond
              ;; Word fits on current line
              [(<= (string-length test-line) max-width) (loop (cdr remaining) test-line result)]
              ;; Current line is empty but word is too long - truncate it
              [(string=? current-line "")
                (loop (cdr remaining) "" (cons (truncate-string/dots word max-width) result))]
              ;; Current line has content - start new line with this word
              [else (loop (cdr remaining) word (cons current-line result))])))))))
