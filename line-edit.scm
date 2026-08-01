;; Copyright (C) 2026 Tom Waddington
;; SPDX-License-Identifier: MIT

;;; line-edit.scm - caret arithmetic for a one-line text input
;;;
;;; Pure: a line is a string and a caret, with no notion of a component, a key
;;; or a buffer. The picker owns the state and the key map; this owns what a
;;; motion or an edit means, which is the half worth testing headlessly.
;;;
;;; The caret is a character index in [0, length]: the gap before the character
;;; at that index, and `length` for the gap after the last. Motions return a
;;; caret, edits return a (text . caret) pair. The split is deliberate rather
;;; than cosmetic: the picker re-runs its filter and resets its list cursor on
;;; an edit, and must do neither on a motion.
;;;
;;; The semantics are Helix's own prompt (helix-term/src/ui/prompt.rs,
;;; eval_movement), down to its word separator: whitespace or `/`, which reads
;;; oddly until you remember how many prompts hold a path.

(provide line-move-char
  line-move-word
  line-boundary
  line-insert
  line-delete-back
  line-delete-forward
  line-delete-word-back
  line-delete-word-forward
  line-kill-to-end
  line-window)

(define (clamp-caret text caret) (max 0 (min caret (string-length text))))

(define (word-sep? ch) (or (char-whitespace? ch) (equal? ch #\/)))

;; The character after the nearest separator at or before `caret` - 2, or the
;; start of the line. Starting two back rather than one is what makes a caret
;; already sitting at the start of a word move to the word before it instead of
;; standing still.
(define (word-start text caret)
  (let loop ([i (- caret 2)])
    (cond
      [(< i 0) 0]
      [(word-sep? (string-ref text i)) (+ i 1)]
      [else (loop (- i 1))])))

;; Past the current word, then past the separators after it: the start of the
;; next word, or the end of the line.
(define (word-end text caret)
  (let* ([len (string-length text)]
         [skip (lambda (i sep?)
                (let loop ([i i])
                  (if (and (< i len) (equal? sep? (word-sep? (string-ref text i))))
                    (loop (+ i 1))
                    i)))])
    (skip (skip caret #false) #true)))

(define (delete-range text from to)
  (cons (string-append (substring text 0 from) (substring text to (string-length text))) from))

;;@doc
;; `caret` moved `delta` characters, clamped to the line.
(define (line-move-char text caret delta)
  (clamp-caret text (+ (clamp-caret text caret) delta)))

;;@doc
;; `caret` moved one word 'back or 'forward.
;;
;; Helix reads a caret at the end of the line as if it were one character
;; earlier, which makes a backward word motion skip a one-character last word.
;; The rule here is the same at every other position and does not do that.
(define (line-move-word text caret where)
  (let ([c (clamp-caret text caret)])
    (if (eq? where 'back) (word-start text c) (word-end text c))))

;;@doc
;; The caret at the 'start or 'end of the line.
(define (line-boundary text where) (if (eq? where 'start) 0 (string-length text)))

;;@doc
;; `ch` inserted at the caret, as (text . caret).
(define (line-insert text caret ch)
  (let ([c (clamp-caret text caret)])
    (cons (string-append (substring text 0 c) (string ch) (substring text c (string-length text)))
      (+ c 1))))

;;@doc
;; The character before the caret removed, as (text . caret).
(define (line-delete-back text caret)
  (let ([c (clamp-caret text caret)])
    (if (= c 0) (cons text 0) (delete-range text (- c 1) c))))

;;@doc
;; The character at the caret removed, as (text . caret).
(define (line-delete-forward text caret)
  (let ([c (clamp-caret text caret)])
    (if (>= c (string-length text)) (cons text c) (delete-range text c (+ c 1)))))

;;@doc
;; Everything from the previous word start up to the caret removed, as
;; (text . caret).
(define (line-delete-word-back text caret)
  (let ([c (clamp-caret text caret)]) (delete-range text (word-start text c) c)))

;;@doc
;; Everything from the caret up to the next word start removed, as
;; (text . caret).
(define (line-delete-word-forward text caret)
  (let ([c (clamp-caret text caret)]) (delete-range text c (word-end text c))))

;;@doc
;; Everything from the caret to the end of the line removed, as (text . caret).
(define (line-kill-to-end text caret)
  (let ([c (clamp-caret text caret)]) (cons (substring text 0 c) c)))

;;@doc
;; The `width` characters of `text` to show, and the column the caret sits at
;; within them, as (visible-text . column).
;;
;; The offset is derived from the caret rather than remembered, so a redraw is
;; still a pure function of the state: nothing scrolls until the caret would
;; leave the field, and then it sits at the last column. One column past the
;; last character is a legal answer - that is where the cursor block goes when
;; the caret is at the end of the line.
(define (line-window text caret width)
  (if (<= width 0)
    (cons "" 0)
    (let* ([len (string-length text)]
           [c (clamp-caret text caret)]
           [offset (max 0 (- (+ c 1) width))])
      (cons (substring text offset (min len (+ offset width))) (- c offset)))))
