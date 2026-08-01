;; Copyright (C) 2026 Tom Waddington
;; SPDX-License-Identifier: MIT

;;; keys.scm - key-event predicates shared by overlay components
;;;
;;; Thin helpers layered over the helix/components key primitives so every
;;; component tests keypresses the same way. `key-event-modifier` returns the
;;; modifier bitset as an integer (0 when no modifier is held), not #f, and 0
;;; is truthy in Scheme, so a plain keypress must be tested with `no-modifier?`
;;; rather than `not`. Requires helix/components; only loads inside Helix.

(require-builtin helix/components)

(provide no-modifier?
  char-is?
  ctrl-char?
  alt-char?
  ctrl-modifier?
  shift-modifier?
  alt-modifier?)

;;@doc
;; #t when no modifier key is held.
(define (no-modifier? event)
  (let ([m (key-event-modifier event)])
    (or (not m) (equal? m 0))))

;;@doc
;;  #t when `event` is the character `ch` with no modifier beyond shift.
;; Uppercase letters arrive with the shift modifier set, and the char already
;; encodes the case, so shift must be accepted or uppercase keys never match.
(define (char-is? event ch)
  (and (let ([m (key-event-modifier event)])
        (or (not m) (equal? m 0) (equal? m key-modifier-shift)))
    (equal? (key-event-char event) ch)))

;;@doc
;; #t when `event` is Ctrl + `ch`.
(define (ctrl-char? event ch)
  (and (equal? (key-event-modifier event) key-modifier-ctrl)
    (equal? (key-event-char event) ch)))

;;@doc
;; #t when `event` is Alt + `ch`.
(define (alt-char? event ch)
  (and (equal? (key-event-modifier event) key-modifier-alt)
    (equal? (key-event-char event) ch)))

;;@doc
;; #t when the ctrl modifier (alone) is held.
;;
;; `ctrl-char?` cannot answer for Ctrl-Left and its like: those carry a key
;; code rather than a character, so the modifier has to be asked about on its
;; own.
(define (ctrl-modifier? event)
  (equal? (key-event-modifier event) key-modifier-ctrl))

;;@doc
;; #t when the shift modifier (alone) is held.
(define (shift-modifier? event)
  (equal? (key-event-modifier event) key-modifier-shift))

;;@doc
;; #t when the alt modifier (alone) is held.
(define (alt-modifier? event)
  (equal? (key-event-modifier event) key-modifier-alt))
