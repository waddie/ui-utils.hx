;; Copyright (C) 2026 Tom Waddington
;; SPDX-License-Identifier: MIT

;;; picker.scm - a minimal filterable list picker
;;;
;;; The picker (picker.scm) is a filterable list overlay: type to fuzzy-filter,
;;; move with j/k or the arrows, press Enter to accept. The same component also
;;; does columned rows, a preview pane, and multi-select checkboxes; this
;;; example is the smallest case - a single-select filtered list of strings.
;;;
;;; To try it, require this file from a plugin (or init.scm) and run
;;; :example-picker.

(require (only-in "ui-utils.hx/picker.scm" make-picker show-picker!))
(require "helix/misc.scm") ; set-status!

(provide example-picker)

;; The items an opaque list; here, plain strings. #:item-label maps an item to
;; its row text (and the default fuzzy filter's match text). With string items
;; that is just the identity, but items are usually structs or hashes.
(define fruits
  (list "apple" "apricot" "banana" "blackberry" "blueberry"
    "cherry"
    "date"
    "elderberry"
    "fig"
    "grape"))

;;@doc
;; Open a filterable picker over a fixed list of fruit names.
(define (example-picker)
  ;; show-picker! echoes the empty-message and does not open when items is
  ;; empty. It returns a state box, which a typed command should discard so it
  ;; is not echoed onto Helix's status line (hence the trailing (if #f #f)).
  (show-picker!
    (make-picker
      #:name ; component name
      "example-picker"
      #:items
      fruits
      #:item-label ; item -> row text
      (lambda (s) s)
      #:filter? ; show the type-to-filter bar
      #t
      #:title
      " Pick a fruit "
      #:instructions
      "type to filter   Enter: pick   Esc: cancel"
      ;; #:on-accept receives the chosen item (or, with #:multi-select? #t, the
      ;; list of chosen items).
      #:on-accept
      (lambda (item) (set-status! (string-append "picked: " item)))
      #:empty-message
      "No fruit to pick"))
  ;; Return void so the state box is not echoed.
  (if #f #f))
