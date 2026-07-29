;; Copyright (C) 2026 Tom Waddington
;; SPDX-License-Identifier: MIT

;;; picker-columns.scm - a columned picker filtered per column
;;;
;;; #:columns lays rows out in columns, each with a label heading it and an
;;; accessor pulling its cell out of the item. #:filter-columns? then gives the
;;; filter bar the query syntax Helix's own pickers use: bare text filters the
;;; primary column, and `%name pattern` filters the column whose label `name`
;;; prefixes. Here `%t fn` narrows to functions, `map %ns core` finds symbols
;;; called map in a namespace matching core.
;;;
;;; To try it, require this file from a plugin (or init.scm) and run
;;; :example-picker-columns.

(require (only-in "ui-utils.hx/picker.scm" make-picker show-picker!))
(require (only-in "ui-utils.hx/picker-model.scm" picker-column))
(require "helix/misc.scm") ; set-status!

(provide example-picker-columns)

;; Items are opaque to the picker: the column accessors are what read them.
(define (entry sym ns type) (hash 'sym sym 'ns ns 'type type))

(define symbols
  (list
    (entry "map" "clojure.core" "function")
    (entry "mapv" "clojure.core" "function")
    (entry "map?" "clojure.core" "function")
    (entry "when-let" "clojure.core" "macro")
    (entry "go" "clojure.core.async" "macro")
    (entry "<!!" "clojure.core.async" "function")
    (entry "join" "clojure.string" "function")
    (entry "*ns*" "clojure.core" "var")))

;; One 'flex column takes the width the fixed ones leave over. The first is the
;; primary column here (#:primary-column defaults to 0), so bare filter text
;; matches symbol names and decides the ordering.
(define columns
  (list
    (picker-column "Symbol" 'flex (lambda (item) (hash-ref item 'sym)))
    (picker-column "Namespace" 24 (lambda (item) (hash-ref item 'ns)))
    (picker-column "Type" 10 (lambda (item) (hash-ref item 'type)))))

;;@doc
;; Open a columned picker whose filter bar understands `%column pattern`.
(define (example-picker-columns)
  (show-picker!
    (make-picker #:name
      "example-picker-columns"
      #:items
      symbols
      #:columns
      columns
      #:filter?
      #t
      #:filter-columns? ; opt in to the %column query syntax
      #t
      #:title
      " Pick a symbol "
      #:instructions
      "type to filter   %ns / %t: filter a column   Enter: pick   Esc: cancel"
      #:on-accept
      (lambda (item) (set-status! (string-append "picked: " (hash-ref item 'sym))))
      #:empty-message
      "No symbols"))
  ;; Return void so the state box is not echoed onto the status line.
  void)
