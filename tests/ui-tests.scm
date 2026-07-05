;; Copyright (C) 2026 Tom Waddington
;; SPDX-License-Identifier: MIT

;;; ui-tests.scm - unit tests for ui-utils.hx's pure modules
;;;
;;; The string, scroll, navigation, selection, menu-model, and picker-model
;;; functions are pure: data in, data out. They are fed canned input, so no
;;; Helix runtime is needed. `keys.scm`, `geometry.scm`, and the drawing and
;;; component modules require helix/components (which the bare `steel` CLI
;;; cannot load) and are verified live inside Helix instead. Run via the
;;; wrapper, which feeds this file on stdin so relative requires resolve from
;;; the repo root:
;;;
;;;   tests/run.sh          (equivalently: steel < tests/ui-tests.scm)

(require "strings.scm")
(require "scroll.scm")
(require "nav.scm")
(require "selection.scm")
(require "menu-model.scm")
(require "picker-model.scm")

(define failures (box 0))
(define checks (box 0))

(define (check label actual expected)
  (set-box! checks (+ (unbox checks) 1))
  (if (equal? actual expected)
    (displayln (string-append "  ok   " label))
    (begin
      (set-box! failures (+ (unbox failures) 1))
      (displayln (string-append "  FAIL " label))
      (displayln (string-append "         expected: " (to-string expected)))
      (displayln (string-append "         actual:   " (to-string actual))))))

;;; strings ;;;

(displayln "strings:")
(check "split-lines trailing newline" (split-lines "a\nb\n") '("a" "b"))
(check "split-lines no trailing" (split-lines "a\nb") '("a" "b"))
(check "split-lines empty" (split-lines "") '())
(check "non-empty-lines drops blanks" (non-empty-lines "a\n \nb\n") '("a" "b"))
(check "string-blank? spaces" (string-blank? "  ") #t)
(check "string-blank? text" (string-blank? " x ") #f)
(check "blank? #f" (blank? #f) #t)
(check "blank? text" (blank? "x") #f)
(check "trim-start" (trim-start "  hi ") "hi ")
(check "trim-end" (trim-end " hi  ") " hi")
(check "string-trim" (string-trim "  hi  ") "hi")
(check "pad-right" (pad-right "ab" 4) "ab  ")
(check "pad-right at width" (pad-right "abcd" 4) "abcd")
(check "truncate-string" (truncate-string "abcdef" 4) "abc…")
(check "truncate-string fits" (truncate-string "abc" 4) "abc")
(check "truncate-string width 1" (truncate-string "abc" 1) "…")
(check "truncate-string width 0" (truncate-string "abc" 0) "")
(check "truncate-string/dots" (truncate-string/dots "abcdefgh" 6) "abc...")
(check "truncate-string/dots fits" (truncate-string/dots "abc" 6) "abc")
(check "truncate-string/dots narrow" (truncate-string/dots "abcdef" 2) "ab")
(check "truncate-left keeps tail" (truncate-left "path/to/file.scm" 11) "...file.scm")
(check "truncate-left fits" (truncate-left "a.scm" 11) "a.scm")
(check "truncate-left narrow" (truncate-left "abcdef" 2) "ef")
(check "string-prefix? yes" (string-prefix? "ab" "abc") #t)
(check "string-prefix? no" (string-prefix? "bc" "abc") #f)
(check "string-suffix? yes" (string-suffix? "bc" "abc") #t)
(check "string-suffix? no" (string-suffix? "ab" "abc") #f)
(check "string-take" (string-take "abc" 2) "ab")
(check "string-take clamps" (string-take "abc" 9) "abc")
(check "string-drop" (string-drop "abc" 1) "bc")
(check "string-drop clamps" (string-drop "abc" 9) "")
(check "string-contains-ci? match" (string-contains-ci? "Hello World" "WORLD") #t)
(check "string-contains-ci? miss" (string-contains-ci? "foo" "bar") #f)
(check "string-contains-ci? empty needle" (string-contains-ci? "foo" "") #t)
(check "filter-map" (filter-map (lambda (x) (if (odd? x) (* x 10) #f)) '(1 2 3)) '(10 30))
(check "count-label singular" (count-label 1) "1 item")
(check "count-label plural" (count-label 3) "3 items")
(check "confirmed? y" (confirmed? "y") #t)
(check "confirmed? yes" (confirmed? " yes ") #t)
(check "confirmed? n" (confirmed? "n") #f)
(check "confirmed? #f" (confirmed? #f) #f)
(check "word-wrap-line short" (word-wrap-line "ab cd" 10) '("ab cd"))
(check "word-wrap-line wraps" (word-wrap-line "aa bb cc" 5) '("aa bb" "cc"))
(check "word-wrap-line overlong word" (word-wrap-line "abcdefgh xy" 6) '("abc..." "xy"))
(check "word-wrap reflows paragraph" (word-wrap "aa bb\ncc" 5) '("aa bb" "cc"))
(check "word-wrap preserves paragraph break"
  (word-wrap "aa\n\nbb" 10)
  '("aa" "" "bb"))

;;; scroll ;;;

(displayln "scroll:")
(check "clamp-top: cursor in view" (clamp-top 0 3 10 20) 0)
(check "clamp-top: cursor below view" (clamp-top 0 15 10 20) 6)
(check "clamp-top: cursor above top" (clamp-top 5 2 10 20) 2)
(check "clamp-top: never past end" (clamp-top 100 19 10 20) 10)
(check "clamp-top: total under height" (clamp-top 0 0 10 3) 0)
(check "offset-with-padding keeps padding" (scroll-offset-with-padding 10) 5)
(check "offset-with-padding at top" (scroll-offset-with-padding 2) 0)
(check "offset-with-padding custom" (scroll-offset-with-padding 10 3) 7)

;;; nav / search ;;;

(displayln "nav / search:")
(define (nav-row type text selectable)
  (hash 'type type 'text text 'selectable selectable))
(define (nav-section? r) (eq? (hash-ref r 'type) 'section))
(define (nav-selectable? r) (hash-ref r 'selectable))
(define (nav-text r) (hash-ref r 'text))
(define NAV-ROWS
  (list
    (nav-row 'header "Head:" #f) ; 0
    (nav-row 'blank "" #f) ; 1
    (nav-row 'section "Untracked" #t) ; 2
    (nav-row 'file "  a.txt" #t) ; 3
    (nav-row 'section "Staged" #t) ; 4
    (nav-row 'file "  b.txt" #t) ; 5
    (nav-row 'commit "  c1 subject" #t))) ; 6
(check "section indices" (section-row-indices NAV-ROWS nav-section?) '(2 4))
(check "next section from top" (next-section-index NAV-ROWS 0 nav-section?) 2)
(check "next section from file" (next-section-index NAV-ROWS 3 nav-section?) 4)
(check "next section at last clamps" (next-section-index NAV-ROWS 6 nav-section?) 6)
(check "prev section from end" (prev-section-index NAV-ROWS 6 nav-section?) 4)
(check "prev section from file" (prev-section-index NAV-ROWS 3 nav-section?) 2)
(check "prev section at first clamps" (prev-section-index NAV-ROWS 2 nav-section?) 2)
(check "parent from file" (parent-section-index NAV-ROWS 5 nav-section?) 4)
(check "parent from section is self" (parent-section-index NAV-ROWS 4 nav-section?) 4)
(check "parent before first section clamps" (parent-section-index NAV-ROWS 1 nav-section?) 1)
(check "search by substring" (search-matches NAV-ROWS "txt" nav-text) '(3 5))
(check "search case-insensitive" (search-matches NAV-ROWS "TXT" nav-text) '(3 5))
(check "search header text" (search-matches NAV-ROWS "staged" nav-text) '(4))
(check "search blank query" (search-matches NAV-ROWS "" nav-text) '())
(check "search no match" (search-matches NAV-ROWS "zzz" nav-text) '())
(check "nearest: selectable row is itself" (nearest-selectable-index NAV-ROWS 3 1 nav-selectable?) 3)
(check "nearest: scans forward" (nearest-selectable-index NAV-ROWS 0 1 nav-selectable?) 2)
(check "nearest: falls back opposite" (nearest-selectable-index NAV-ROWS 1 -1 nav-selectable?) 2)
(check "nearest: clamps past end" (nearest-selectable-index NAV-ROWS 99 1 nav-selectable?) 6)
(check "nearest: none selectable"
  (nearest-selectable-index (list (nav-row 'blank "" #f)) 0 1 nav-selectable?)
  #f)

;;; selection ;;;

(displayln "selection:")
(check "toggle-index adds" (toggle-index '() 3) '(3))
(check "toggle-index removes" (toggle-index '(3 1) 3) '(1))
(check "toggle-value adds" (toggle-value '("a") "b") '("b" "a"))
(check "toggle-value removes" (toggle-value '("b" "a") "b") '("a"))
(check "action-indices marked set" (action-indices '(2 5) 0) '(2 5))
(check "action-indices cursor fallback" (action-indices '() 4) '(4))

;;; menu model ;;;

(displayln "menu model:")
(define MENU-ENTRIES
  (list
    (menu-info "Rebase")
    (menu-switch #\a 'autosquash "--autosquash" #f)
    (menu-arg #\n 'count "-n count" "10")
    (menu-action #\o "onto a ref" (lambda (switches) 'ran))))
(define MENU-SW0 (initial-switches MENU-ENTRIES))
(check "initial switches from defaults" (hash-ref MENU-SW0 'autosquash) #f)
(check "initial-switches seeds arg default" (hash-ref MENU-SW0 'count) "10")
(define MENU-SW (hash-insert MENU-SW0 'autosquash #t))
(define MENU-ROWS (menu-rows MENU-ENTRIES MENU-SW))
(check "menu row count" (length MENU-ROWS) 4)
(check "info row tag" (hash-ref (list-ref MENU-ROWS 0) 'tag) 'info)
(check "switch on shows [x]"
  (hash-ref (list-ref MENU-ROWS 1) 'text)
  "  a  [x] --autosquash")
(check "switch on row tag" (hash-ref (list-ref MENU-ROWS 1) 'tag) 'section)
(check "switch off shows [ ]"
  (hash-ref (list-ref (menu-rows MENU-ENTRIES MENU-SW0) 1) 'text)
  "  a  [ ] --autosquash")
(check "arg row shows value" (hash-ref (list-ref MENU-ROWS 2) 'text) "  n  -n count: 10")
(check "arg row set tag" (hash-ref (list-ref MENU-ROWS 2) 'tag) 'section)
(check "action row text" (hash-ref (list-ref MENU-ROWS 3) 'text) "  o  onto a ref")
(check "entry key of info is #f" (menu-entry-key (car MENU-ENTRIES)) #f)
(check "entry key of switch" (menu-entry-key (list-ref MENU-ENTRIES 1)) #\a)
(define MENU-UNSET (list (menu-arg #\n 'count "-n count" #f)))
(define MENU-UNSET-ROWS (menu-rows MENU-UNSET (initial-switches MENU-UNSET)))
(check "arg row unset text"
  (hash-ref (list-ref MENU-UNSET-ROWS 0) 'text)
  "  n  -n count: (unset)")
(check "arg row unset tag" (hash-ref (list-ref MENU-UNSET-ROWS 0) 'tag) 'file)

;;; picker model ;;;

(displayln "picker model:")
(check "move down" (picker-move 0 1 3) 1)
(check "move wraps at end" (picker-move 2 1 3) 0)
(check "move wraps at start" (picker-move 0 -1 3) 2)
(check "move empty list" (picker-move 0 1 0) 0)
(check "page down clamps" (picker-page 0 1 15 10) 10)
(check "page down at end" (picker-page 12 1 15 10) 14)
(check "page up clamps" (picker-page 3 -1 15 10) 0)
(check "page empty list" (picker-page 0 1 0 10) 0)
(check "boundary first" (picker-boundary 'first 5) 0)
(check "boundary last" (picker-boundary 'last 5) 4)
(check "boundary empty" (picker-boundary 'last 0) 0)
(check "clamp-scroll within" (clamp-scroll 0 10 40 20) 10)
(check "clamp-scroll at max" (clamp-scroll 15 10 40 20) 20)
(check "clamp-scroll at min" (clamp-scroll 5 -10 40 20) 0)
(check "clamp-scroll fits window" (clamp-scroll 0 10 5 20) 0)

;; The string filter takes an injected fuzzy fn (Helix's fuzzy-match builtin
;; does not exist headlessly); the stub is a plain substring filter.
(define stub-fuzzy
  (lambda (text candidates)
    (filter (lambda (s) (string-contains-ci? s text)) candidates)))
(define flt (make-string-filter stub-fuzzy))
(check "filter empty text keeps all" (flt '("ab" "cd") "") '("ab" "cd"))
(check "filter narrows" (flt '("abc" "xyz") "ab") '("abc"))

;;; picker columns ;;;
;;;
;;; Modelled on the nrepl.hx lookup picker: a flex Symbol column, fixed
;;; Namespace (20) and Type (10) columns, min display width 30, spacing 2.

(displayln "picker columns:")
(define COLS
  (list
    (picker-column "Symbol" 'flex (lambda (item) (hash-ref item 'sym)))
    (picker-column "Namespace" 20 (lambda (item) (hash-ref item 'ns)))
    (picker-column "Type" 10 (lambda (item) (hash-ref item 'type)))))
(check "widths: flex takes remainder" (column-widths COLS 80 30 2) '(48 20 10))
(check "widths: flex floors at 10" (column-widths COLS 32 30 2) '(10 20 10))
(check "widths: narrow collapses fixed" (column-widths COLS 25 30 2) '(25 0 0))
(define ITEM (hash 'sym "map-indexed" 'ns "clojure.core" 'type "function"))
(check "row: columns padded and joined"
  (format-column-row "> " COLS '(20 20 10) ITEM)
  "> map-indexed        clojure.core         function")
(check "row: cell truncates"
  (format-column-row "  " COLS '(8 20 10) ITEM)
  "  map... clojure.core         function")
(check "header: padded labels"
  (format-column-header COLS '(20 20 10))
  "  Symbol             Namespace            Type")
(check "header: drops collapsed columns"
  (format-column-header COLS '(25 0 0))
  "  Symbol                 ")

;; Two-column file-picker shape: flex path column truncating from the left.
(define FCOLS
  (list
    (picker-column "Project File" 'flex (lambda (item) item) 'left)
    (picker-column "Type" 16 (lambda (item) "Clojure CLI"))))
(check "row: left truncation keeps path tail"
  (format-column-row "> " FCOLS '(14 16) "sub/dir/deps.edn")
  "> .../deps.edn Clojure CLI")

;;; summary ;;;

(displayln "")
(displayln
  (string-append (to-string (unbox checks))
    " checks, "
    (to-string (unbox failures))
    " failures"))
(when (> (unbox failures) 0)
  (error "test failures"))
