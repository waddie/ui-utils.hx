;; Copyright (C) 2026 Tom Waddington
;; SPDX-License-Identifier: MIT

;;; test-menu-model.scm - unit tests for menu-model.scm
;;;
;;; Run in file mode: steel tests/test-menu-model.scm

(require "steel-test/test.scm")
(require "../menu-model.scm")

(define MENU-ENTRIES
  (list
    (menu-info "Rebase")
    (menu-switch #\a 'autosquash "--autosquash" #f)
    (menu-arg #\n 'count "-n count" "10")
    (menu-action #\o "onto a ref" (lambda (switches) 'ran))))
(define MENU-SW0 (initial-switches MENU-ENTRIES))
(define MENU-SW (hash-insert MENU-SW0 'autosquash #t))
(define MENU-ROWS (menu-rows MENU-ENTRIES MENU-SW))
(define MENU-UNSET (list (menu-arg #\n 'count "-n count" #f)))
(define MENU-UNSET-ROWS (menu-rows MENU-UNSET (initial-switches MENU-UNSET)))

(deftest menu-model
  (testing "initial-switches"
    (is (not (hash-ref MENU-SW0 'autosquash)) "from defaults")
    (is (= "10" (hash-ref MENU-SW0 'count)) "seeds arg default"))
  (testing "menu-rows"
    (is (= 4 (length MENU-ROWS)) "row count")
    (is (= 'info (hash-ref (list-ref MENU-ROWS 0) 'tag)) "info row tag")
    (is (= "  a  [x] --autosquash" (hash-ref (list-ref MENU-ROWS 1) 'text)) "switch on shows [x]")
    (is (= 'section (hash-ref (list-ref MENU-ROWS 1) 'tag)) "switch on row tag")
    (is (= "  a  [ ] --autosquash"
         (hash-ref (list-ref (menu-rows MENU-ENTRIES MENU-SW0) 1) 'text))
      "switch off shows [ ]")
    (is (= "  n  -n count: 10" (hash-ref (list-ref MENU-ROWS 2) 'text)) "arg row shows value")
    (is (= 'section (hash-ref (list-ref MENU-ROWS 2) 'tag)) "arg row set tag")
    (is (= "  o  onto a ref" (hash-ref (list-ref MENU-ROWS 3) 'text)) "action row text"))
  (testing "menu-entry-key"
    (is (not (menu-entry-key (car MENU-ENTRIES))) "entry key of info is #f")
    (is (= #\a (menu-entry-key (list-ref MENU-ENTRIES 1))) "entry key of switch"))
  ;; menu-rows guards every switch-state lookup with hash-contains?, so an
  ;; entry whose flag was never seeded renders as off rather than raising.
  (testing "flag missing from the switch state"
    (is (= "  a  [ ] --autosquash"
         (hash-ref (list-ref (menu-rows MENU-ENTRIES (hash)) 1) 'text))
      "switch with no state reads as off")
    (is (= 'file (hash-ref (list-ref (menu-rows MENU-ENTRIES (hash)) 1) 'tag))
      "switch with no state tags as off")
    (is (= "  n  -n count: (unset)"
         (hash-ref (list-ref (menu-rows MENU-ENTRIES (hash)) 2) 'text))
      "arg with no state reads as unset"))
  (testing "arg unset"
    (is (= "  n  -n count: (unset)" (hash-ref (list-ref MENU-UNSET-ROWS 0) 'text)) "arg row unset text")
    (is (= 'file (hash-ref (list-ref MENU-UNSET-ROWS 0) 'tag)) "arg row unset tag")))

(run-tests!)
