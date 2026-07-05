;; Copyright (C) 2026 Tom Waddington
;; SPDX-License-Identifier: MIT

;;; menu.scm - a minimal transient-style popup menu
;;;
;;; The menu (menu.scm) is a key-dispatch popup in the style of Magit
;;; transients: a short list of switches and actions, each bound to one key.
;;; Pressing a switch key toggles a flag and the menu stays open; pressing an
;;; arg key prompts for a value and stays open; pressing an action key closes
;;; the menu and runs the action with the current switch state.
;;;
;;; Entries are pure data built with the constructors from menu-model.scm. To
;;; try it, require this file from a plugin (or init.scm) and run :example-menu.

(require "ui-utils.hx/menu.scm") ; show-menu
(require "ui-utils.hx/menu-model.scm") ; menu-info / menu-switch / menu-arg / menu-action
(require "helix/misc.scm") ; set-status!

(provide example-menu)

;;@doc
;; Open a transient menu with one switch, one argument, and one action.
(define (example-menu)
  (show-menu " Example menu "
    (list
      ;; menu-info: a non-interactive heading or blank line.
      (menu-info "Options")
      ;; menu-switch: key, flag symbol, label, default. Pressing v flips the
      ;; 'verbose flag in the switch-state hash; the row shows [x] / [ ].
      (menu-switch #\v 'verbose "--verbose" #f)
      ;; menu-arg: key, flag, label, default. Pressing n prompts for a value
      ;; stored (as a string) under 'count.
      (menu-arg #\n 'count "-n count" #f)
      (menu-info "")
      (menu-info "Actions")
      ;; menu-action: key, label, thunk. The thunk receives the current
      ;; switch-state hash: flag symbol -> bool (switch) or string (arg). The
      ;; menu closes before the thunk runs.
      (menu-action #\r "run"
        (lambda (switches)
          (set-status!
            (string-append "verbose=" (to-string (hash-ref switches 'verbose))
              "  count="
              (to-string (hash-ref switches 'count)))))))))
