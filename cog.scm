;; Copyright (C) 2026 Tom Waddington
;; SPDX-License-Identifier: MIT

;;; cog.scm - Forge package manifest for ui-utils.hx
;;;
;;; A shared UI library for Steel plugins on Helix. Not a plugin itself:
;;; nothing to require from init.scm. Plugins depend on it in their own
;;; cog.scm:
;;;
;;;   (define dependencies
;;;     '((#:name "ui-utils.hx"
;;;        #:git-url "https://github.com/waddie/ui-utils.hx")))
;;;
;;; and require modules as e.g. (require "ui-utils.hx/strings.scm").
;;; Forge copies this directory to ~/.steel/cogs/ui-utils.hx/; install.sh
;;; does the same by hand.

(define package-name 'ui-utils.hx)
(define version "0.5.0")
(define dependencies '())
