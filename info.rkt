#lang infoq

;; edit-tui Racket package (multi-collection)
;;
;; Top-level collections:
;;   core/      — pure text/view/render core used by edit-tui
;;   edit-tui/  — terminal editor implementation + `edit-tui` launcher

(define collection 'multi)

(define deps '("base"
               "racket-tui"
               "html-parsing"
               "racket-index"
               "scribble-lib"))

(define build-deps '("rackunit-lib"))

(define pkg-desc "A terminal editor written in Racket")
(define pkg-authors '("lu96"))
(define version "1.0.1")
