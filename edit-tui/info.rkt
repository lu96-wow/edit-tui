#lang info

;; `raco setup` creates a console launcher named `edit-tui` that runs
;; `racket -l- edit-tui/edit.rkt`.
(define racket-launcher-names '("edit-tui"))
(define racket-launcher-libraries '("edit.rkt"))
