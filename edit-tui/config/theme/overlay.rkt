#lang racket

;;; edit-tui/config/theme/overlay.rkt —— cursor / selection overlay（纯）

(require "../../core/face/api.rkt")

(provide overlay-theme)

(define overlay-theme
  (list
   (list 'cursor           (style #f #f '(reverse)))
   (list 'cursor-secondary (style #f #f '(reverse)))
   (list 'selection        (style #f (rgb 60 70 90) '()))))
