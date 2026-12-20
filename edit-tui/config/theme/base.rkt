#lang racket

;;; edit-tui/config/theme/base.rkt —— 基础文本 / 属性（纯）

(require "../../core/face/api.rkt")

(provide base-theme)

(define base-theme
  (list
   (list 'fg-default  (style #f #f '()))
   (list 'bg-default  (style #f #f '()))
   (list 'fg-dim      (style (rgb 120 120 130) #f '()))
   (list 'line-number (style (rgb 120 120 130) #f '()))
   (list 'bold        (style #f #f '(bold)))
   (list 'dim         (style #f #f '(dim)))
   (list 'italic      (style #f #f '(italic)))
   (list 'underline   (style #f #f '(underline)))
   (list 'blink       (style #f #f '(blink)))))
