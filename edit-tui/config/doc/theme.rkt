#lang racket

;;; edit-tui/config/doc/theme.rkt —— docs 面板颜色（纯）

(require "../../core/face/api.rkt")

(provide docs-theme)

(define docs-theme
  (list
   (list 'docs-title (style (rgb 120 210 130) #f '(bold)))
   (list 'docs-dim (style (rgb 140 150 165) #f '()))
   (list 'docs-body (style (rgb 200 200 200) #f '()))))
