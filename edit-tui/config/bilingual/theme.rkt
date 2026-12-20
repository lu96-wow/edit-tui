#lang racket

;;; edit-tui/config/bilingual/theme.rkt —— 双语 mirror 颜色（纯）

(require "../../core/face/api.rkt")

(provide bilingual-theme)

(define bilingual-theme
  (list
   (list 'bilingual-keyword (style (rgb 120 180 240) #f '()))
   (list 'bilingual-control (style (rgb 230 150 180) #f '()))
   (list 'bilingual-module (style (rgb 120 200 200) #f '()))
   (list 'bilingual-function (style (rgb 190 220 140) #f '()))
   (list 'bilingual-binding (style (rgb 235 190 110) #f '()))))
