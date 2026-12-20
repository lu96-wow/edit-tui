#lang racket

;;; edit-tui/config/theme/frame.rkt —— 边框颜色（纯）

(require "../../core/face/api.rkt")

(provide frame-theme)

(define frame-theme
  (list
   (list 'window-border  (style (rgb 105 112 128) #f '()))
   ;; 焦点 pane 的边框（projection 用空 core render panel + 更高 weight 叠在边框格上）
   (list 'focused-border (style (rgb 120 180 240) #f '()))
   (list 'float-border   (style (rgb 190 150 240) #f '()))))
