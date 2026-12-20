#lang racket

;;; edit-tui/config/completion/theme.rkt —— 补全弹窗颜色（纯）

(require "../../core/face/api.rkt")

(provide completion-theme)

(define completion-theme
  (list
   (list 'completion (style (rgb 200 200 200) #f '()))
   (list 'completion-item (style (rgb 200 200 200) #f '()))
   (list 'completion-selected (style (rgb 10 10 10) (rgb 120 180 240) '(bold)))))
