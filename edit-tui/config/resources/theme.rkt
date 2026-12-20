#lang racket

;;; edit-tui/config/resources/theme.rkt —— resources 面板颜色（纯）

(require "../../core/face/api.rkt")

(provide resources-theme)

(define resources-theme
  (list
   (list 'resource-document (style (rgb 200 200 200) #f '()))
   (list 'resource-view (style (rgb 140 160 190) #f '()))
   (list 'resource-focus (style (rgb 120 210 130) #f '(bold)))
   (list 'resource-pending (style (rgb 230 160 90) #f '(bold)))))
