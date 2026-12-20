#lang racket

;;; edit-tui/config/filetree/theme.rkt —— 文件树颜色（纯）

(require "../../core/face/api.rkt")

(provide filetree-theme)

(define filetree-theme
  (list
   (list 'filetree-root (style (rgb 200 200 200) #f '(bold)))
   (list 'filetree-dir (style (rgb 120 180 240) #f '(bold)))
   (list 'filetree-open (style (rgb 120 210 130) #f '()))
   (list 'filetree-file (style (rgb 200 200 200) #f '()))))
