#lang racket

;;; edit-tui/config/theme/word-color.rkt —— 同词着色 12 色粉彩（纯）

(require "../../core/face/api.rkt")

(provide word-color-theme)

;; 同词着色：12 色粉彩，同词同色。
(define word-color-theme
  (for/list ([i (in-range 12)]
             [c (in-list '((230 194 158) (216 204 152) (184 210 160) (162 212 172)
                           (152 214 202) (142 206 226) (150 196 236) (166 182 236)
                           (196 172 234) (206 172 226) (188 178 214) (178 198 214)))])
    (list (string->symbol (format "word-color-~a" i))
          (style (apply rgb c) #f '()))))
