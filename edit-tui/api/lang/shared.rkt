#lang racket

;;; api/lang/shared.rkt —— 语言层共享纯算法公开面

(require "../../lang/shared/edit.rkt"
         "../../lang/shared/bracket.rkt")

(provide (all-from-out "../../lang/shared/edit.rkt"
                       "../../lang/shared/bracket.rkt"))
