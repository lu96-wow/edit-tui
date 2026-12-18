#lang racket

;;; api/lang/c.rkt —— C 语言能力公开面（插件只 require 这里）

(require "../../lang/c/api.rkt"
         "../../lang/shared/bracket.rkt")

(provide (all-from-out "../../lang/c/api.rkt"
                       "../../lang/shared/bracket.rkt"))
