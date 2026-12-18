#lang racket

;;; api/lang/racket.rkt —— Racket 语言能力公开面（插件只 require 这里）

(require "../../lang/racket/api.rkt"
         "../../lang/racket/parse/codec.rkt"
         "../../lang/source/api.rkt"
         "../../lang/shared/edit.rkt"
         "../../lang/shared/bracket.rkt")

(provide (all-from-out "../../lang/racket/api.rkt"
                       "../../lang/racket/parse/codec.rkt"
                       "../../lang/source/api.rkt"
                       "../../lang/shared/edit.rkt"
                       "../../lang/shared/bracket.rkt"))
