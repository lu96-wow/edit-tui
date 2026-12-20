#lang racket

;;; api/lang/bilingual.rkt —— Racket 双语模型 / 词典 / 语言包翻译器公开面

(require "../../lang/racket/bilingual/model.rkt"
         "../../lang/racket/bilingual/lexicon.rkt"
         "../../lang/racket/bilingual/translate.rkt")

(provide (all-from-out "../../lang/racket/bilingual/model.rkt"
                       "../../lang/racket/bilingual/lexicon.rkt"
                       "../../lang/racket/bilingual/translate.rkt"))
