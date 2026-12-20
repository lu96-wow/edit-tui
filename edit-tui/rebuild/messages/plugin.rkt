#lang racket

;;; edit-tui/rebuild/messages/plugin.rkt —— 插件 / core ops 侧 i18n 访问辅助
;;;
;;; program 装配时必须携带 i18n runtime；文案只从 config/messages catalog 读取。

(require (only-in "../../core/model/program.rkt" caps-program program-i18n)
         "core.rkt")

(provide caps-i18n
         caps-locale
         tr
         tr-i18n)

(define (caps-i18n caps)
  (and caps (program-i18n (caps-program caps))))

(define (caps-locale caps)
  (define i (caps-i18n caps))
  (and i (i18n-locale i)))

(define (tr-i18n i18n key . args)
  (unless i18n (error 'tr-i18n "missing i18n runtime for message key ~a" key))
  (apply i18n-tr i18n key args))

(define (tr caps key . args)
  (apply tr-i18n (caps-i18n caps) key args))
