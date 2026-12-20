#lang racket

;;; edit-tui/rebuild/messages/catalogs.rkt —— locale -> catalog 注册表（纯）
;;; 文案数据位于源码 edit-tui/config/messages/。

(require "../../config/messages/en.rkt"
         "../../config/messages/zh-CN.rkt")

(provide english-catalog
         locale-catalogs
         cataloged-locales
         catalog-for-locale)

(define english-catalog en-catalog)

(define locale-catalogs
  (hash "en" en-catalog
        "zh-CN" zh-CN-catalog))

(define cataloged-locales
  (sort (hash-keys locale-catalogs) string<?))

(define (catalog-for-locale locale)
  (hash-ref locale-catalogs locale english-catalog))
