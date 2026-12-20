#lang racket

;;; edit-tui/rebuild/messages/core.rkt —— 纯 i18n runtime / lookup / fallback
;;;
;;; i18n runtime 是不可变 hash；启动时由源码 config/settings.rktd 构建一次。
;;; 查找顺序：当前 locale -> en fallback -> key 本身。
;;; 支持字符串模板（format 参数）和字符串列表（help lines / multi-line text）。

(require "catalogs.rkt")

(provide make-i18n
         make-i18n-for-locale
         i18n-locale
         i18n-catalog
         i18n-fallback
         i18n-has-key?
         i18n-template
         i18n-tr
         i18n-tr-lines
         catalog-missing-keys)

;;; ════════════════ 构建 ════════════════

(define (make-i18n-for-locale locale)
  (hash 'locale locale
        'catalog (catalog-for-locale locale)
        'fallback english-catalog))

(define (make-i18n settings)
  (make-i18n-for-locale (hash-ref settings 'locale "en")))

(define (i18n-locale i18n) (hash-ref i18n 'locale "en"))
(define (i18n-catalog i18n) (hash-ref i18n 'catalog english-catalog))
(define (i18n-fallback i18n) (hash-ref i18n 'fallback english-catalog))

;;; ════════════════ 查找 / 格式化 ════════════════

(define (i18n-template i18n key)
  (define cur (hash-ref (i18n-catalog i18n) key #f))
  (if cur
      cur
      (hash-ref (i18n-fallback i18n) key #f)))

(define (i18n-has-key? i18n key)
  (and (i18n-template i18n key) #t))

(define (format-safe template args)
  (cond
    [(and (string? template) (null? args)) template]
    [(string? template)
     (with-handlers ([exn:fail? (lambda (_) template)])
       (apply format template args))]
    [(list? template)
     (for/list ([x (in-list template)])
       (if (string? x) (format-safe x args) (format "~a" x)))]
    [else (format "~a" template)]))

(define (i18n-tr i18n key . args)
  (define template (i18n-template i18n key))
  (if template
      (format-safe template args)
      (format "~a" key)))

(define (i18n-tr-lines i18n key . args)
  (define template (i18n-template i18n key))
  (cond
    [(list? template)
     (if (null? args)
         (map (lambda (x) (if (string? x) x (format "~a" x))) template)
         (map (lambda (x) (format-safe x args)) template))]
    [(string? template)
     (map (lambda (x) (format-safe x args)) (string-split template "\n" #:trim? #f))]
    [else (list (format "~a" key))]))

;;; ════════════════ 目录一致性辅助（测试用） ════════════════

(define (catalog-missing-keys catalog reference)
  (for/list ([k (in-list (sort (hash-keys reference) symbol<?))]
             #:unless (hash-has-key? catalog k))
    k))
