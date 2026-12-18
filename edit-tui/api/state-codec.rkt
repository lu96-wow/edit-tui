#lang racket

;;; api/state-codec.rkt —— 插件状态的命名记录 / 小 map 辅助（纯值）
;;;
;;; 插件状态直接存 world，必须是可序列化纯 S-expr。本模块提供两种明确的形状：
;;;
;;;   record : (tag (field . value) ...)        字段有名字，避免 list-ref 神秘下标
;;;   alist  : ((key . value) ...)              小 map，保持插入顺序，codec 稳定
;;;
;;; 约定：
;;;   · 字段名用 symbol，字段值本身必须是纯 S-expr；
;;;   · 不提供可变对象 / 闭包；所有操作返回新值；
;;;   · 需要 schema 演进时，在字段里放 (schema . 1)。

(provide make-record
         record?
         record-tag
         record-ref
         record-set
         record-set*
         record-fields
         alist-ref
         alist-set
         alist-remove
         alist-update
         alist-sorted)

(define (normalize-field kv)
  (unless (and (pair? kv) (symbol? (car kv)))
    (raise-argument-error 'record "field 要是 (symbol . value)" kv))
  (cons (car kv) (cdr kv)))

(define (make-record tag fields)
  (unless (symbol? tag)
    (raise-argument-error 'make-record "symbol?" tag))
  (cons tag (for/list ([kv (in-list fields)]) (normalize-field kv))))

(define (record? x tag)
  (and (pair? x)
       (eq? (car x) tag)
       (list? (cdr x))
       (andmap (lambda (kv) (and (pair? kv) (symbol? (car kv)))) (cdr x))))

(define (record-tag x) (and (pair? x) (car x)))

(define (record-fields x) (if (and (pair? x) (list? (cdr x))) (cdr x) '()))

(define (record-ref x key [default #f])
  (let ([p (and (pair? x) (assq key (cdr x)))])
    (if p (cdr p) default)))

(define (record-set x key value)
  (unless (symbol? key)
    (raise-argument-error 'record-set "symbol?" key))
  (define out
    (let loop ([fs (record-fields x)] [acc '()] [found? #f])
      (cond
        [(null? fs)
         (reverse (if found? acc (cons (cons key value) acc)))]
        [(eq? (caar fs) key)
         (loop (cdr fs) (cons (cons key value) acc) #t)]
        [else (loop (cdr fs) (cons (car fs) acc) found?)])))
  (cons (car x) out))

(define (record-set* x pairs)
  (for/fold ([r x]) ([kv (in-list pairs)])
    (record-set r (car kv) (cdr kv))))

;;; ════════════════ alist map ════════════════

(define (alist-ref al key [default #f])
  (let ([p (and (list? al) (assoc key al))])
    (if p (cdr p) default)))

(define (alist-set al key value)
  (define out
    (let loop ([xs (if (list? al) al '())] [acc '()] [found? #f])
      (cond
        [(null? xs)
         (reverse (if found? acc (cons (cons key value) acc)))]
        [(equal? (caar xs) key)
         (loop (cdr xs) (cons (cons key value) acc) #t)]
        [else (loop (cdr xs) (cons (car xs) acc) found?)])))
  out)

(define (alist-remove al key)
  (for/list ([kv (in-list (if (list? al) al '()))]
             #:unless (and (pair? kv) (equal? (car kv) key)))
    kv))

(define (alist-update al key f [default #f])
  (alist-set al key (f (alist-ref al key default))))

(define (alist-sorted al)
  (sort (if (list? al) al '())
        string<?
        #:key (lambda (kv) (format "~s" (car kv)))))
