#lang racket

;;; edit-tui/core/layout/config.rkt —— 布局配置模型（骨架）
;;;
;;; 这里只定义“规则的数据形状”和通用行为：
;;;   pane-rule / layout-config 类型
;;;   make-* / 查询 / 通用 default-pane-rule
;;;
;;; 具体 pane kind（editor / sidebar / status …）的规则属于 configuration，
;;; 放在 config/layout/；本文件不 require 它，也不知道任何 kind。
;;;
;;; min / max 不进入布局状态；启动校验与运行时 API 从这里取限制。
;;; 未知 kind 用 default-rule。

(provide (struct-out pane-rule)
         (struct-out layout-config)
         make-pane-rule
         make-layout-config
         default-pane-rule
         empty-layout-config
         config-pane-rule
         config-pane-splittable?
         config-pane-hideable?
         config-pane-deletable?
         config-pane-focusable?
         pane-rule-min-size
         pane-rule-max-size)

(struct pane-rule
  (splittable? hideable? deletable? focusable?
   min-w max-w min-h max-h)
  #:transparent)

(struct layout-config (rules default-rule) #:transparent)
;; rules        : (hash/c symbol pane-rule)
;; default-rule : pane-rule

(define (check-limit who min max)
  (unless (and (exact? min) (integer? min) (>= min 0))
    (error who "min 要非负整数：~a" min))
  (unless (or (not max) (and (exact? max) (integer? max) (>= max min)))
    (error who "max 要 #f 或 >= min 的整数：~a" max)))

(define (make-pane-rule
         #:splittable? [splittable? #f]
         #:hideable? [hideable? #f]
         #:deletable? [deletable? #t]
         #:focusable? [focusable? #t]
         #:min-w [min-w 0]
         #:max-w [max-w #f]
         #:min-h [min-h 0]
         #:max-h [max-h #f])
  (check-limit 'make-pane-rule min-w max-w)
  (check-limit 'make-pane-rule min-h max-h)
  (pane-rule splittable? hideable? deletable? focusable?
              min-w max-w min-h max-h))

(define default-pane-rule
  (make-pane-rule #:splittable? #f
                   #:hideable? #f
                   #:deletable? #t
                   #:focusable? #t
                   #:min-w 0 #:max-w #f
                   #:min-h 0 #:max-h #f))

(define (make-layout-config
         #:rules [rules (hash)]
         #:default [default default-pane-rule])
  (unless (hash? rules)
    (error 'make-layout-config "rules 要是 hash：~a" rules))
  (unless (pane-rule? default)
    (error 'make-layout-config "default 要是 pane-rule：~a" default))
  (layout-config rules default))

;; 没有任何 per-kind 规则：所有 kind 都落到 default-pane-rule。
;; app/state 用它当默认值；宿主选择具体布局时传入 config/layout/ 里的 config。
(define empty-layout-config
  (make-layout-config))

(define (config-pane-rule config kind)
  (or (hash-ref (layout-config-rules config) kind #f)
      (layout-config-default-rule config)))

(define (config-pane-splittable? config kind)
  (pane-rule-splittable? (config-pane-rule config kind)))

(define (config-pane-hideable? config kind)
  (pane-rule-hideable? (config-pane-rule config kind)))

(define (config-pane-deletable? config kind)
  (pane-rule-deletable? (config-pane-rule config kind)))

(define (config-pane-focusable? config kind)
  (pane-rule-focusable? (config-pane-rule config kind)))

(define (pane-rule-min-size rule axis)
  (case axis
    [(lr) (pane-rule-min-w rule)]
    [(tb) (pane-rule-min-h rule)]
    [else (error 'pane-rule-min-size "axis 要是 'lr 或 'tb：~a" axis)]))

(define (pane-rule-max-size rule axis)
  (case axis
    [(lr) (pane-rule-max-w rule)]
    [(tb) (pane-rule-max-h rule)]
    [else (error 'pane-rule-max-size "axis 要是 'lr 或 'tb：~a" axis)]))
