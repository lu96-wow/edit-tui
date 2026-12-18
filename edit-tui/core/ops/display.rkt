#lang racket

;;; edit-tui/core/ops/display.rkt —— 显示资源生命周期 / 内容写口（纯）
;;;
;;; 显示资源由 core 分配 doc/view；owner 与 key 仅用于插件幂等定位，
;;; core 不解释具体功能名称。

(require (except-in racket/list range)
         "../api.rkt"
         "../model/store.rkt"
         "../model/doc.rkt"
         "../model/view.rkt"
         "../model/display.rkt"
         "../model/world.rkt"
         "../model/query.rkt"
         "./projection.rkt")

(provide display-open!
         display-ensure!
         display-close!
         display-write!
         display-write-lines!
         display-set-cursor!
         display-set-readonly!
         display-attach-view!)

(define (valid-role? r) (memq r '(projection derived system)))

(define (open-new-display! w owner key name role policy text readonly?)
  (define st0 (world-store w))
  (define-values (did st1) (store-alloc-doc-id st0))
  (define d0 (make-doc did role name text
                       #:history (make-history 0 #f)
                       #:readonly? readonly?
                       #:meta (list (cons 'owner owner)
                                    (cons 'display-key key)
                                    (cons 'policy policy))))
  (define-values (st2 _d1) (store-add-doc st1 did d0))
  (define-values (vid st3) (store-alloc-view-id st2))
  (define v0 (make-view vid did))
  (define-values (st4 _v1) (store-add-view st3 vid v0))
  (define w1 (world-with-store w st4))
  (define-values (ds id)
    (displays-add (world-displays w1) owner key name role policy did vid))
  (values (world-with-displays w1 ds) id))

;; 新建显示资源。同 owner/key 已存在时仍创建新的（用于需要多个同类显示时）；
;; 需要幂等请用 display-ensure!。
(define (display-open! w owner key
                       #:name [name ""]
                       #:role [role 'projection]
                       #:policy [policy 'intent]
                       #:text [text ""]
                       #:readonly? [readonly? #f])
  (unless (symbol? owner)
    (raise-argument-error 'display-open! "symbol?" owner))
  (unless (valid-role? role)
    (raise-argument-error 'display-open! "(or/c 'projection 'derived 'system)" role))
  (open-new-display! w owner key name role policy text
                     (or readonly? (eq? role 'system))))

(define (display-ensure! w owner key
                         #:name [name ""]
                         #:role [role 'projection]
                         #:policy [policy 'intent]
                         #:text [text ""]
                         #:readonly? [readonly? #f])
  (define existing (displays-find (world-displays w) owner key))
  (cond
    [existing (values w (display-resource-id existing))]
    [else
     (open-new-display! w owner key name role policy text
                        (or readonly? (eq? role 'system)))]))

(define (display-close! w id)
  (define d (displays-find-by-id (world-displays w) id))
  (cond
    [(not d) w]
    [else
     (define w1 (world-with-displays w (displays-remove (world-displays w) id)))
     (define did (display-resource-doc-id d))
     (define vid (display-resource-view-id d))
     ;; 删除该 display 绑定的 doc；store-remove-doc 会连带删除相关 view。
     (define w2 (world-with-store w1 (store-remove-doc (world-store w1) did)))
     ;; primary view 若不在该 doc 下（防御）也清理。
     (define st3 (store-remove-view (world-store w2) vid))
     (world-with-store w2 st3)]))

(define (display-write! w id lines faces)
  ;; -> (values world' changed?)
  (define d (displays-find-by-id (world-displays w) id))
  (cond
    [(not d) (values w #f)]
    [else
     (define role (display-resource-role d))
     (define vid (display-resource-view-id d))
     (cond
       [(eq? role 'projection)
        (define-values (w1 _fx) (world-set-view-content! w vid lines faces))
        (values w1 #t)]
       [(eq? role 'derived)
        (define-values (w1 ok?) (world-set-derived-view-content! w vid lines faces))
        (values w1 ok?)]
       [else (values w #f)])]))

(define (display-write-lines! w id lines faces line #:column [column 0])
  (define-values (w1 changed?) (display-write! w id lines faces))
  (cond
    [(not changed?) (values w1 #f)]
    [else
     (define-values (w2 _fx) (display-set-cursor! w1 id line #:column column))
     (values w2 #t)]))

(define (display-set-cursor! w id line #:column [column 0])
  ;; -> (values world' changed?)
  (define d (displays-find-by-id (world-displays w) id))
  (cond
    [(not d) (values w #f)]
    [else
     (define vid (display-resource-view-id d))
     (define-values (w1 _fx) (world-set-view-cursor! w vid line #:column column))
     (values w1 #t)]))

(define (display-set-readonly! w id flag)
  (define d (displays-find-by-id (world-displays w) id))
  (cond
    [(not d) (values w #f)]
    [else
     (define-values (w1 ok?) (world-set-doc-readonly! w (display-resource-doc-id d) flag))
     (values w1 ok?)]))

(define (display-attach-view! w id)
  ;; 为显示资源再挂一个 view（同一 doc 多 view）；返回 (values world' view-id)。
  (define d (displays-find-by-id (world-displays w) id))
  (cond
    [(not d) (values w #f)]
    [else
     (define-values (w1 vid) (world-create-view-for-doc! w (display-resource-doc-id d)))
     (values w1 vid)]))
