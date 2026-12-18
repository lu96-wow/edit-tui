#lang racket

;;; edit-tui/core/model/display.rkt —— core 显示资源（纯值）
;;;
;;; 显示资源是 core 管理的内部资源，和文件资源同一级别：
;;;   id      : core 分配的稳定身份（纯整数）
;;;   owner   : 拥有者（'core 或插件 id）
;;;   key     : owner 命名空间内的纯数据 key，用于幂等查找
;;;   role    : projection | derived | system
;;;   policy  : intent | read-only 等派生编辑策略
;;;   doc-id  : 内容文档
;;;   view-id : 默认 primary view（布局挂载实例）
;;;
;;; core 不认识具体功能名字（docs / completion / filetree 等），只认识 owner + key。

(require (except-in racket/list range))

(provide (struct-out display-resource)
         (struct-out displays)
         empty-displays
         displays?
         displays-add
         displays-add-with-id
         displays-remove
         displays-find
         displays-find-by-id
         displays-find-by-doc
         displays-for-owner
         displays-list)

(struct display-resource
  (id owner key name role policy doc-id view-id)
  #:transparent)

(struct displays (next-id items) #:transparent)

(define empty-displays (displays 1 '()))

(define (displays-list ds)
  (reverse (displays-items ds)))

(define (displays-add ds owner key name role policy doc-id view-id)
  ;; -> (values displays' display-id)
  (define id (displays-next-id ds))
  (define d (display-resource id owner key name role policy doc-id view-id))
  (values (displays (add1 id) (cons d (displays-items ds))) id))

(define (displays-add-with-id ds d)
  ;; codec / restore 用：保留已有 id 并推进 next-id。
  (define id (display-resource-id d))
  (displays (max (displays-next-id ds) (add1 id))
            (cons d (displays-items ds))))

(define (displays-remove ds id)
  (displays (displays-next-id ds)
            (for/list ([d (in-list (displays-items ds))]
                       #:unless (= (display-resource-id d) id))
              d)))

(define (displays-find ds owner key)
  (for/first ([d (in-list (displays-items ds))]
              #:when (and (equal? (display-resource-owner d) owner)
                          (equal? (display-resource-key d) key)))
    d))

(define (displays-find-by-id ds id)
  (for/first ([d (in-list (displays-items ds))]
              #:when (= (display-resource-id d) id))
    d))

(define (displays-find-by-doc ds did)
  (for/first ([d (in-list (displays-items ds))]
              #:when (equal? (display-resource-doc-id d) did))
    d))

(define (displays-for-owner ds owner)
  (filter (lambda (d) (equal? (display-resource-owner d) owner))
          (displays-list ds)))
