#lang racket

;;; rebuild/edit-tui/model/store.rkt —— 纯文档 / view 存储
;;;
;;; store = docs + views + ID/version 计数器。
;;; 所有写操作返回新 store；doc 的内容/face 一变就分配新的递增 version。

(require (except-in racket/list range)
         "doc.rkt"
         "view.rkt")

(provide (struct-out store)
         empty-store
         store-doc
         store-view
         store-doc-exists?
         store-view-exists?
         store-doc-ids
         store-view-ids
         store-view-ids-for-doc
         store-doc-id-for-view
         store-add-doc
         store-add-view
         store-remove-doc
         store-remove-view
         store-update-doc
         store-update-view
         store-set-doc-version
         store-alloc-doc-id
         store-alloc-view-id)

(struct store
  (next-doc next-view next-version docs views)
  #:transparent)

(define empty-store (store 1 1 1 (hash) (hash)))

(define (sorted-ids ids)
  (sort (for/list ([x (in-list ids)]) x)
        (lambda (a b) (string<? (format "~a" a) (format "~a" b)))))

(define (store-doc st id) (hash-ref (store-docs st) id #f))
(define (store-view st id) (hash-ref (store-views st) id #f))
(define (store-doc-exists? st id) (hash-has-key? (store-docs st) id))
(define (store-view-exists? st id) (hash-has-key? (store-views st) id))

(define (store-doc-ids st) (sorted-ids (hash-keys (store-docs st))))
(define (store-view-ids st) (sorted-ids (hash-keys (store-views st))))

(define (store-view-ids-for-doc st did)
  (define ids
    (for/list ([(vid v) (in-hash (store-views st))]
               #:when (equal? (view-doc v) did))
      vid))
  (sorted-ids ids))

(define (store-doc-id-for-view st vid)
  (define v (store-view st vid))
  (and v (view-doc v)))

(define (store-alloc-doc-id st)
  (values (store-next-doc st) (struct-copy store st [next-doc (add1 (store-next-doc st))])))

(define (store-alloc-view-id st)
  (values (store-next-view st) (struct-copy store st [next-view (add1 (store-next-view st))])))

(define (store-add-doc st id doc0)
  (when (hash-has-key? (store-docs st) id)
    (error 'store-add-doc "doc id 已存在：~a" id))
  (define doc* (doc-with-version doc0 (store-next-version st)))
  (values
   (struct-copy store st
                [next-version (add1 (store-next-version st))]
                [docs (hash-set (store-docs st) id doc*)])
   doc*))

(define (store-add-view st id v0)
  (when (hash-has-key? (store-views st) id)
    (error 'store-add-view "view id 已存在：~a" id))
  (define v (struct-copy view v0 [id id]))
  (values
   (struct-copy store st [views (hash-set (store-views st) id v)])
   v))

(define (store-remove-view st id)
  (struct-copy store st [views (hash-remove (store-views st) id)]))

(define (store-remove-doc st id)
  (define did id)
  (define vids
    (for/list ([(vid v) (in-hash (store-views st))]
               #:when (equal? (view-doc v) did))
      vid))
  (struct-copy store st
               [docs (hash-remove (store-docs st) id)]
               [views (for/fold ([vs (store-views st)])
                                ([vid (in-list vids)])
                        (hash-remove vs vid))]))

(define (doc-content-key d)
  (list (doc-role d) (doc-name d) (doc-lines d) (doc-faces d)
        (doc-history d) (doc-readonly? d) (doc-meta d)))

(define (store-update-doc st id f)
  (define old (store-doc st id))
  (cond
    [(not old) (values st #f)]
    [else
     (define new0 (f old))
     (cond
       [(equal? (doc-content-key old) (doc-content-key new0))
        (values st old)]
       [else
        (define v (store-next-version st))
        (define new* (doc-with-version new0 v))
        (values
         (struct-copy store st
                      [next-version (add1 v)]
                      [docs (hash-set (store-docs st) id new*)])
         new*)])]))

(define (store-update-view st id f)
  (define old (store-view st id))
  (cond
    [(not old) (values st #f)]
    [else
     (define new (f old))
     (if (equal? old new)
         (values st old)
         (values (struct-copy store st
                              [views (hash-set (store-views st) id new)])
                 new))]))

(define (store-set-doc-version st id v)
  (define old (store-doc st id))
  (if old
      (struct-copy store st
                   [docs (hash-set (store-docs st) id (doc-with-version old v))])
      st))
