#lang racket

;;; edit-tui/editor/engine/lifecycle.rkt —— Engine 生命周期能力
;;;
;;; engine / buffer / view 的创建与删除，以及 buffer 只读标志。
;;; 不导出文本写、UI 写、查询。

(require "../../../rebuild/core/api/buffer.rkt"
         "../../../rebuild/core/api/view.rkt"
         "store.rkt")

(provide make-engine
         engine-create-buffer!
         engine-create-derived-buffer!
         engine-create-view!
         engine-create-view-from-view!
         engine-remove-view!
         engine-remove-doc!
         engine-set-doc-readonly-flag!)

(define (make-engine)
  (engine (hash) (hash) (hash)
          (hash) (hash) (hash)
          (hash) (hash) (hash) (hash) #f #f))

(define (check-kind who kind)
  (unless (memq kind '(user ui derived))
    (raise-argument-error who "(or/c 'user 'ui 'derived)" kind)))

(define (engine-create-buffer! e did name text
                              #:kind [kind 'user]
                              #:owner [owner #f]
                              #:source-doc-id [source-doc-id #f]
                              #:edit-policy [edit-policy 'intent]
                              #:readonly? [readonly? #f])
  (check-kind 'engine-create-buffer! kind)
  (when (eq? kind 'derived)
    (unless (symbol? owner)
      (raise-argument-error 'engine-create-buffer!
                            "derived buffer 需要 symbol? owner"
                            owner))
    (unless (memq edit-policy '(intent read-only))
      (raise-argument-error 'engine-create-buffer!
                            "(or/c 'intent 'read-only)"
                            edit-policy)))
  (when (and (not (eq? kind 'derived))
             (or owner source-doc-id))
    (error 'engine-create-buffer!
           "owner / source-doc-id 只属于 derived buffer"))
  (define b (make-buffer text name))
  (buffer-set-readonly-flag! b readonly?)
  (store-add-doc! e did b kind)
  (when (eq? kind 'derived)
    ;; derived 不是权威文档：用户编辑不记 history。
    (buffer-reset-history! b #f)
    (store-forget-derived-projection! e did)
    (set-engine-derived-meta!
     e
     (hash-set (engine-derived-meta e) did
               (derived-meta owner source-doc-id edit-policy))))
  b)

(define (engine-create-derived-buffer! e did name text
                                      #:owner owner
                                      #:source-doc-id [source-doc-id #f]
                                      #:edit-policy [edit-policy 'intent]
                                      #:readonly? [readonly? #f])
  (engine-create-buffer! e did name text
                        #:kind 'derived
                        #:owner owner
                        #:source-doc-id source-doc-id
                        #:edit-policy edit-policy
                        #:readonly? readonly?))

(define (engine-create-view! e vid did)
  (define-values (b kind) (store-doc-entry e did))
  (unless b (error 'engine-create-view! "doc 不存在：~a" did))
  (define v (buffer-add-view! b 1 1))
  (store-add-view! e vid v kind)
  v)

;; 从已有 view 克隆一个新 view（同一 buffer / document / history）。
;; 用于 split：新 pane 需要自己的 view，不能把一个 view 同时挂到两个 pane。
(define (engine-create-view-from-view! e new-vid source-vid)
  (define-values (src kind) (store-view-entry e source-vid))
  (unless src (error 'engine-create-view-from-view! "source view 不存在：~a" source-vid))
  (define v (buffer-add-view! (view-buffer src) 1 1
                              #:line-numbers? (view-line-numbers? src)
                              #:selections (view-selections src)))
  (store-add-view! e new-vid v kind)
  v)

(define (engine-remove-view! e vid)
  (define-values (v kind) (store-view-entry e vid))
  (when v
    (buffer-close-view! (view-buffer v) v)
    (store-remove-view-entry! e vid kind))
  (void))

(define (engine-remove-doc! e did)
  (define-values (b kind) (store-doc-entry e did))
  (when b
    (define views (case kind
                    [(user) (engine-user-views e)]
                    [(ui) (engine-ui-views e)]
                    [(derived) (engine-derived-views e)]))
    (define vids
      (for/list ([(vid v) (in-hash views)]
                 #:when (eq? (view-buffer v) b))
        vid))
    (for ([vid (in-list vids)]) (engine-remove-view! e vid))
    (buffer-close! b)
    (store-clear-read-caches! e)
    (store-remove-doc-entry! e did kind)
    (when (eq? kind 'derived)
      (store-forget-derived-projection! e did)
      (set-engine-derived-meta! e
                                (hash-remove (engine-derived-meta e) did))))
  (void))

(define (engine-set-doc-readonly-flag! e did flag)
  (define b (store-doc-buffer e did))
  (cond
    [(not b) #f]
    [else (buffer-set-readonly-flag! b flag) #t]))
