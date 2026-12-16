#lang racket

;;; edit-tui/editor/engine/store.rkt —— engine 内部存储层
;;;
;;; 只拥有数据结构和底层存取原语，不定义对外能力：
;;;   · engine 对象：user/ui/derived 文档与 view 的哈希表 + 派生缓存；
;;;   · store-* 内部查找 / 写入 helper，供 read / lifecycle / projection 模块使用。
;;;
;;; 能力模块（read / user-write / ui-write / derived-write / viewport-write /
;;; lifecycle）各自定义对外函数；这里不重新导出它们。
;;;
;;; 文档分三类：
;;;   user-docs / user-views       : 用户打开的文件
;;;   ui-docs / ui-views           : status / filetree / input / completion / docs 等宿主投影
;;;   derived-docs / derived-views : 插件拥有的派生文本（无 resource / 无 history）
;;;
;;; 缓存都属于 engine 实例，不属于 State，也不跨 engine 共享：
;;;   derived-projection-cache : did -> derived-projection（derived 文档基线）
;;;   projection-cache         : vid -> (lines faces readonly-prefix prefix-face)
;;;   face-track-cache         : vid -> (key . face-track)
;;;   text-cache / lines-cache : 单条整篇文本 / 行表缓存（按 document 身份命中）

(provide (struct-out engine)
         (struct-out derived-meta)
         (struct-out derived-projection)

         ;; 内部查找
         store-doc-entry
         store-view-entry
         store-doc-buffer
         store-view-object
         store-doc-id-for-buffer

         ;; 内部存储变更
         store-add-doc!
         store-add-view!
         store-remove-view-entry!
         store-remove-doc-entry!

         ;; 内部缓存失效
         store-forget-view-caches!
         store-forget-derived-projection!
         store-clear-read-caches!)

;; owner          : plugin-id
;; source-doc-id  : doc-id | #f
;; edit-policy    : 'intent | 'read-only
(struct derived-meta (owner source-doc-id edit-policy) #:transparent)

;; derived 投影按 doc 缓存：文本 / face 属性都是 buffer 级的，split 后的多个
;; view 必须看到同一份投影基线。
;; lines : (listof string)
;; faces : (listof (vectorof (or/c #f face?)))
(struct derived-projection (lines faces) #:transparent)

(struct engine
  (user-docs     ; did -> buffer
   ui-docs       ; did -> buffer
   derived-docs  ; did -> buffer
   user-views    ; vid -> view
   ui-views      ; vid -> view
   derived-views ; vid -> view
   derived-meta  ; did -> derived-meta
   derived-projection-cache ; did -> derived-projection
   projection-cache ; vid -> (list lines faces readonly-prefix prefix-face)
   face-track-cache ; vid -> (cons key face-track)
   text-cache      ; (cons document string) | #f
   lines-cache)    ; (cons document (listof string)) | #f
  #:mutable)

;;; ════════════════ 内部查找 ════════════════

(define (store-docs-of e kind)
  (case kind
    [(user) (engine-user-docs e)]
    [(ui) (engine-ui-docs e)]
    [(derived) (engine-derived-docs e)]
    [else #f]))

(define (store-views-of e kind)
  (case kind
    [(user) (engine-user-views e)]
    [(ui) (engine-ui-views e)]
    [(derived) (engine-derived-views e)]
    [else #f]))

(define (store-set-docs-of! e kind h)
  (case kind
    [(user) (set-engine-user-docs! e h)]
    [(ui) (set-engine-ui-docs! e h)]
    [(derived) (set-engine-derived-docs! e h)]
    [else (error 'store-set-docs-of! "未知 doc kind：~a" kind)]))

(define (store-set-views-of! e kind h)
  (case kind
    [(user) (set-engine-user-views! e h)]
    [(ui) (set-engine-ui-views! e h)]
    [(derived) (set-engine-derived-views! e h)]
    [else (error 'store-set-views-of! "未知 view kind：~a" kind)]))

;; → (values buffer kind) | (values #f #f)
(define (store-doc-entry e did)
  (cond
    [(hash-ref (engine-user-docs e) did #f)
     (values (hash-ref (engine-user-docs e) did) 'user)]
    [(hash-ref (engine-ui-docs e) did #f)
     (values (hash-ref (engine-ui-docs e) did) 'ui)]
    [(hash-ref (engine-derived-docs e) did #f)
     (values (hash-ref (engine-derived-docs e) did) 'derived)]
    [else (values #f #f)]))

;; → (values view kind) | (values #f #f)
(define (store-view-entry e vid)
  (cond
    [(hash-ref (engine-user-views e) vid #f)
     (values (hash-ref (engine-user-views e) vid) 'user)]
    [(hash-ref (engine-ui-views e) vid #f)
     (values (hash-ref (engine-ui-views e) vid) 'ui)]
    [(hash-ref (engine-derived-views e) vid #f)
     (values (hash-ref (engine-derived-views e) vid) 'derived)]
    [else (values #f #f)]))

(define (store-doc-buffer e did)
  (define-values (b _kind) (store-doc-entry e did))
  b)

(define (store-view-object e vid)
  (define-values (v _kind) (store-view-entry e vid))
  v)

(define (store-doc-id-for-buffer e b)
  (or (for/first ([(did buf) (in-hash (engine-user-docs e))]
                  #:when (eq? buf b))
        did)
      (for/first ([(did buf) (in-hash (engine-ui-docs e))]
                  #:when (eq? buf b))
        did)
      (for/first ([(did buf) (in-hash (engine-derived-docs e))]
                  #:when (eq? buf b))
        did)))

;;; ════════════════ 内部存储变更 ════════════════

(define (store-add-doc! e did b kind)
  (store-set-docs-of! e kind (hash-set (store-docs-of e kind) did b)))

(define (store-add-view! e vid v kind)
  (store-set-views-of! e kind (hash-set (store-views-of e kind) vid v)))

(define (store-remove-view-entry! e vid kind)
  (store-set-views-of! e kind (hash-remove (store-views-of e kind) vid))
  (store-forget-view-caches! e vid))

(define (store-remove-doc-entry! e did kind)
  (store-set-docs-of! e kind (hash-remove (store-docs-of e kind) did)))

;;; ════════════════ 内部缓存失效 ════════════════

(define (store-forget-view-caches! e vid)
  (set-engine-projection-cache!
   e (hash-remove (engine-projection-cache e) vid))
  (set-engine-face-track-cache!
   e (hash-remove (engine-face-track-cache e) vid)))

(define (store-forget-derived-projection! e did)
  (set-engine-derived-projection-cache!
   e (hash-remove (engine-derived-projection-cache e) did)))

(define (store-clear-read-caches! e)
  (set-engine-text-cache! e #f)
  (set-engine-lines-cache! e #f))
