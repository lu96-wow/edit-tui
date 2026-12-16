#lang racket

;;; edit-tui/editor/engine/read.rkt —— Engine 只读能力
;;;
;;; 只导出查询函数：document / view / point / viewport / face。
;;; 不导出创建、删除、文本写、UI 写或缓存存储。

(require "../../../rebuild/core/api/buffer.rkt"
         "../../../rebuild/core/api/view.rkt"
         "store.rkt")

(provide engine-view-object
         engine-view-text
         engine-doc-text
         engine-doc-lines
         engine-doc-version
         engine-doc-buffer
         engine-view-doc-id
         engine-doc-kind
         engine-doc-readonly-flag
         engine-view-kind
         engine-doc-ids
         engine-user-doc-ids
         engine-ui-doc-ids
         engine-derived-doc-ids
         engine-user-view-ids
         engine-ui-view-ids
         engine-derived-view-ids
         engine-view-ids-for-doc
         engine-derived-doc-owner
         engine-derived-doc-source
         engine-derived-doc-edit-policy
         engine-view-point-line
         engine-view-point-column
         engine-view-primary-range
         engine-view-range-text
         engine-view-anchor-point
         engine-view-width
         engine-view-height
         engine-view-line-numbers?
         engine-view-cursor-screen-position
         engine-view-face-at)

;;; ════════════════ 文本缓存 ════════════════

;; 整篇文本缓存：document 不可变，buffer-version（当前 document）不变时
;; buffer-string 必然相同。一次编辑里 color / workspace / pair / indent /
;; source 往往各要一次全文，缓存把多次 O(文件大小) 的 join 合成一次。
;; 单条缓存即可：同一事件里消费的是同一份最新 document。
(define (engine-doc-text e did)
  (define b (store-doc-buffer e did))
  (and b
       (let ([doc (buffer-version b)]
             [c (engine-text-cache e)])
         (cond
           [(and c (eq? (car c) doc)) (cdr c)]
           [else
            (define text (buffer-string b))
            (set-engine-text-cache! e (cons doc text))
            text]))))

;; 行表：直接走 track->list，不做全文 join / split。高亮按行消费，用这个。
(define (engine-doc-lines e did)
  (define b (store-doc-buffer e did))
  (and b
       (let ([doc (buffer-version b)]
             [c (engine-lines-cache e)])
         (cond
           [(and c (eq? (car c) doc)) (cdr c)]
           [else
            (define lines (buffer-lines b))
            (set-engine-lines-cache! e (cons doc lines))
            lines]))))

;;; ════════════════ 对象 / 身份查询 ════════════════

(define (engine-view-object e vid)
  (store-view-object e vid))

(define (engine-view-text e vid)
  (define v (engine-view-object e vid))
  (and v (engine-doc-text e (engine-view-doc-id e vid))))

;; view 所属的 doc-id；无 view -> #f。
(define (engine-view-doc-id e vid)
  (define v (engine-view-object e vid))
  (and v (store-doc-id-for-buffer e (view-buffer v))))

(define (engine-doc-kind e did)
  (define-values (_b kind) (store-doc-entry e did))
  kind)

(define (engine-doc-readonly-flag e did)
  (define b (store-doc-buffer e did))
  (and b (buffer-readonly-flag b)))

(define (engine-view-kind e vid)
  (define-values (_v kind) (store-view-entry e vid))
  kind)

(define (engine-doc-buffer e did)
  (store-doc-buffer e did))

(define (engine-doc-version e did)
  (define b (store-doc-buffer e did))
  (and b (buffer-version b)))

;;; ════════════════ id 集合 ════════════════

(define (engine-doc-ids e)
  (append (hash-keys (engine-user-docs e))
          (hash-keys (engine-ui-docs e))
          (hash-keys (engine-derived-docs e))))

(define (engine-user-doc-ids e)
  (hash-keys (engine-user-docs e)))

(define (engine-ui-doc-ids e)
  (hash-keys (engine-ui-docs e)))

(define (engine-derived-doc-ids e)
  (hash-keys (engine-derived-docs e)))

(define (engine-user-view-ids e)
  (hash-keys (engine-user-views e)))

(define (engine-ui-view-ids e)
  (hash-keys (engine-ui-views e)))

(define (engine-derived-view-ids e)
  (hash-keys (engine-derived-views e)))

(define (engine-view-ids-for-doc e did)
  (define-values (b kind) (store-doc-entry e did))
  (cond
    [(not b) #f]
    [else
     ;; 以 buffer.views 的创建顺序为准，而不是 hash 遍历顺序。
     (define view-map
       (case kind
         [(user) (engine-user-views e)]
         [(ui) (engine-ui-views e)]
         [(derived) (engine-derived-views e)]))
     (for/list ([v (in-list (buffer-views b))])
       (for/first ([(vid v*) (in-hash view-map)]
                   #:when (eq? v v*))
         vid))]))

(define (engine-derived-doc-owner e did)
  (define m (hash-ref (engine-derived-meta e) did #f))
  (and m (derived-meta-owner m)))

(define (engine-derived-doc-source e did)
  (define m (hash-ref (engine-derived-meta e) did #f))
  (and m (derived-meta-source-doc-id m)))

(define (engine-derived-doc-edit-policy e did)
  (define m (hash-ref (engine-derived-meta e) did #f))
  (and m (derived-meta-edit-policy m)))

;;; ════════════════ view 内容 / 视口读 ════════════════

(define (engine-view-primary-range e vid)
  (define v (engine-view-object e vid))
  (and v (view-primary-range v)))

(define (engine-view-range-text e vid r)
  (define v (engine-view-object e vid))
  (and v (view-range-text v r)))

(define (engine-view-anchor-point e vid)
  (define v (engine-view-object e vid))
  (and v (view-anchor-point v)))

(define (engine-view-width e vid)
  (define v (engine-view-object e vid))
  (and v (view-width v)))

(define (engine-view-height e vid)
  (define v (engine-view-object e vid))
  (and v (view-height v)))

(define (engine-view-line-numbers? e vid)
  (define v (engine-view-object e vid))
  (and v (view-line-numbers? v) #t))

(define (engine-view-point-line e vid)
  (define v (engine-view-object e vid))
  (and v (view-point-line v)))

(define (engine-view-point-column e vid)
  (define v (engine-view-object e vid))
  (and v (view-point-column v)))

;; 光标在当前 view 内的屏幕位置 (row col)；不可见 / 无 view -> #f。
(define (engine-view-cursor-screen-position e vid)
  (define v (engine-view-object e vid))
  (and v
       (let-values ([(row col) (view-cursor-screen-position v)])
         (and row (cons row col)))))

;; 供测试 / 诊断：view 某格的 face。
(define (engine-view-face-at e vid line col)
  (define v (engine-view-object e vid))
  (and v (view-face-at v line col)))
