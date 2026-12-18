#lang racket

;;; edit-tui/persist/snapshot.rkt —— 纯会话快照 / 恢复（durable 子集）
;;;
;;; 只保存可恢复语义：
;;;   frame 的 layout / areas / current-area / area-slot / next-pane-id
;;;   resources 元数据（路径相对 workspace root 编码）
;;;   user document 文本 + views 的 selections/viewport + id 计数器
;;;
;;; 不保存：undo/redo 历史、faces、UI/投影 doc 内容、derived doc、analysis、
;;; session pending/modal/input/pointer/find/jobs/errors、plugin 瞬时状态。
;;;
;;; restore 传入当前 bootstrap 生成的 base world，把 durable 部分合并进去：
;;; 保留 base 的投影/系统文档与插件初始状态，恢复失败返回原 world。

(require (except-in racket/list range)
         racket/path
         racket/string
         "../core/api.rkt"
         "../core/layout/api.rkt"
         "../core/pane/api.rkt"
         "../core/model/doc.rkt"
         "../core/model/view.rkt"
         "../core/model/store.rkt"
         "../core/model/resource.rkt"
         "../core/model/frame.rkt"
         "../core/model/world.rkt")

(provide snapshot-world
         restore-world
         snapshot-schema)

(define snapshot-schema 2)

;;; ════════════════ path 相对化 ════════════════

(define (path-inside-root? root path)
  (define root* (resource-normalize-path root))
  (define path* (resource-normalize-path path))
  (or (equal? root* path*)
      (let ([rel (find-relative-path (string->path root*) (string->path path*))])
        (and (not (absolute-path? rel))
             (not (regexp-match? #rx"^\\.\\.[/\\\\]" (path->string rel)))))))

(define (path->durable root p)
  (cond
    [(not p) #f]
    [else
     (define p* (resource-normalize-path p))
     (cond
       [(and root (path-inside-root? root p*))
        `(workspace . ,(path->string
                        (find-relative-path (string->path (resource-normalize-path root))
                                            (string->path p*))))]
       [else `(absolute . ,p*)])]))

(define (durable->path root x)
  (cond
    [(not x) #f]
    [(and (pair? x) (eq? (car x) 'workspace))
     (and root (resource-normalize-path
                (build-path (if (path? root) root (string->path root))
                            (cdr x))))]
    [(and (pair? x) (eq? (car x) 'absolute))
     (resource-normalize-path (cdr x))]
    [else #f]))

;;; ════════════════ snapshot ════════════════

(define (durable-selections s)
  (list (selections-primary-index s)
        (for/list ([x (in-list (selections-items s))])
          (list (point-line (selection-anchor x))
                (point-column (selection-anchor x))
                (point-line (selection-head x))
                (point-column (selection-head x))))))

(define (durable-view->sexpr v)
  (define vp (view-viewport v))
  (list 'view
        (cons 'id (view-id v))
        (cons 'doc (view-doc v))
        (cons 'selections (durable-selections (view-selections v)))
        (cons 'viewport (list (viewport-top-line vp)
                              (viewport-left-column vp)
                              (viewport-mode vp)
                              (and (viewport-line-numbers? vp) #t)))))

(define (sexpr->durable-view x)
  (define (fld k [default #f])
    (let ([p (and (list? x) (assq k (cdr x)))])
      (if p (cdr p) default)))
  (define id (fld 'id #f))
  (define did (fld 'doc #f))
  (and (exact-nonnegative-integer? id)
       (exact-nonnegative-integer? did)
       (let* ([sels-data (fld 'selections #f)]
              [items
               (if (and (list? sels-data) (pair? (cdr sels-data)))
                   (for/list ([it (in-list (cadr sels-data))]
                              #:when (and (list? it) (= (length it) 4)))
                     (selection (point (list-ref it 0) (list-ref it 1))
                                (point (list-ref it 2) (list-ref it 3))))
                   '())]
              [sels (if (pair? items)
                        (selections-of items (if (exact-nonnegative-integer? (car sels-data))
                                                 (min (car sels-data) (sub1 (length items)))
                                                 0))
                        (selections-one (caret (point 0 0))))]
              [vp-data (fld 'viewport #f)]
              [vp (if (and (list? vp-data) (= (length vp-data) 4))
                      (let* ([top (max 0 (if (exact-nonnegative-integer? (list-ref vp-data 0))
                                             (list-ref vp-data 0) 0))]
                             [left (max 0 (if (exact-nonnegative-integer? (list-ref vp-data 1))
                                              (list-ref vp-data 1) 0))]
                             [mode (if (memq (list-ref vp-data 2) '(clip wrap))
                                       (list-ref vp-data 2) 'clip)]
                             [ln? (and (list-ref vp-data 3) #t)])
                        (make-viewport #:top-line top #:left-column left
                                       #:mode mode #:line-numbers? ln?))
                      (make-viewport))])
         (make-view id did #:selections sels #:viewport vp))))

(define (durable-doc->sexpr st did)
  (define d (store-doc st did))
  `(document
    (id . ,did)
    (name . ,(doc-name d))
    (text . ,(doc-text d))
    (views . ,(for/list ([vid (in-list (store-view-ids-for-doc st did))])
                (durable-view->sexpr (store-view st vid))))))

(define (durable-resource->sexpr w root r)
  (define did (resource-doc-id r))
  `(resource
    (id . ,(resource-id r))
    (doc-id . ,did)
    (path . ,(path->durable root (resource-path r)))
    (name . ,(resource-name r))
    (mode . ,(resource-mode r))
    (dirty? . ,(and (resource-dirty? r (doc-content-version (store-doc (world-store w) did))) #t))))

(define (snapshot-world w)
  (define root (world-workspace-root w))
  (define st (world-store w))
  (define user-dids
    (for/list ([did (in-list (store-doc-ids st))]
               #:when (eq? (doc-role (store-doc st did)) 'user))
      did))
  (list 'edit-tui-session snapshot-schema
        (list 'durable
              (cons 'counters
                    (list (cons 'next-doc (store-next-doc st))
                          (cons 'next-view (store-next-view st))))
              (cons 'frame (and (world-frame w) (frame->sexpr (world-frame w))))
              (cons 'resources
                    (for/list ([r (in-list (resources-list (world-resources w)))])
                      (durable-resource->sexpr w root r)))
              (cons 'documents
                    (for/list ([did (in-list user-dids)])
                      (durable-doc->sexpr st did))))))

;;; ════════════════ restore：校验与合并 ════════════════

(define (field k alist [default #f])
  (define hit
    (and (list? alist)
         (for/first ([kv (in-list alist)]
                     #:when (and (pair? kv) (eq? (car kv) k)))
           kv)))
  (if hit (cdr hit) default))

;; 记录可以是 (tag (k . v) ...) 或纯 alist；字段读取自动剥掉 tag。
(define (record-fields rec)
  (cond
    [(and (pair? rec) (symbol? (car rec))) (cdr rec)]
    [else rec]))

(define (nonneg-int? x)
  (and (exact-nonnegative-integer? x) x))

(define (focus-valid? config l id)
  (define p (and id (layout-pane l id)))
  (and p
       (pane-visible? p)
       (config-pane-focusable? config (pane-kind p))))

(define (first-focusable l config)
  (for/first ([pid (in-list (layout-visible-pane-ids l))]
              #:when (config-pane-focusable?
                      config (pane-kind (layout-pane l pid))))
    pid))

(define (first-editor-pane l config)
  (for/first ([pid (in-list (layout-visible-pane-ids l))]
              #:when (and (eq? (pane-kind (layout-pane l pid)) 'editor)
                          (config-pane-focusable?
                           config (pane-kind (layout-pane l pid)))))
    pid))

(define (restore-focus l config saved)
  (cond
    [(focus-valid? config l saved) saved]
    [else (or (first-editor-pane l config)
              (first-focusable l config))]))

(define (filter-layout-views l available?)
  (for/fold ([l l]) ([pid (in-list (layout-pane-ids l))])
    (define p (layout-pane l pid))
    (cond
      [(not p) l]
      [else
       (define views (filter available? (pane-views p)))
       (define active
         (or (and (memq (pane-active p) views) (pane-active p))
             (and (pair? views) (car views))
             #f))
       (let-values ([(l* _)
                     (layout-pane-update l pid
                                         (lambda (p*) (pane-set-views p* views active)))])
         l*)])))

(define (editor-pane-ids l)
  (for/list ([pid (in-list (layout-pane-ids l))]
             #:when (eq? (pane-kind (layout-pane l pid)) 'editor))
    pid))

(define (prune-empty-editor-panes l config)
  (define pids (editor-pane-ids l))
  (if (<= (length pids) 1)
      l
      (for/fold ([l l]) ([pid (in-list pids)])
        (define p (layout-pane l pid))
        (cond
          [(and p (null? (pane-views p)))
           (define-values (l* ok?)
             (layout-pane-remove l pid #:config config))
           (if ok? l* l)]
          [else l]))))

(define (sanitize-layout l available? config)
  (cond
    [(not l) #f]
    [else
     (define l1 (filter-layout-views l available?))
     (define l2 (prune-empty-editor-panes l1 config))
     (define saved-focus (and l1 (layout-focus l1)))
     (layout-set-focus l2 (restore-focus l2 config saved-focus))]))

(define (sanitize-areas areas available? config)
  (for/fold ([h (hash)]) ([(aid a) (in-hash areas)])
    (define l (sanitize-layout (editor-area-layout a) available? config))
    (cond
      [(or (not l)
           (for/or ([pid (in-list (layout-pane-ids l))])
             (not (eq? (pane-kind (layout-pane l pid)) 'editor))))
       h]
      [else (hash-set h aid (editor-area l (layout-focus l)))])))

(define (sanitize-area-slot l s)
  (cond
    [(not s) #f]
    [(not (memq (area-slot-side s) '(left right root))) #f]
    [(not (area-slot-parent-id s)) (area-slot #f 'root)]
    [(and l (layout-root l)
          (find-split (layout-root l) (area-slot-parent-id s)))
     s]
    [else #f]))

(define (restore-store base-store doc-records counters)
  (define docs (if (list? doc-records) doc-records '()))
  (define st0
    (if (pair? docs)
        (for/fold ([st base-store])
                  ([did (in-list (store-doc-ids base-store))]
                   #:when (eq? (doc-role (store-doc base-store did)) 'user))
          (store-remove-doc st did))
        base-store))
  (define-values (st1 restored-dids)
    (for/fold ([st st0] [dids '()])
              ([rec (in-list docs)])
      (define fields (record-fields rec))
      (define did (field 'id fields #f))
      (define name (let ([v (field 'name fields "")]) (if (string? v) v "")))
      (define text (let ([v (field 'text fields "")]) (if (string? v) v "")))
      (if (or (not (exact-nonnegative-integer? did))
              (store-doc st did))
          (values st dids)
          (let* ([d0 (make-doc did 'user name text
                               #:history (make-history 0 #f))]
                 [st2 (let-values ([(s* _d) (store-add-doc st did d0)]) s*)]
                 [views (let ([v (field 'views fields '())])
                          (if (list? v) v '()))]
                 [st3
                  (for/fold ([st* st2])
                            ([vrec (in-list views)])
                    (define v (sexpr->durable-view vrec))
                    (if (or (not v)
                            (not (equal? (view-doc v) did))
                            (store-view st* (view-id v)))
                        st*
                        (let-values ([(s** _v*) (store-add-view st* (view-id v) v)])
                          s**)))]
                 [has-view? (pair? (store-view-ids-for-doc st3 did))]
                 [st4
                  (if (or has-view? (store-view st3 did))
                      st3
                      (let-values ([(s** _v*) (store-add-view st3 did (make-view did did))])
                        s**))])
            (values st4 (cons did dids))))))
  (define next-doc
    (max (or (nonneg-int? (let ([c (field 'next-doc counters #f)])
                            (and (list? c) (field 'next-doc c #f))))
             1)
         (add1 (for/fold ([m -1]) ([did (in-list (store-doc-ids st1))])
                 (if (and (integer? did) (> did m)) did m)))))
  (define next-view
    (max (or (nonneg-int? (let ([c (field 'next-view counters #f)])
                            (and (list? c) (field 'next-view c #f))))
             1)
         (add1 (for/fold ([m -1]) ([vid (in-list (store-view-ids st1))])
                 (if (and (integer? vid) (> vid m)) vid m)))))
  (values
   (struct-copy store st1 [next-doc next-doc] [next-view next-view])
   restored-dids))

(define (restore-resources base-world st root resource-records)
  (define records (if (list? resource-records) resource-records '()))
  (define built
    (for/list ([rec (in-list records)]
               #:when (list? rec))
      (define fields (record-fields rec))
      (define rid (field 'id fields #f))
      (define did (field 'doc-id fields #f))
      (define doc (and (exact-nonnegative-integer? did) (store-doc st did)))
      (cond
        [(or (not (exact-nonnegative-integer? rid))
             (not doc)
             (not (eq? (doc-role doc) 'user)))
         #f]
        [else
         (define path (durable->path root (field 'path fields #f)))
         (define name (let ([v (field 'name fields "")]) (if (string? v) v "")))
         (define mode0 (field 'mode fields 'text))
         (define mode (if (memq mode0 '(racket c text)) mode0 'text))
         (define dirty? (and (field 'dirty? fields #f) #t))
         (define saved-version (if dirty? #f (doc-content-version doc)))
         (make-resource rid did path name mode saved-version)])))
  (resources (reverse (filter values built))))

(define (restore-durable w payload)
  (define fields (cdr payload))
  (define base-frame (world-frame w))
  (define root (world-workspace-root w))
  (define counters (field 'counters fields '()))
  (define-values (st* _restored-dids)
    (restore-store (world-store w) (field 'documents fields '()) counters))
  (define available? (lambda (vid) (and (store-view st* vid) #t)))
  (define raw-frame-data (field 'frame fields #f))
  (define raw-frame (and raw-frame-data (sexpr->frame raw-frame-data)))
  (define config (and base-frame (frame-layout-config base-frame)))
  (define frame*
    (if (and raw-frame base-frame)
        (let* ([l0 (sanitize-layout (frame-layout raw-frame) available? config)]
               [l (or l0 (frame-layout base-frame))]
               [areas (sanitize-areas (frame-areas raw-frame)
                                      available? config)]
               [slot0 (sanitize-area-slot l (frame-area-slot raw-frame))]
               [slot (or slot0 (frame-area-slot base-frame))]
               [current (let ([v (frame-current-area raw-frame)])
                          (if (exact-nonnegative-integer? v) v 1))]
               [pane-ids
                (append (layout-pane-ids l)
                        (append*
                         (for/list ([a (in-hash-values areas)])
                           (layout-pane-ids (editor-area-layout a)))))]
               [max-pane
                (for/fold ([m -1]) ([pid (in-list pane-ids)])
                  (if (and (integer? pid) (> pid m)) pid m))]
               [next-pane
                (max (let ([v (frame-next-pane-id raw-frame)])
                       (if (exact-nonnegative-integer? v) v 100))
                     (add1 max-pane))])
          (make-frame #:layout l
                      #:areas areas
                      #:current-area current
                      #:area-slot slot
                      #:layout-config (frame-layout-config base-frame)
                      #:view-scopes (frame-view-scopes base-frame)
                      #:screen (frame-screen base-frame)
                      #:next-pane-id next-pane))
        (or base-frame raw-frame)))
  (define rs (restore-resources w st* root (field 'resources fields '())))
  (world-with-frame
   (world-with-resources
    (world-with-store w st*)
    rs)
   frame*))

(define (restore-world w data)
  (cond
    [(not (and (list? data) (>= (length data) 3)
               (eq? (car data) 'edit-tui-session)))
     (values w #f)]
    [(not (equal? (cadr data) snapshot-schema))
     (values w #f)]
    [else
     (with-handlers ([exn:fail? (lambda (_) (values w #f))])
       (define payload (caddr data))
       (if (and (list? payload) (eq? (car payload) 'durable))
           (values (restore-durable w payload) #t)
           (values w #f)))]))
