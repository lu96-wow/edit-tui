#lang racket

;;; rebuild/edit-tui/render/bridge.rkt —— 纯 world -> core render 值，壳内可增量缓存
;;;
;;; 语义状态仍是纯 world。这里只物化 core buffer/view/panel 供 core 渲染使用：
;;;   · render-state 由 shell 持有（不接入 world / 不参与持久化）；
;;;   · 纯 doc version 变化时同步 core buffer 内容；未变化时复用对象；
;;;   · 插件 overlay 作为额外 core panel 叠加；
;;;   · core render-display-patch 输出格级 render / selection pieces。
;;;
;;; 不变量：这个缓存只影响渲染性能，丢弃后从 world 重算应得到相同 screen。

(require (except-in racket/list range)
         "../core/api.rkt"
         "../core/layout/api.rkt"
         "../core/pane/api.rkt"
         "../core/projection/api.rkt"
         "../model/query.rkt"
         "../model/world.rkt"
         "../model/doc.rkt"
         "../model/view.rkt"
         "../model/frame.rkt"
         (only-in "../model/overlay.rkt" editor-overlay-view-id editor-overlay-rect
                  editor-overlay-borders editor-overlay-face editor-overlay-weight
                  editor-overlay-deep)
         (prefix-in bc: "../../core/api/buffer.rkt")
         (prefix-in bv: "../../core/api/view.rkt")
         (prefix-in bp: "../../core/api/panel.rkt")
         (prefix-in br: "../../core/api/render.rkt")
         (prefix-in bval: "../../core/api/value.rkt"))

(provide (struct-out render-state)
         empty-render-state
         world->render-frame
         world->core-screen)

;; 壳内渲染缓存。字段都是渲染加速用，可整体丢弃重建。
(struct render-state
  (doc-versions ; did -> 上次同步的纯 doc version
   buffers      ; did -> core buffer
   views        ; vid -> core view
   core-cache)  ; core render-display-patch 的 cache
  #:transparent)

(define empty-render-state (render-state (hash) (hash) (hash) #f))

;;; ════════════════ face 同步 ════════════════

(define (row->face-runs line row ln)
  (cond
    [(not (vector? row)) '()]
    [else
     (define n (min (string-length line) (vector-length row)))
     (let loop ([i 0] [acc '()])
       (cond
         [(>= i n) (reverse acc)]
         [(not (vector-ref row i)) (loop (add1 i) acc)]
         [else
          (define f (vector-ref row i))
          (define j
            (let next ([j (add1 i)])
              (if (and (< j n) (equal? (vector-ref row j) f))
                  (next (add1 j))
                  j)))
          (define r (bval:range (bval:point ln i) (bval:point ln j)))
          (loop j (cons (list r f) acc))]))]))

(define (apply-doc-faces! b doc)
  (define lines (doc-lines doc))
  (define rows (doc-faces doc))
  (define runs
    (append*
     (for/list ([line (in-list lines)] [row (in-list rows)] [ln (in-naturals)])
       (row->face-runs line row ln))))
  (when (pair? runs)
    (bc:buffer-face-range-batch! b runs)))

;;; ════════════════ core buffer / view 缓存 ════════════════

(define (ensure-buffer! world did state)
  ;; -> (values state' buffer | #f)
  (define doc (q-doc world did))
  (cond
    [(not doc) (values state #f)]
    [else
     (define ver (doc-version doc))
     (define old-ver (hash-ref (render-state-doc-versions state) did #f))
     (define old-b (hash-ref (render-state-buffers state) did #f))
     (define b
       (cond
         [(and old-b (equal? old-ver ver)) old-b]
         [else
          (define b* (or old-b (bc:make-buffer "" (doc-name doc))))
          ;; 纯 doc version 变了：整文档重装 + 重新铺 face。
          (bc:buffer-set-document! b* (doc-text doc))
          (bc:buffer-set-name! b* (doc-name doc))
          (apply-doc-faces! b* doc)
          b*]))
     (bc:buffer-set-readonly-flag! b (doc-readonly? doc))
     (values
      (struct-copy render-state state
                   [doc-versions (hash-set (render-state-doc-versions state) did ver)]
                   [buffers (hash-set (render-state-buffers state) did b)])
      b)]))

(define (ensure-core-view! state did vid pure-view)
  ;; -> (values state' core-view)
  (define b (hash-ref (render-state-buffers state) did))
  (define old (hash-ref (render-state-views state) vid #f))
  (cond
    [(and old (eq? (bv:view-buffer old) b))
     (values state old)]
    [else
     (define vp (view-viewport pure-view))
     (define cv
       (bv:buffer-add-view! b
                            (max 1 (viewport-width vp))
                            (max 1 (viewport-height vp))
                            #:mode (viewport-mode vp)
                            #:line-numbers? (viewport-line-numbers? vp)
                            #:selections (view-selections pure-view)))
     (values (struct-copy render-state state
                          [views (hash-set (render-state-views state) vid cv)])
             cv)]))

(define (configure-core-view! cv pure-view)
  (define vp (view-viewport pure-view))
  (bv:view-set-mode! cv (viewport-mode vp))
  (unless (equal? (and (bv:view-line-numbers? cv) #t)
                  (and (viewport-line-numbers? vp) #t))
    (bv:view-toggle-line-numbers! cv))
  (case (viewport-mode vp)
    [(wrap)
     (bv:view-scroll-to-point! cv (bval:point (viewport-top-line vp)
                                              (viewport-left-column vp)))]
    [else
     (bv:view-scroll-to-line! cv (viewport-top-line vp))
     (bv:view-scroll-to-column! cv (viewport-left-column vp))])
  (bv:view-set-selections! cv (view-selections pure-view) #:ensure? #f))

;;; ════════════════ world -> panels -> patch ════════════════

(define (collect-needed-vids world layout overlays)
  (define pane-vids
    (for/list ([pid (in-list (layout-visible-pane-ids layout))])
      (define pane (q-layout-pane world pid))
      (and pane (pane-active pane))))
  (define overlay-vids
    (for/list ([ov (in-list overlays)])
      (editor-overlay-view-id ov)))
  (remove-duplicates
   (filter (lambda (vid) (and vid (q-view world vid))) 
           (append pane-vids overlay-vids))))

(define (sync-buffers+views world state vids)
  ;; 先确保所有涉及 doc/buffer 都在，再挂/复用 core view。
  (define dids
    (remove-duplicates
     (filter values (map (lambda (vid) (q-view-doc-id world vid)) vids))))
  (define state1
    (for/fold ([st state]) ([did (in-list dids)])
      (define-values (st* _b) (ensure-buffer! world did st))
      st*))
  (define state2
    (for/fold ([st state1]) ([vid (in-list vids)])
      (define pv (q-view world vid))
      (define did (and pv (q-view-doc-id world vid)))
      (cond
        [(not (and did (hash-ref (render-state-buffers st) did #f)))
         st]
        [else
         (define-values (st* _cv) (ensure-core-view! st did vid pv))
         st*])))
  state2)

(define (prune-render-state state vids dids)
  (define vset (make-hasheq))
  (for ([vid (in-list vids)]) (hash-set! vset vid #t))
  (define dset (make-hasheq))
  (for ([did (in-list dids)]) (hash-set! dset did #t))
  (define views
    (for/fold ([h (hash)]) ([(vid cv) (in-hash (render-state-views state))]
                            #:when (hash-ref vset vid #f))
      (hash-set h vid cv)))
  (define buffers
    (for/fold ([h (hash)]) ([(did b) (in-hash (render-state-buffers state))]
                            #:when (hash-ref dset did #f))
      (hash-set h did b)))
  (define versions
    (for/fold ([h (hash)]) ([(did v) (in-hash (render-state-doc-versions state))]
                            #:when (hash-ref dset did #f))
      (hash-set h did v)))
  (struct-copy render-state state
               [doc-versions versions] [buffers buffers] [views views]))

(define (overlay->panel state ov)
  (define vid (editor-overlay-view-id ov))
  (define cv (and vid (hash-ref (render-state-views state) vid #f)))
  (and cv
       (bp:make-panel cv
                      (editor-overlay-rect ov)
                      (editor-overlay-borders ov)
                      #:deep (editor-overlay-deep ov)
                      #:face (editor-overlay-face ov)
                      #:weight (editor-overlay-weight ov))))

(define (world->render-frame world state [overlays '()])
  ;; -> (values state' render-pieces selection-pieces screen cold?)
  (define fr (world-frame world))
  (define layout (and fr (frame-layout fr)))
  (define scr-rect (and fr (frame-screen fr)))
  (cond
    [(or (not layout) (not scr-rect))
     (define s (br:render-display '() #f 80 24))
     (values state '() '() s #t)]
    [else
     (define vids (collect-needed-vids world layout overlays))
     (define dids
       (remove-duplicates
        (filter values (map (lambda (vid) (q-view-doc-id world vid)) vids))))
     (define state1 (sync-buffers+views world state vids))
     (define state2 (prune-render-state state1 vids dids))
     (define view-object
       (lambda (vid)
         (and vid (hash-ref (render-state-views state2) vid #f))))
     (define base-panels
       (layout->render-panels layout scr-rect
                              #:view-object view-object
                              #:focus-pane (frame-focus-pane-id fr)))
     (define overlay-panels
       (filter values (for/list ([ov (in-list overlays)]) (overlay->panel state2 ov))))
     (define panels (append base-panels overlay-panels))
     ;; 先把 panel 内容尺寸落到 core view，再按纯 view 配置选区 / 滚动。
     (bp:panels-sync! panels)
     (for ([vid (in-list vids)])
       (define pv (q-view world vid))
       (define cv (and vid (hash-ref (render-state-views state2) vid #f)))
       (when (and pv cv) (configure-core-view! cv pv)))
     (define focus-vid (q-focus-view-id world))
     (define focus-view (and focus-vid (hash-ref (render-state-views state2) focus-vid #f)))
     (define old-cache (render-state-core-cache state2))
     (define old-screen (and old-cache (br:render-cache-screen old-cache)))
     (define dims-changed?
       (and old-screen
            (or (not (= (br:screen-width old-screen) (rect-w scr-rect)))
                (not (= (br:screen-height old-screen) (rect-h scr-rect))))))
     ;; 尺寸变化时重置 core cache：冷路径会产出当前屏的全量可见格，shell 先 clear。
     (define cold? (or (not old-cache) dims-changed?))
     (define base-cache (if dims-changed? #f old-cache))
     (define-values (new-cache render selection)
       (br:render-display-patch panels focus-view
                                (rect-w scr-rect) (rect-h scr-rect)
                                base-cache))
     (define new-screen (br:render-cache-screen new-cache))
     (define state3 (struct-copy render-state state2 [core-cache new-cache]))
     (values state3 render selection new-screen cold?)]))

(define (world->core-screen world)
  (define-values (_state _render _selection screen _cold?)
    (world->render-frame world empty-render-state '()))
  screen)
