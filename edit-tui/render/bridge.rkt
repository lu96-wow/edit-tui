#lang racket

;;; edit-tui/render/bridge.rkt —— 纯 world -> core render 值，壳内可增量缓存
;;;
;;; 语义状态仍是纯 world。这里只物化 core buffer/view/panel 供 core 渲染使用：
;;;   · render-state 由 shell 持有（不接入 world / 不参与持久化）；
;;;   · 纯 doc version 变化时同步 core buffer 内容；未变化时复用对象；
;;;   · 插件 overlay 作为额外 core panel 叠加；
;;;   · core render-display-patch 输出格级 render / selection pieces。
;;;
;;; 不变量：这个缓存只影响渲染性能，丢弃后从 world 重算应得到相同 screen。

(require (except-in racket/list range)
         racket/match
         "../core/api.rkt"
         "../core/layout/api.rkt"
         "../core/pane/api.rkt"
         "../core/projection/api.rkt"
         "../core/model/query.rkt"
         "../core/model/world.rkt"
         "../core/model/doc.rkt"
         "../core/model/view.rkt"
         "../core/model/frame.rkt"
         (only-in "../../core/api/track.rkt" track-ref track-length)
         (only-in "../core/model/overlay.rkt" editor-overlay-view-id editor-overlay-rect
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
  (doc-versions ; did -> (cons text-rev face-rev)
   text-tracks  ; did -> 上次同步的纯 text track（用于行的范围替换）
   face-tracks  ; did -> 上次同步的纯 face track（用于只更新 dirty face 行）
   buffers      ; did -> core buffer
   views        ; vid -> core view
   core-cache)  ; core render-display-patch 的 cache
  #:transparent)

(define empty-render-state (render-state (hash) (hash) (hash) (hash) (hash) #f))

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

(define (face-track-row ft i)
  (and ft
       (< i (track-length ft))
       (track-ref ft i)))

(define (apply-doc-faces! b doc)
  (define ft (doc-face-track doc))
  (cond
    [(not ft) (void)]
    [else
     (define lines (doc-lines doc))
     (define n (min (length lines) (track-length ft)))
     (define runs
       (append*
        (for/list ([ln (in-range n)])
          (row->face-runs (list-ref lines ln) (track-ref ft ln) ln))))
     (when (pair? runs)
       (bc:buffer-face-range-batch! b runs))]))

;; 只同步内容发生变化的 face 行；旧/新 track 共享未变行。
(define (apply-doc-face-changes! b doc old-face-track)
  (define new-face-track (doc-face-track doc))
  (cond
    [(and (not old-face-track) (not new-face-track)) (void)]
    [(not old-face-track)
     ;; 旧的是惰性全默认，新的是真轨：只需铺非默认行。
     (apply-doc-faces! b doc)]
    [(not new-face-track)
     ;; 回到全默认：整 buffer 惰性清空。
     (bc:buffer-face-all! b #f)]
    [else
     (define lines (doc-lines doc))
     (define n (length lines))
     (define dirty-lines
       (for/list ([i (in-range n)]
                  #:do [(define old-row (face-track-row old-face-track i))
                        (define new-row (face-track-row new-face-track i))]
                  #:when (not (equal? old-row new-row)))
         (list i (list-ref lines i) new-row)))
     (for ([entry (in-list dirty-lines)])
       (bc:buffer-face-line! b (car entry) #f))
     (define runs
       (append*
        (for/list ([entry (in-list dirty-lines)])
          (match-define (list i line row) entry)
          (row->face-runs line row i))))
     (when (pair? runs)
       (bc:buffer-face-range-batch! b runs))]))

;;; ════════════════ core buffer / view 缓存 ════════════════

(define (line-same? a b)
  (or (eq? a b)
      (and (string? a) (string? b) (string=? a b))))

;; -> #f | (values prefix old-end new-end)
(define (track-diff-lines old-track new-track)
  (define ol (track-length old-track))
  (define nl (track-length new-track))
  (define p
    (let loop ([i 0])
      (cond
        [(and (< i ol) (< i nl)
              (line-same? (track-ref old-track i) (track-ref new-track i)))
         (loop (add1 i))]
        [else i])))
  (define max-s (min (- ol p) (- nl p)))
  (define s
    (let loop ([i 0])
      (cond
        [(>= i max-s) i]
        [(line-same? (track-ref old-track (- ol 1 i))
                     (track-ref new-track (- nl 1 i)))
         (loop (add1 i))]
        [else i])))
  (define old-end (- ol s))
  (define new-end (- nl s))
  (cond
    [(and (= p ol) (= p nl)) #f]
    [else (list p old-end new-end)]))

(define (track-slice-lines t s e)
  (for/list ([i (in-range s e)]) (track-ref t i)))

(define (replace-doc-block! b old-track new-track)
  ;; 只替换变化的整行块；保留 core buffer 对象与其 history-disabled 状态。
  (define diff (track-diff-lines old-track new-track))
  (cond
    [(not diff) #t]
    [else
     (define p (car diff))
     (define old-end (cadr diff))
     (define new-end (caddr diff))
     (define ol (track-length old-track))
     (define new-block (track-slice-lines new-track p new-end))
     (define new-text (string-join new-block "\n"))
     (define last-line-len (string-length (track-ref old-track (sub1 ol))))
     (define-values (start-pt end-pt replacement)
       (cond
         ;; 替换 / 删除非空旧行块 [p, old-end)
         [(> old-end p)
          (cond
            ;; 块一直延伸到文档末尾
            [(= old-end ol)
             (define prev-len
               (if (zero? p)
                   0
                   (string-length (track-ref old-track (sub1 p)))))
             (define start
               (if (zero? p)
                   (bval:point 0 0)
                   (bval:point (sub1 p) prev-len)))
             (define end (bval:point (sub1 ol) last-line-len))
             (define repl
               (cond
                 [(null? new-block) ""]
                 [(zero? p) new-text]
                 [else (string-append "\n" new-text)]))
             (values start end repl)]
            ;; 块后面还有行：范围到下一行行首（包含旧块尾随换行）
            [else
             (define start (bval:point p 0))
             (define end (bval:point old-end 0))
             (define repl
               (if (null? new-block)
                   ""
                   (string-append new-text "\n")))
             (values start end repl)])]
         ;; 纯插入
         [else
          (cond
            [(null? new-block) (values (bval:point p 0) (bval:point p 0) "")]
            [(= p ol)
             ;; 在文档末尾追加新行：即使旧文档只有一行空串，也必须写入 "\n"
             ;; 才能让 core buffer 的行数和新 track 对齐。
             (define start (bval:point (sub1 ol) last-line-len))
             (define repl (string-append "\n" new-text))
             (values start start repl)]
            [else
             (define pt (bval:point p 0))
             (values pt pt (string-append new-text "\n"))])]))
     (bc:buffer-replace-range! b (bval:range start-pt end-pt)
                               replacement #:ensure? #f)
     #t]))

(define (ensure-buffer! world did state)
  ;; -> (values state' buffer | #f)
  (define doc (q-doc world did))
  (cond
    [(not doc) (values state #f)]
    [else
     (define text-rev (doc-content-version doc))
     (define face-rev (doc-face-version doc))
     (define meta (cons text-rev face-rev))
     (define old-meta (hash-ref (render-state-doc-versions state) did #f))
     (define old-b (hash-ref (render-state-buffers state) did #f))
     (define old-face (hash-ref (render-state-face-tracks state) did #f))
     (define old-text (hash-ref (render-state-text-tracks state) did #f))
     (define b
       (cond
         [(and old-b (equal? old-meta meta)) old-b]
         [(not old-b)
          (define b* (bc:make-buffer "" (doc-name doc) #:history? #f))
          (bc:buffer-set-document! b* (doc-text doc))
          (bc:buffer-set-name! b* (doc-name doc))
          (apply-doc-faces! b* doc)
          b*]
         [(not (equal? (car old-meta) text-rev))
          ;; 文本变了：有旧 track 时按行块范围替换，否则退回整文档重装。
          (cond
            [(and old-text (replace-doc-block! old-b old-text (doc-text-track doc)))
             (bc:buffer-set-name! old-b (doc-name doc))
             (apply-doc-face-changes! old-b doc old-face)
             old-b]
            [else
             (bc:buffer-set-document! old-b (doc-text doc))
             (bc:buffer-set-name! old-b (doc-name doc))
             (apply-doc-faces! old-b doc)
             old-b])]
         [else
          ;; 文本未变、只有 face 变化：按行同步 dirty face。
          (apply-doc-face-changes! old-b doc old-face)
          old-b]))
     (bc:buffer-set-readonly-flag! b (doc-readonly? doc))
     (values
      (struct-copy render-state state
                   [doc-versions (hash-set (render-state-doc-versions state) did meta)]
                   [text-tracks (hash-set (render-state-text-tracks state) did
                                          (doc-text-track doc))]
                   [face-tracks (hash-set (render-state-face-tracks state) did
                                          (doc-face-track doc))]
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

(define (restrict-hash h keep-key?)
  (for/hash ([(k v) (in-hash h)]
             #:when (keep-key? k))
    (values k v)))

(define (prune-render-state state vids dids)
  (define (keep-vid? vid) (and (member vid vids) #t))
  (define (keep-did? did) (and (member did dids) #t))
  (struct-copy render-state state
               [doc-versions (restrict-hash (render-state-doc-versions state) keep-did?)]
               [text-tracks (restrict-hash (render-state-text-tracks state) keep-did?)]
               [face-tracks (restrict-hash (render-state-face-tracks state) keep-did?)]
               [buffers (restrict-hash (render-state-buffers state) keep-did?)]
               [views (restrict-hash (render-state-views state) keep-vid?)]))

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
