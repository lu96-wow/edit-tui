#lang racket

;;; rebuild/edit-tui/model/world.rkt —— 完整纯 world + S-expr codec
;;;
;;; world 是全部语义状态的唯一真相：
;;;   store     : docs / views / id + version 分配器
;;;   resources : 已打开文件元数据
;;;   frame     : layout / areas / screen / 配置
;;;   session   : modal / pointer / find / jobs / errors / pending-ops / flags
;;;   plugins   : plugin-id -> 可序列化纯状态
;;;   analysis  : sources / workspace 可重建纯切片
;;;   render-cache : 纯缓存（可 #f）
;;;
;;; 所有公开值都有 ->sexpr / sexpr->；world 内禁止 procedure / box / thread / port。

(require (except-in racket/list range)
         racket/string
         "../core/api.rkt"
         "../core/layout/api.rkt"
         "../core/pane/api.rkt"
         (only-in "../core/pane/model.rkt" restore)
         "../core/face/api.rkt"
         "../core/job/api.rkt"
         "doc.rkt"
         "view.rkt"
         "store.rkt"
         "resource.rkt"
         "session.rkt"
         "frame.rkt"
         "../lang/racket/parse/codec.rkt")

(provide (struct-out world)
         make-world
         world-store
         world-resources
         world-workspace-root
         world-frame
         world-session
         world-plugins
         world-analysis
         world-render-cache
         world-with-store
         world-with-resources
         world-with-workspace-root
         world-with-frame
         world-with-session
         world-with-plugins
         world-with-analysis
         world-with-render-cache
         world-update-store
         world-update-frame
         world-update-session
         world-plugin-state
         world-set-plugin-state
         world-update-plugin-state
         world->sexpr
         sexpr->world
         sexpr->doc
         doc->sexpr
         view->sexpr
         sexpr->view
         frame->sexpr
         sexpr->frame
         face->sexpr
         sexpr->face)

(struct world
  (store resources workspace-root frame session plugins analysis render-cache)
  #:transparent)

(define (make-world #:store [store empty-store]
                    #:resources [resources empty-resources]
                    #:workspace-root [workspace-root (current-directory)]
                    #:frame [frame #f]
                    #:session [session (make-session)]
                    #:plugins [plugins (hash)]
                    #:analysis [analysis (hash 'sources #f 'workspace #f)]
                    #:render-cache [render-cache #f])
  (world store resources workspace-root frame session plugins analysis render-cache))

(define (world-with-store w st) (struct-copy world w [store st]))
(define (world-with-resources w r) (struct-copy world w [resources r]))
(define (world-with-workspace-root w p) (struct-copy world w [workspace-root p]))
(define (world-with-frame w f) (struct-copy world w [frame f]))
(define (world-with-session w s) (struct-copy world w [session s]))
(define (world-with-plugins w p) (struct-copy world w [plugins p]))
(define (world-with-analysis w a) (struct-copy world w [analysis a]))
(define (world-with-render-cache w c) (struct-copy world w [render-cache c]))

(define (world-update-store w f)
  (define-values (st* x) (f (world-store w)))
  (values (world-with-store w st*) x))

(define (world-update-frame w f)
  (define-values (fr* x) (f (world-frame w)))
  (values (world-with-frame w fr*) x))

(define (world-update-session w f)
  (define-values (s* x) (f (world-session w)))
  (values (world-with-session w s*) x))

(define (world-plugin-state w id)
  (hash-ref (world-plugins w) id #f))

(define (world-set-plugin-state w id value)
  (world-with-plugins w (hash-set (world-plugins w) id value)))

(define (world-update-plugin-state w id f)
  (define old (world-plugin-state w id))
  (world-set-plugin-state w id (f old)))

;;; ════════════════ 值 codec ════════════════

(define (point->sexpr p) (list (point-line p) (point-column p)))
(define (sexpr->point x)
  (if (and (list? x) (= (length x) 2)
           (exact-nonnegative-integer? (car x))
           (exact-nonnegative-integer? (cadr x)))
      (point (car x) (cadr x))
      (point 0 0)))

(define (range->sexpr r)
  (define r* (range-normalize r))
  (list (point->sexpr (range-start r*)) (point->sexpr (range-end r*))))
(define (sexpr->range x)
  (if (and (list? x) (= (length x) 2))
      (range (sexpr->point (car x)) (sexpr->point (cadr x)))
      (range (point 0 0) (point 0 0))))

(define (selection->sexpr s)
  (list (point->sexpr (selection-anchor s))
        (point->sexpr (selection-head s))))
(define (sexpr->selection x)
  (if (and (list? x) (= (length x) 2))
      (selection (sexpr->point (car x)) (sexpr->point (cadr x)))
      (caret (point 0 0))))

(define (selections->sexpr ss)
  (list 'selections
        (selections-primary-index ss)
        (for/list ([s (in-list (selections-items ss))])
          (selection->sexpr s))))
(define (sexpr->selections x)
  (if (and (list? x) (= (length x) 3) (eq? (car x) 'selections))
      (let* ([idx (cadr x)]
             [items (for/list ([s (in-list (caddr x))]) (sexpr->selection s))])
        (if (null? items)
            (selections-one (caret (point 0 0)))
            (selections-of items (if (exact-nonnegative-integer? idx) idx 0))))
      (selections-one (caret (point 0 0)))))

(define (rect->sexpr r)
  (list (rect-x r) (rect-y r) (rect-w r) (rect-h r)))
(define (sexpr->rect x)
  (if (and (list? x) (= (length x) 4)
           (andmap exact-nonnegative-integer? x))
      (apply rect x)
      #f))

(define (face->sexpr f)
  (cond
    [(not f) #f]
    [(symbol? f) f]
    [(face? f) (list 'face (face-fg f) (face-bg f) (face-attrs f))]
    [else f]))

(define (sexpr->face x)
  (cond
    [(not x) #f]
    [(symbol? x) x]
    [(and (list? x) (= (length x) 4) (eq? (car x) 'face))
     (face (cadr x) (caddr x) (cadddr x))]
    [else x]))

(define (face-row->sexpr row)
  (cond
    [(not row) #f]
    [(vector? row) (for/list ([f (in-vector row)]) (face->sexpr f))]
    [(list? row) (for/list ([f (in-list row)]) (face->sexpr f))]
    [else #f]))

(define (sexpr->face-row row line)
  (cond
    [(not row) #f]
    [(list? row)
     (define n (string-length line))
     (define v (make-vector n #f))
     (for ([i (in-range (min n (length row)))])
       (vector-set! v i (sexpr->face (list-ref row i))))
     v]
    [else #f]))

;;; ════════════════ doc / history codec ════════════════

(define (snapshot->sexpr s)
  (list 'snapshot
        (snapshot-lines s)
        (for/list ([r (in-list (snapshot-faces s))]) (face-row->sexpr r))))

(define (sexpr->snapshot x)
  (if (and (list? x) (= (length x) 3) (eq? (car x) 'snapshot))
      (let* ([lines (if (list? (cadr x)) (cadr x) '(""))]
             [faces (for/list ([r (in-list (caddr x))] [ln (in-list lines)])
                      (sexpr->face-row r ln))])
        (snapshot lines faces))
      (snapshot '("") '(#f))))

(define (history->sexpr h)
  (list 'history
        (for/list ([s (in-list (history-past h))]) (snapshot->sexpr s))
        (for/list ([s (in-list (history-future h))]) (snapshot->sexpr s))
        (history-limit h)
        (history-enabled? h)))

(define (sexpr->history x)
  (if (and (list? x) (= (length x) 5) (eq? (car x) 'history))
      (history (for/list ([s (in-list (cadr x))]) (sexpr->snapshot s))
               (for/list ([s (in-list (caddr x))]) (sexpr->snapshot s))
               (let ([v (cadddr x)]) (if (exact-nonnegative-integer? v) v 1000))
               (let ([v (car (cddddr x))]) (and v #t)))
      (make-history 1000 #t)))

(define (doc->sexpr d)
  `(doc
    (id . ,(doc-id d))
    (role . ,(doc-role d))
    (name . ,(doc-name d))
    (lines . ,(doc-lines d))
    (faces . ,(for/list ([r (in-list (doc-faces d))]) (face-row->sexpr r)))
    (version . ,(doc-version d))
    (history . ,(history->sexpr (doc-history d)))
    (readonly . ,(doc-readonly? d))
    (meta . ,(doc-meta d))))

(define (sexpr->doc x)
  (define (fld k [default #f])
    (let ([p (and (list? x) (assq k (cdr x)))])
      (if p (cdr p) default)))
  (define id (fld 'id 0))
  (define role (let ([r (fld 'role 'user)]) (if (memq r '(user derived projection system)) r 'user)))
  (define name (let ([n (fld 'name "")]) (if (string? n) n "")))
  (define lines (let ([v (fld 'lines '(""))]) (if (and (list? v) (pair? v)) v '(""))))
  (define faces (for/list ([r (in-list (fld 'faces '()))] [ln (in-list lines)])
                  (sexpr->face-row r ln)))
  (define version (let ([v (fld 'version 0)]) (if (exact-nonnegative-integer? v) v 0)))
  (define h (sexpr->history (fld 'history '())))
  (define ro (and (fld 'readonly #f) #t))
  (define meta (let ([v (fld 'meta '())]) (if (list? v) v '())))
  (doc id role name lines
       (append faces (make-list (max 0 (- (length lines) (length faces))) #f))
       version h ro meta))

;;; ════════════════ view / store codec ════════════════

(define (viewport->sexpr vp)
  (list 'viewport
        (viewport-top-line vp) (viewport-left-column vp)
        (viewport-width vp) (viewport-height vp)
        (viewport-mode vp) (viewport-line-numbers? vp)))

(define (sexpr->viewport x)
  (if (and (list? x) (= (length x) 7) (eq? (car x) 'viewport))
      (viewport (cadr x) (caddr x) (cadddr x)
                (car (cddddr x))
                (let ([v (list-ref x 5)]) (if (memq v '(clip wrap)) v 'clip))
                (and (list-ref x 6) #t))
      (make-viewport)))

(define (view->sexpr v)
  `(view
    (id . ,(view-id v))
    (doc . ,(view-doc v))
    (selections . ,(selections->sexpr (view-selections v)))
    (viewport . ,(viewport->sexpr (view-viewport v)))))

(define (sexpr->view x)
  (define (fld k [default #f])
    (let ([p (and (list? x) (assq k (cdr x)))])
      (if p (cdr p) default)))
  (view (fld 'id 0)
        (fld 'doc 0)
        (sexpr->selections (fld 'selections #f))
        (sexpr->viewport (fld 'viewport #f))))

(define (store->sexpr st)
  `(store
    (next-doc . ,(store-next-doc st))
    (next-view . ,(store-next-view st))
    (next-version . ,(store-next-version st))
    (docs . ,(for/list ([id (in-list (store-doc-ids st))])
               (doc->sexpr (store-doc st id))))
    (views . ,(for/list ([id (in-list (store-view-ids st))])
                (view->sexpr (store-view st id))))))

(define (sexpr->store x)
  (define (fld k [default #f])
    (let ([p (and (list? x) (assq k (cdr x)))])
      (if p (cdr p) default)))
  (define docs
    (for/hash ([d (in-list (fld 'docs '()))])
      (define d* (sexpr->doc d))
      (values (doc-id d*) d*)))
  (define views
    (for/hash ([v (in-list (fld 'views '()))])
      (define v* (sexpr->view v))
      (values (view-id v*) v*)))
  (store (fld 'next-doc 1) (fld 'next-view 1) (fld 'next-version 1)
         docs views))

;;; ════════════════ resource codec ════════════════

(define (resource->sexpr r)
  `(resource
    (id . ,(resource-id r))
    (doc-id . ,(resource-doc-id r))
    (path . ,(resource-path r))
    (name . ,(resource-name r))
    (mode . ,(resource-mode r))
    (command-stack . ,(resource-command-stack r))
    (saved-version . ,(resource-saved-version r))))

(define (sexpr->resource x)
  (define (fld k [default #f])
    (let ([p (and (list? x) (assq k (cdr x)))])
      (if p (cdr p) default)))
  (make-resource (fld 'id 0) (fld 'doc-id 0)
                 (fld 'path #f) (fld 'name "") (fld 'mode 'text)
                 (fld 'saved-version #f)
                 #:command-stack (fld 'command-stack #f)))

(define (resources->sexpr rs)
  `(resources
    ,@(for/list ([r (in-list (resources-list rs))]) (resource->sexpr r))))

(define (sexpr->resources x)
  (if (and (list? x) (eq? (car x) 'resources))
      (for/fold ([rs empty-resources]) ([r (in-list (cdr x))])
        (resources-add rs (sexpr->resource r)))
      empty-resources))

;;; ════════════════ frame / layout / pane codec ════════════════

(define (restore->sexpr r)
  (and r
       `(restore
         (rect . ,(rect->sexpr (restore-rect r)))
         (parent-rect . ,(rect->sexpr (restore-parent-rect r))))))

(define (sexpr->restore x)
  (define (fld k [default #f])
    (let ([p (and (list? x) (assq k (cdr x)))])
      (if p (cdr p) default)))
  (define r (sexpr->rect (fld 'rect #f)))
  (define pr (sexpr->rect (fld 'parent-rect #f)))
  (and r pr (restore r pr)))

(define (pane->sexpr p)
  `(pane
    (id . ,(pane-id p))
    (kind . ,(pane-kind p))
    (views . ,(pane-views p))
    (active . ,(pane-active p))
    (fixed-w . ,(pane-fixed-w p))
    (fixed-h . ,(pane-fixed-h p))
    (hidden? . ,(pane-hidden? p))
    (restore . ,(restore->sexpr (pane-restore p)))
    (borders . ,(pane-borders p))
    (face . ,(pane-face p))
    (weight . ,(pane-weight p))))

(define (sexpr->pane x)
  (define (fld k [default #f])
    (let ([p (and (list? x) (assq k (cdr x)))])
      (if p (cdr p) default)))
  (make-pane (fld 'id 0) (let ([k (fld 'kind 'editor)]) (if (symbol? k) k 'editor))
             #:views (let ([v (fld 'views '())]) (if (list? v) v '()))
             #:active (fld 'active #f)
             #:fixed-w (let ([v (fld 'fixed-w #f)]) (and (exact-nonnegative-integer? v) v))
             #:fixed-h (let ([v (fld 'fixed-h #f)]) (and (exact-nonnegative-integer? v) v))
             #:hidden? (and (fld 'hidden? #f) #t)
             #:restore (sexpr->restore (fld 'restore #f))
             #:borders (let ([v (fld 'borders '())]) (if (list? v) v '()))
             #:face (fld 'face 'window-border)
             #:weight (let ([v (fld 'weight 0)]) (if (number? v) v 0))))

(define (node->sexpr n)
  (cond
    [(not n) #f]
    [(leaf? n) `(leaf ,(leaf-pane-id n))]
    [else
     `(split ,(split-id n) ,(split-axis n)
             ,(node->sexpr (split-left n))
             ,(node->sexpr (split-right n))
             ,(split-ratio n))]))

(define (sexpr->node x)
  (cond
    [(and (list? x) (= (length x) 2) (eq? (car x) 'leaf))
     (make-leaf (cadr x))]
    [(and (list? x) (= (length x) 6) (eq? (car x) 'split))
     (split (cadr x) (caddr x)
            (sexpr->node (list-ref x 3))
            (sexpr->node (list-ref x 4))
            (list-ref x 5))]
    [else #f]))

(define (layout->sexpr l)
  (and l
       `(layout
         (root . ,(node->sexpr (layout-root l)))
         (panes . ,(for/list ([pid (in-list (sort (layout-pane-ids l)
                                                  string<? #:key (lambda (x) (format "~a" x))))])
                     (pane->sexpr (layout-pane l pid))))
         (focus . ,(layout-focus l))
         (next-split-id . ,(layout-next-split-id l)))))

(define (sexpr->layout x)
  (define (fld k [default #f])
    (let ([p (and (list? x) (assq k (cdr x)))])
      (if p (cdr p) default)))
  (define root (sexpr->node (fld 'root #f)))
  (define panes
    (for/hash ([p (in-list (fld 'panes '()))])
      (define p* (sexpr->pane p))
      (values (pane-id p*) p*)))
  (and root
       (make-layout #:root root
                    #:panes panes
                    #:focus (fld 'focus #f)
                    #:next-split-id (let ([v (fld 'next-split-id 0)])
                                      (if (exact-nonnegative-integer? v) v 0)))))

(define (pane-rule->sexpr r)
  `(pane-rule
    (splittable? . ,(pane-rule-splittable? r))
    (hideable? . ,(pane-rule-hideable? r))
    (deletable? . ,(pane-rule-deletable? r))
    (focusable? . ,(pane-rule-focusable? r))
    (min-w . ,(pane-rule-min-w r))
    (max-w . ,(pane-rule-max-w r))
    (min-h . ,(pane-rule-min-h r))
    (max-h . ,(pane-rule-max-h r))))

(define (sexpr->pane-rule x)
  (define (fld k [default #f])
    (let ([p (and (list? x) (assq k (cdr x)))])
      (if p (cdr p) default)))
  (make-pane-rule #:splittable? (fld 'splittable? #f)
                  #:hideable? (fld 'hideable? #f)
                  #:deletable? (fld 'deletable? #t)
                  #:focusable? (fld 'focusable? #t)
                  #:min-w (let ([v (fld 'min-w 0)]) (if (exact-nonnegative-integer? v) v 0))
                  #:max-w (let ([v (fld 'max-w #f)]) (and (exact-nonnegative-integer? v) v))
                  #:min-h (let ([v (fld 'min-h 0)]) (if (exact-nonnegative-integer? v) v 0))
                  #:max-h (let ([v (fld 'max-h #f)]) (and (exact-nonnegative-integer? v) v))))

(define (layout-config->sexpr c)
  `(layout-config
    (rules . ,(for/list ([(k v) (in-hash (layout-config-rules c))])
                (cons k (pane-rule->sexpr v))))
    (default . ,(pane-rule->sexpr (layout-config-default-rule c)))))

(define (sexpr->layout-config x)
  (define (fld k [default #f])
    (let ([p (and (list? x) (assq k (cdr x)))])
      (if p (cdr p) default)))
  (define rules
    (for/hash ([kv (in-list (fld 'rules '()))])
      (values (car kv) (sexpr->pane-rule (cdr kv)))))
  (make-layout-config #:rules rules
                      #:default (sexpr->pane-rule (fld 'default (pane-rule->sexpr default-pane-rule)))))

(define (area->sexpr a)
  `(editor-area
    (layout . ,(layout->sexpr (editor-area-layout a)))
    (focus . ,(editor-area-focus a))))

(define (sexpr->area x)
  (define (fld k [default #f])
    (let ([p (and (list? x) (assq k (cdr x)))])
      (if p (cdr p) default)))
  (define l (sexpr->layout (fld 'layout #f)))
  (and l (editor-area l (fld 'focus #f))))

(define (frame->sexpr f)
  `(frame
    (layout . ,(layout->sexpr (frame-layout f)))
    (areas . ,(for/list ([(aid a) (in-hash (frame-areas f))])
                (cons aid (area->sexpr a))))
    (current-area . ,(frame-current-area f))
    (area-slot . ,(let ([s (frame-area-slot f)])
                    (and s `((parent . ,(area-slot-parent-id s))
                             (side . ,(area-slot-side s))))))
    (layout-config . ,(layout-config->sexpr (frame-layout-config f)))
    (view-scopes . ,(for/list ([(k v) (in-hash (frame-view-scopes f))])
                      (cons k v)))
    (screen . ,(rect->sexpr (frame-screen f)))
    (next-pane-id . ,(frame-next-pane-id f))))

(define (sexpr->frame x)
  (define (fld k [default #f])
    (let ([p (and (list? x) (assq k (cdr x)))])
      (if p (cdr p) default)))
  (define l (sexpr->layout (fld 'layout #f)))
  (define areas
    (for/hash ([kv (in-list (fld 'areas '()))])
      (values (car kv) (sexpr->area (cdr kv)))))
  (define slot-data (fld 'area-slot #f))
  (define slot
    (and slot-data
         (let ([parent (let ([p (assq 'parent slot-data)]) (and p (cdr p)))])
           (let ([side (let ([p (assq 'side slot-data)]) (and p (cdr p)))])
             (and (memq side '(left right root)) (area-slot parent side))))))
  (define scopes
    (for/hash ([kv (in-list (fld 'view-scopes '()))])
      (values (car kv) (cdr kv))))
  (make-frame #:layout l
              #:areas areas
              #:current-area (fld 'current-area 1)
              #:area-slot slot
              #:layout-config (sexpr->layout-config (fld 'layout-config (layout-config->sexpr empty-layout-config)))
              #:view-scopes scopes
              #:screen (or (sexpr->rect (fld 'screen #f)) (rect 0 0 80 24))
              #:next-pane-id (let ([v (fld 'next-pane-id 100)])
                               (if (exact-nonnegative-integer? v) v 100))))

;;; ════════════════ session codec ════════════════

(define (input-state->sexpr in)
  (and in
       `(input-state
         (active? . ,(input-state-active? in))
         (pane-id . ,(input-state-pane-id in))
         (input-view . ,(input-state-input-view in))
         (status-view . ,(input-state-status-view in))
         (kind . ,(input-state-kind in))
         (prompt . ,(input-state-prompt in))
         (text . ,(input-state-text in))
         (cursor . ,(input-state-cursor in))
         (prev-focus . ,(input-state-prev-focus in))
         (context . ,(input-state-context in)))))

(define (sexpr->input-state x)
  (and x
       (let ([fld (lambda (k [default #f])
                    (let ([p (and (list? x) (assq k (cdr x)))])
                      (if p (cdr p) default)))])
         (input-state (and (fld 'active? #f) #t)
                      (fld 'pane-id 'status)
                      (fld 'input-view 5)
                      (fld 'status-view 2)
                      (fld 'kind #f)
                      (let ([v (fld 'prompt "")]) (if (string? v) v ""))
                      (let ([v (fld 'text "")]) (if (string? v) v ""))
                      (let ([v (fld 'cursor 0)]) (if (exact-nonnegative-integer? v) v 0))
                      (fld 'prev-focus #f)
                      (fld 'context #f)))))

(define (find-state->sexpr fs)
  (and fs
       `(find-state
         (query . ,(find-state-query fs))
         (target-vid . ,(find-state-target-vid fs))
         (target-version . ,(find-state-target-version fs))
         (matches . ,(for/list ([r (in-list (find-state-matches fs))]) (range->sexpr r)))
         (index . ,(find-state-index fs)))))

(define (sexpr->find-state x)
  (and x
       (let ([fld (lambda (k [default #f])
                    (let ([p (and (list? x) (assq k (cdr x)))])
                      (if p (cdr p) default)))])
         (find-state (let ([v (fld 'query "")]) (if (string? v) v ""))
                     (fld 'target-vid #f)
                     (fld 'target-version #f)
                     (for/list ([r (in-list (fld 'matches '()))]) (sexpr->range r))
                     (let ([v (fld 'index 0)]) (if (exact-nonnegative-integer? v) v 0))))))

(define (job->sexpr j)
  `(job (id . ,(job-id j)) (kind . ,(job-kind j))
        (payload . ,(job-payload j)) (tag . ,(job-tag j))))

(define (sexpr->job x)
  (define (fld k [default #f])
    (let ([p (and (list? x) (assq k (cdr x)))])
      (if p (cdr p) default)))
  (job (fld 'id 0) (fld 'kind #f) (fld 'payload #f) (fld 'tag #f)))

(define (job-ledger->sexpr l)
  `(job-ledger
    (next-id . ,(job-ledger-next-id l))
    (open . ,(for/list ([j (in-list (job-pending l))]) (job->sexpr j)))
    (done . ,(for/list ([(id r) (in-hash (job-ledger-done l))])
               (cons id r)))))

(define (sexpr->job-ledger x)
  (define (fld k [default #f])
    (let ([p (and (list? x) (assq k (cdr x)))])
      (if p (cdr p) default)))
  (define open-jobs (for/list ([j (in-list (fld 'open '()))]) (sexpr->job j)))
  (define done-list (fld 'done '()))
  (job-ledger (fld 'next-id 0)
              (for/hash ([j (in-list open-jobs)]) (values (job-id j) j))
              (for/hash ([kv (in-list done-list)]) (values (car kv) (cdr kv)))))

(define (session->sexpr s)
  `(session
    (pending . ,(session-pending s))
    (pending-scope . ,(session-pending-scope s))
    (quit? . ,(session-quit? s))
    (save-session? . ,(session-save-session? s))
    (flash . ,(session-flash s))
    (modal . ,(session-modal s))
    (input-seed . ,(input-state->sexpr (session-input-seed s)))
    (pointer . ,(session-pointer s))
    (find . ,(find-state->sexpr (session-find s)))
    (jobs . ,(job-ledger->sexpr (session-jobs s)))
    (errors . ,(session-errors s))
    (pending-ops . ,(for/list ([(id op) (in-hash (session-pending-ops s))])
                      (cons id op)))
    (next-req-id . ,(session-next-req-id s))
    (next-timer-id . ,(session-next-timer-id s))
    (async? . ,(session-async? s))))

(define (sexpr->session x)
  (define (fld k [default #f])
    (let ([p (and (list? x) (assq k (cdr x)))])
      (if p (cdr p) default)))
  (make-session
   #:pending (let ([v (fld 'pending '())]) (if (list? v) v '()))
   #:pending-scope (fld 'pending-scope #f)
   #:quit? (and (fld 'quit? #f) #t)
   #:save-session? (and (fld 'save-session? #t) #t)
   #:flash (let ([v (fld 'flash "")]) (if (string? v) v ""))
   #:modal (fld 'modal #f)
   #:input-seed (or (sexpr->input-state (fld 'input-seed #f)) (make-input-state))
   #:pointer (fld 'pointer #f)
   #:find (sexpr->find-state (fld 'find #f))
   #:jobs (sexpr->job-ledger (fld 'jobs (job-ledger->sexpr empty-job-ledger)))
   #:errors (let ([v (fld 'errors '())]) (if (list? v) v '()))
   #:pending-ops (for/hash ([kv (in-list (fld 'pending-ops '()))])
                   (values (car kv) (cdr kv)))
   #:next-req-id (let ([v (fld 'next-req-id 1)]) (if (exact-nonnegative-integer? v) v 1))
   #:next-timer-id (let ([v (fld 'next-timer-id 1)]) (if (exact-nonnegative-integer? v) v 1))
   #:async? (and (fld 'async? #f) #t)))

;;; ════════════════ world codec ════════════════

(define (plugins->sexpr ps)
  `(plugins
    ,@(for/list ([(id v) (in-hash ps)]
                 #:when #t)
        (list id v))))

(define (sexpr->plugins x)
  (if (and (list? x) (eq? (car x) 'plugins))
      (for/hash ([kv (in-list (cdr x))])
        (values (car kv) (cadr kv)))
      (hash)))

(define (world->sexpr w)
  `(world
    (schema . 1)
    (store . ,(store->sexpr (world-store w)))
    (resources . ,(resources->sexpr (world-resources w)))
    (workspace-root . ,(world-workspace-root w))
    (frame . ,(and (world-frame w) (frame->sexpr (world-frame w))))
    (session . ,(session->sexpr (world-session w)))
    (plugins . ,(plugins->sexpr (world-plugins w)))
    (analysis . ,(analysis-slice->alist (world-analysis w)))
    (render-cache . ,(world-render-cache w))))

(define (sexpr->world x)
  (define (fld k [default #f])
    (let ([p (and (list? x) (assq k (cdr x)))])
      (if p (cdr p) default)))
  (make-world
   #:store (sexpr->store (fld 'store empty-store))
   #:resources (sexpr->resources (fld 'resources (resources->sexpr empty-resources)))
   #:workspace-root (fld 'workspace-root (current-directory))
   #:frame (and (fld 'frame #f) (sexpr->frame (fld 'frame #f)))
   #:session (or (sexpr->session (fld 'session #f)) (make-session))
   #:plugins (sexpr->plugins (fld 'plugins '(plugins)))
   #:analysis (let ([v (fld 'analysis #f)])
                (cond [(and (list? v) (assq 'sources v))
                       (alist->analysis-slice v)]
                      [(hash? v) v]
                      [else (hash 'sources #f 'workspace #f)]))
   #:render-cache (fld 'render-cache #f)))
