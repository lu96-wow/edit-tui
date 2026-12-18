#lang racket

;;; edit-tui/model/world.rkt —— 完整纯 world + S-expr codec
;;;
;;; world 是全部语义状态的唯一真相：
;;;   revs      : 各 slice 修订号（用于 O(1) 短路）
;;;   store     : docs / views / id + 版本分配器
;;;   resources : 已打开文件元数据
;;;   frame     : layout / areas / screen / 配置
;;;   session   : modal / pointer / find / jobs / errors / pending-ops / flags
;;;   plugins   : plugin-id -> 可序列化插件状态
;;;   derived   : 可重建派生读模型（sources / workspace / face-cache）
;;;
;;; 约定：
;;;   · world 内禁止 procedure / box / thread / port / 裸 struct / 裸 hash（插件状态须经 codec）。
;;;   · world-with-* 在 slice 未变化时返回同一个 world，不 bump rev。
;;;   · derived 不进 durable snapshot；face-cache 是可丢弃缓存。
;;;   · render-state 属于 shell，不在 world 中。

(require (except-in racket/list range)
         racket/string
         "../api.rkt"
         "../layout/api.rkt"
         "../pane/api.rkt"
         (only-in "../pane/model.rkt" restore)
         "../face/api.rkt"
         "../job/api.rkt"
         "./doc.rkt"
         "./view.rkt"
         "./store.rkt"
         "./resource.rkt"
         "./display.rkt"
         "./session.rkt"
         "./error.rkt"
         "./frame.rkt"
         "../../lang/racket/parse/codec.rkt")

(provide (struct-out world)
         (struct-out slice-revs)
         (struct-out derived)
         empty-derived
         make-world
         world-store
         world-resources
         world-displays
         world-errors
         world-workspace-root
         world-frame
         world-session
         world-plugins
         world-derived
         world-with-store
         world-with-resources
         world-with-displays
         world-with-errors
         world-with-workspace-root
         world-with-frame
         world-with-session
         world-with-plugins
         world-with-derived
         world-update-store
         world-update-frame
         world-update-session
         world-plugin-state
         world-set-plugin-state
         world-update-plugin-state
         derived-sources
         derived-workspace
         derived-face-cache
         derived-with-sources
         derived-with-workspace
         derived-with-face-cache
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

(struct slice-revs (store resources displays errors frame session plugins derived) #:transparent)
(struct derived (sources workspace face-cache) #:transparent)
(define empty-derived (derived #f #f (hash)))

(struct world
  (schema slice-revs store resources displays errors workspace-root frame session plugins derived)
  #:transparent)

(define (make-world #:store [store empty-store]
                    #:resources [resources empty-resources]
                    #:displays [displays empty-displays]
                    #:errors [errors '()]
                    #:workspace-root [workspace-root (current-directory)]
                    #:frame [frame #f]
                    #:session [session (make-session)]
                    #:plugins [plugins (hash)]
                    #:derived [derived empty-derived]
                    #:revs [revs (slice-revs 0 0 0 0 0 0 0 0)])
  (world 4 revs store resources displays errors workspace-root frame session plugins derived))

(define (bump-revs r #:store [store 0] #:resources [resources 0]
                    #:displays [displays 0] #:errors [errors 0]
                    #:frame [frame 0] #:session [session 0]
                    #:plugins [plugins 0] #:derived [derived 0])
  (slice-revs (+ (slice-revs-store r) store)
               (+ (slice-revs-resources r) resources)
               (+ (slice-revs-displays r) displays)
               (+ (slice-revs-errors r) errors)
               (+ (slice-revs-frame r) frame)
               (+ (slice-revs-session r) session)
               (+ (slice-revs-plugins r) plugins)
               (+ (slice-revs-derived r) derived)))

(define (world-with-store w st)
  (if (eq? st (world-store w))
      w
      (struct-copy world w [store st] [slice-revs (bump-revs (world-slice-revs w) #:store 1)])))
(define (world-with-resources w r)
  (if (eq? r (world-resources w))
      w
      (struct-copy world w [resources r] [slice-revs (bump-revs (world-slice-revs w) #:resources 1)])))
(define (world-with-displays w ds)
  (if (eq? ds (world-displays w))
      w
      (struct-copy world w [displays ds]
                   [slice-revs (bump-revs (world-slice-revs w) #:displays 1)])))

(define (world-with-errors w es)
  (if (eq? es (world-errors w))
      w
      (struct-copy world w [errors es]
                   [slice-revs (bump-revs (world-slice-revs w) #:errors 1)])))

(define (world-with-workspace-root w p)
  (if (equal? p (world-workspace-root w))
      w
      (struct-copy world w [workspace-root p])))
(define (world-with-frame w f)
  (if (eq? f (world-frame w))
      w
      (struct-copy world w [frame f] [slice-revs (bump-revs (world-slice-revs w) #:frame 1)])))
(define (world-with-session w s)
  (if (eq? s (world-session w))
      w
      (struct-copy world w [session s] [slice-revs (bump-revs (world-slice-revs w) #:session 1)])))
(define (world-with-plugins w p)
  (if (eq? p (world-plugins w))
      w
      (struct-copy world w [plugins p] [slice-revs (bump-revs (world-slice-revs w) #:plugins 1)])))
(define (world-with-derived w d)
  (if (eq? d (world-derived w))
      w
      (struct-copy world w [derived d] [slice-revs (bump-revs (world-slice-revs w) #:derived 1)])))

(define (derived-with-sources d src)
  (if (eq? src (derived-sources d))
      d
      (struct-copy derived d [sources src])))
(define (derived-with-workspace d ws)
  (if (eq? ws (derived-workspace d))
      d
      (struct-copy derived d [workspace ws])))
(define (derived-with-face-cache d fc)
  (if (eq? fc (derived-face-cache d))
      d
      (struct-copy derived d [face-cache fc])))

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
  (define old (world-plugin-state w id))
  (if (eq? old value)
      w
      (world-with-plugins w (hash-set (world-plugins w) id value))))

(define (world-update-plugin-state w id f)
  (define old (world-plugin-state w id))
  (define new (f old))
  (if (eq? old new)
      w
      (world-with-plugins w (hash-set (world-plugins w) id new))))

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
        (make-snapshot lines faces))
      (make-snapshot '("") '(#f))))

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
    (text-rev . ,(doc-text-rev d))
    (face-rev . ,(doc-face-rev d))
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
  (define text-rev (let ([v (fld 'text-rev version)]) (if (exact-nonnegative-integer? v) v version)))
  (define face-rev (let ([v (fld 'face-rev version)]) (if (exact-nonnegative-integer? v) v version)))
  (define h (sexpr->history (fld 'history '())))
  (define ro (and (fld 'readonly #f) #t))
  (define meta (let ([v (fld 'meta '())]) (if (list? v) v '())))
  (define faces* (append faces (make-list (max 0 (- (length lines) (length faces))) #f)))
  (doc-with-rev
   (make-doc id role name lines
             #:faces faces*
             #:version version
             #:history h
             #:readonly? ro
             #:meta meta)
   version text-rev face-rev))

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

;;; ════════════════ display codec ════════════════

(define (display->sexpr d)
  `(display
    (id . ,(display-resource-id d))
    (owner . ,(display-resource-owner d))
    (key . ,(display-resource-key d))
    (name . ,(display-resource-name d))
    (role . ,(display-resource-role d))
    (policy . ,(display-resource-policy d))
    (doc-id . ,(display-resource-doc-id d))
    (view-id . ,(display-resource-view-id d))))

(define (sexpr->display x)
  (define (fld k [default #f])
    (let ([p (and (list? x) (assq k (cdr x)))])
      (if p (cdr p) default)))
  (define role0 (fld 'role 'projection))
  (define role (if (memq role0 '(projection derived system)) role0 'projection))
  (define policy0 (fld 'policy 'intent))
  (define policy (if (symbol? policy0) policy0 'intent))
  (display-resource (fld 'id 0)
                    (fld 'owner 'core)
                    (fld 'key 'main)
                    (let ([v (fld 'name "")]) (if (string? v) v ""))
                    role policy
                    (fld 'doc-id #f)
                    (fld 'view-id #f)))

(define (displays->sexpr ds)
  `(displays
    (next-id . ,(displays-next-id ds))
    (items . ,(for/list ([d (in-list (displays-list ds))])
                (display->sexpr d)))))

(define (sexpr->displays x)
  (if (and (list? x) (eq? (car x) 'displays))
      (let ([next (let ([p (assq 'next-id (cdr x))])
                    (let ([v (and p (cdr p))])
                      (if (exact-nonnegative-integer? v) v 1)))])
        (let ([items (let ([p (assq 'items (cdr x))]) (and p (cdr p)))])
          (displays next
                    (reverse
                     (for/list ([d (in-list (if (list? items) items '()))])
                       (sexpr->display d))))))
      empty-displays))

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
        (payload . ,(value->sexpr (job-payload j)))
        (tag . ,(value->sexpr (job-tag j)))))

(define (sexpr->job x)
  (define (fld k [default #f])
    (let ([p (and (list? x) (assq k (cdr x)))])
      (if p (cdr p) default)))
  (job (fld 'id 0) (fld 'kind #f)
       (sexpr->value (fld 'payload #f))
       (sexpr->value (fld 'tag #f))))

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
    (pending-ops . ,(for/list ([(id op) (in-hash (session-pending-ops s))])
                      (cons id (value->sexpr op))))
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
   #:pending-ops (for/hash ([kv (in-list (fld 'pending-ops '()))])
                   (values (car kv) (sexpr->value (cdr kv))))
   #:next-req-id (let ([v (fld 'next-req-id 1)]) (if (exact-nonnegative-integer? v) v 1))
   #:next-timer-id (let ([v (fld 'next-timer-id 1)]) (if (exact-nonnegative-integer? v) v 1))
   #:async? (and (fld 'async? #f) #t)))

;;; ════════════════ world codec ════════════════

;; 插件状态的值 codec：允许不可变 hash / 嵌套 list / dotted pair / vector，
;; 输出稳定的纯 S-expr（map 的 key 排序），避免把 Racket hash 直接写进 world datum。
(define (sorted-hash-entries h)
  (sort (for/list ([(k v) (in-hash h)]) (cons k v))
        string<?
        #:key (lambda (kv) (format "~s" (value->sexpr (car kv))))))

(define (value->sexpr x)
  (cond
    [(hash? x)
     `(ps-hash
       ,@(for/list ([kv (in-list (sorted-hash-entries x))])
           (cons (value->sexpr (car kv)) (value->sexpr (cdr kv)))))]
    [(list? x) (for/list ([v (in-list x)]) (value->sexpr v))]
    [(pair? x) (cons (value->sexpr (car x)) (value->sexpr (cdr x)))]
    [(vector? x) `(ps-vector ,@(for/list ([v (in-vector x)]) (value->sexpr v)))]
    [else x]))

(define (sexpr->value x)
  (cond
    [(and (pair? x) (eq? (car x) 'ps-hash))
     (for/hash ([kv (in-list (cdr x))])
       (values (sexpr->value (car kv)) (sexpr->value (cdr kv))))]
    [(and (pair? x) (eq? (car x) 'ps-vector))
     (list->vector (for/list ([v (in-list (cdr x))]) (sexpr->value v)))]
    [(list? x) (for/list ([v (in-list x)]) (sexpr->value v))]
    [(pair? x) (cons (sexpr->value (car x)) (sexpr->value (cdr x)))]
    [else x]))

(define (plugins->sexpr ps)
  `(plugins
    ,@(for/list ([id (in-list (sort (hash-keys ps)
                                    string<? #:key (lambda (x) (format "~a" x))))])
        (list id (value->sexpr (hash-ref ps id))))))

(define (sexpr->plugins x)
  (if (and (list? x) (eq? (car x) 'plugins))
      (for/hash ([kv (in-list (cdr x))])
        (values (car kv) (sexpr->value (cadr kv))))
      (hash)))

(define (revs->sexpr r)
  `(revs
    (store . ,(slice-revs-store r))
    (resources . ,(slice-revs-resources r))
    (displays . ,(slice-revs-displays r))
    (errors . ,(slice-revs-errors r))
    (frame . ,(slice-revs-frame r))
    (session . ,(slice-revs-session r))
    (plugins . ,(slice-revs-plugins r))
    (derived . ,(slice-revs-derived r))))

(define (sexpr->revs x)
  (define (fld k [default 0])
    (let ([p (and (list? x) (assq k (cdr x)))])
      (if p (cdr p) default)))
  (slice-revs (fld 'store) (fld 'resources) (fld 'displays) (fld 'errors)
              (fld 'frame) (fld 'session) (fld 'plugins) (fld 'derived)))

(define (derived->sexpr d)
  (list 'derived
        (cons 'sources
              (and (derived-sources d)
                   (source-store->sexpr (derived-sources d))))
        (cons 'workspace
              (and (derived-workspace d)
                   (workspace->sexpr (derived-workspace d))))))

(define (sexpr->derived x)
  (cond
    [(not (list? x)) empty-derived]
    [else
     (define (fld k)
       (let ([p (and (list? x) (assq k (cdr x)))]) (and p (cdr p))))
     (define src-data (fld 'sources))
     (define ws-data (fld 'workspace))
     (derived (and (list? src-data) (sexpr->source-store src-data))
              (and (list? ws-data) (sexpr->workspace ws-data))
              (hash))]))

(define (world->sexpr w)
  `(world
    (schema . ,(world-schema w))
    (revs . ,(revs->sexpr (world-slice-revs w)))
    (store . ,(store->sexpr (world-store w)))
    (resources . ,(resources->sexpr (world-resources w)))
    (displays . ,(displays->sexpr (world-displays w)))
    (errors . ,(world-errors w))
    (workspace-root . ,(world-workspace-root w))
    (frame . ,(and (world-frame w) (frame->sexpr (world-frame w))))
    (session . ,(session->sexpr (world-session w)))
    (plugins . ,(plugins->sexpr (world-plugins w)))
    (derived . ,(derived->sexpr (world-derived w)))))

(define (sexpr->world x)
  (define (fld k [default #f])
    (let ([p (and (list? x) (assq k (cdr x)))])
      (if p (cdr p) default)))
  (define legacy-analysis (fld 'analysis #f))
  (define derived
    (cond
      [(fld 'derived #f) (sexpr->derived (fld 'derived #f))]
      [(and (list? legacy-analysis) (assq 'sources legacy-analysis))
       (define h (alist->analysis-slice legacy-analysis))
       (derived (hash-ref h 'sources #f) (hash-ref h 'workspace #f) (hash))]
      [else empty-derived]))
  (make-world
   #:store (sexpr->store (fld 'store empty-store))
   #:resources (sexpr->resources (fld 'resources (resources->sexpr empty-resources)))
   #:displays (sexpr->displays (fld 'displays (displays->sexpr empty-displays)))
   #:errors (let ([v (fld 'errors '())]) (if (list? v) v '()))
   #:workspace-root (fld 'workspace-root (current-directory))
   #:frame (and (fld 'frame #f) (sexpr->frame (fld 'frame #f)))
   #:session (or (sexpr->session (fld 'session #f)) (make-session))
   #:plugins (sexpr->plugins (fld 'plugins '(plugins)))
   #:derived derived
   #:revs (if (fld 'revs #f) (sexpr->revs (fld 'revs #f))
              (slice-revs 0 0 0 0 0 0 0 0))))
