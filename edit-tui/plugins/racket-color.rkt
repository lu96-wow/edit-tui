#lang racket

;;; edit-tui/plugins/racket-color.rkt —— Racket 语法 / 同词 / 括号着色
;;;
;;; sync 路径：
;;;   · changes 用纯 color-edit*/lines 只重扫脏行；未受影响行的缓存复用；
;;;   · 写回只更新脏 face 行（或整轨），base-version CAS；
;;;   · 缓存放在 world.derived.face-cache（可重建派生切片，不进 durable snapshot）。
;;; async 路径：
;;;   · 主线程只提交 (face/compute ...) effect，记录 version/focus/applied-token；
;;;   · shell face worker 按 doc 合并最新请求，正常情况下只返回 delta 行；
;;;   · face-result 按 version CAS，delta 只重写变化行；token 不匹配时回退 full。
;;;
;;; 一个 writer 按固定顺序合成 bracket → word → syntax；非 Racket 文档不碰 face。

(require (except-in racket/list range)
         racket/string
         "../api/value.rkt"
         "../api/plugin.rkt"
         "../api/query.rkt"
         "../api/doc.rkt"
         "../api/session.rkt"
         "../api/runtime.rkt"
         "../api/workspace.rkt"
         (only-in "../api/lang/racket.rkt"
                  color-open-lines color-edit*/lines
                  color-state-syntax-roles color-state-word-roles
                  color-state-bracket-roles)

         (only-in "../api/lang/shared.rkt" generic-bracket-position-at-focus generic-bracket-pair-map/roles)
         (prefix-in cc: "color-common.rkt"))

(provide racket-color-plugin
         (struct-out color-entry))

(define cache-key 'racket-color-cache)

(struct color-entry
  (version focus cs pairs-version pairs)
  #:transparent)

(define (racket-doc? world did)
  (or (eq? (q-doc-mode world did) 'racket)
      (let ([first (q-doc-line world did 0)])
        (and first
             (regexp-match? #rx"^[ \t]*#lang[ \t]+racket" first)))))

(define (state-entry ps did) (cc:color-state-ref ps did))

(define (entry-current? e version focus)
  (cc:color-entry-current? e version focus))

(define (first-view-id world did)
  (for/first ([vid (in-list (or (q-view-ids-for-doc world did) '()))]) vid))

(define (alloc-face-req world)
  (world-alloc-req-id world))

;;; ════════════════ 纯计算辅助 ════════════════

(define (match-info cs focus lines text-version _old-entry)
  (define bracket (color-state-bracket-roles cs))
  (values (cc:bracket-match-roles/lines bracket focus lines)
          text-version #f))

(define (compute-track cs suppress match-roles)
  (cc:faces-track (color-state-syntax-roles cs)
                  (color-state-word-roles cs)
                  (color-state-bracket-roles cs)
                  suppress match-roles))

(define (write-full-track! world did version cs suppress match-roles)
  (define vid (first-view-id world did))
  (cond
    [(not vid) (values world #f version)]
    [else
     (define track (compute-track cs suppress match-roles))
     (define-values (w1 accepted?)
       (world-set-view-face-track!
        world vid track
        #:base-version version
        #:key (list 'racket-color did version suppress match-roles)))
     (values w1 accepted? (q-doc-version w1 did))]))

(define (write-dirty-track! world did version cs dirty suppress match-roles)
  (define vid (first-view-id world did))
  (cond
    [(or (not vid) (null? dirty)) (values world #f version)]
    [else
     (define lines
       (cc:faces-dirty-lines
        (color-state-syntax-roles cs)
        (color-state-word-roles cs)
        (color-state-bracket-roles cs)
        suppress match-roles dirty))
     (define-values (w1 accepted?)
       (world-set-view-face-lines!
        world vid lines
        #:base-version version
        #:key (list 'racket-color did version suppress match-roles dirty)))
     (values w1 accepted? (q-doc-version w1 did))]))

;;; ════════════════ sync（同步增量 / 异步请求） ════════════════

(define (sync-doc-sync world ps cache did)
  (define doc (q-doc world did))
  (define version (and doc (doc-version doc)))
  (define vids (and doc (q-view-ids-for-doc world did)))
  (cond
    [(or (not doc) (not version) (null? vids)
         (not (racket-doc? world did)))
     (values world (cc:color-state-remove ps did)
             (hash-remove cache did))]
    [else
     (define focus (cc:doc-focus-info world did))
     (define old-entry (hash-ref cache did #f))
     (define req-entry (state-entry ps did))
     (cond
       [(and old-entry
            (equal? (color-entry-version old-entry) version)
            (entry-current? req-entry version focus))
        (values world ps cache)]
       [else
        (define lines (doc-lines doc))
        (define cs
          (if (and old-entry
                   (equal? (color-entry-version old-entry) version))
              (color-entry-cs old-entry)
              (color-open-lines lines)))
        (define-values (match-roles pairs-version pairs)
          (match-info cs focus lines version old-entry))
        (define suppress (cc:focus-suppress (color-state-word-roles cs) focus))
        (define-values (w1 accepted? post-version)
          (write-full-track! world did version cs suppress match-roles))
        (define pairs-version*
          (if (equal? pairs-version version) post-version pairs-version))
        (define entry
          (color-entry post-version focus cs pairs-version* pairs))
        (define cache* (hash-set cache did entry))
        (define ps* (cc:color-state-set ps did
                              (cc:color-entry post-version focus)))
        (values w1 ps* cache*)])]))

(define (sync-doc-async world ps did)
  (define doc (q-doc world did))
  (define version (and doc (doc-version doc)))
  (define vids (and doc (q-view-ids-for-doc world did)))
  (cond
    [(or (not doc) (not version) (null? vids)
         (not (racket-doc? world did)))
     (values world (cc:color-state-remove ps did) '())]
    [else
     (define focus (cc:doc-focus-info world did))
     (define req-entry (state-entry ps did))
     (cond
       [(entry-current? req-entry version focus)
        (values world ps '())]
       [else
        (define text-version (doc-content-version doc))
        (define base-key (q-doc-face-key world did))
        (define-values (w1 req) (alloc-face-req world))
        (define eff
          (effect 'face/compute req did version 'face/racket-color
                  (cc:make-face-request did text-version text-version 'sync
                                        '() focus base-key)
                  world))
        (define ps* (cc:color-state-set ps did
                              (cc:color-entry version focus)))
        (values w1 ps* (list eff))])]))

(define (sync-color caps world ps)
  (define ps0 (if (cc:color-state? ps) ps (cc:color-state-empty)))
  (cond
    [(q-async? world)
     (define-values (w1 ps1 fx1)
       (for/fold ([w world] [ps ps0] [fx '()])
                 ([did (in-list (q-user-doc-ids world))])
         (define-values (w* ps* fx*)
           (sync-doc-async w ps did))
         (values w* ps* (append fx fx*))))
     (values w1 ps1 fx1)]
    [else
     (define cache0 (or (world-face-cache-ref world cache-key) (hash)))
     (define-values (w1 ps1 cache1)
       (for/fold ([w world] [ps ps0] [cache cache0])
                 ([did (in-list (q-user-doc-ids world))])
         (sync-doc-sync w ps cache did)))
     (define w2 (world-face-cache-set w1 cache-key cache1))
     (values w2 ps1 '())]))

;;; ════════════════ changes hook ════════════════

(define (changes-color caps world ctx ps)
  (define ps0 (if (cc:color-state? ps) ps (cc:color-state-empty)))
  (define did (change-context-doc-id ctx))
  (define base-version (change-context-base-version ctx))
  (define version (change-context-version ctx))
  (define changes (change-context-changes ctx))
  (define doc (q-doc world did))
  (cond
    [(or (not doc)
         (not (eq? (doc-role doc) 'user))
         (not (racket-doc? world did)))
     (values world ps0 '())]
    [(q-async? world)
     (define focus (cc:doc-focus-info world did))
     (define text-version (doc-content-version doc))
     (define base-text-version (change-context-base-content-version ctx))
     (define edits-data (cc:changes->line-edit-data changes))
     (define base-key (q-doc-face-key world did))
     (define-values (w1 req) (alloc-face-req world))
     (define eff
       (effect 'face/compute req did version 'face/racket-color
               (cc:make-face-request did base-text-version text-version 'edit
                                     edits-data focus base-key)
               world))
     (values w1
             (cc:color-state-set ps0 did
                       (cc:color-entry version focus))
             (list eff))]
    [else
     (define lines (doc-lines doc))
     (define cache0 (or (world-face-cache-ref world cache-key) (hash)))
     (define old-entry (hash-ref cache0 did #f))
     (define edits (cc:changes->line-edits changes))
     (define-values (cs color-dirty)
       (cond
         [(and old-entry
               (equal? (color-entry-version old-entry) base-version))
          (color-edit*/lines (color-entry-cs old-entry) lines edits)]
         [else (values (color-open-lines lines) 'all)]))
     (define dirty (if (eq? color-dirty 'all) 'all color-dirty))
     (define focus (cc:doc-focus-info world did))
     (define-values (match-roles pairs-version pairs)
       (match-info cs focus lines version old-entry))
     (define suppress (cc:focus-suppress (color-state-word-roles cs) focus))
     (define-values (w1 accepted? post-version)
       (cond
         [(eq? dirty 'all)
          (write-full-track! world did version cs suppress match-roles)]
         [(pair? dirty)
          (write-dirty-track! world did version cs dirty suppress match-roles)]
         [else (values world #t version)]))
     (define pairs-version*
       (if (equal? pairs-version version) post-version pairs-version))
     (define entry (color-entry post-version focus cs pairs-version* pairs))
     (define cache* (hash-set cache0 did entry))
     (define w2 (world-face-cache-set w1 cache-key cache*))
     (values w2
             (cc:color-state-set ps0 did
                       (cc:color-entry post-version focus))
             '())]))

;;; ════════════════ async face service / result ════════════════

(define (compute-face-rows snapshot input)
  (define-values (cached did base-text-version text-version kind edits-data focus base-key)
    (cc:unpack-face-request input))
  (define doc (q-doc snapshot did))
  (define lines (if doc (text-track-lines (doc-text-track doc)) '()))
  (define edits (cc:data->line-edits edits-data))
  (define token (list text-version focus))
  ;; cache = (list text-version color-state token focus-affected-lines)
  (define cached-version (and cached (car cached)))
  (define cached-cs (and cached (cadr cached)))
  (define cached-token (and cached (caddr cached)))
  (define cached-focus-lines (and cached (cadddr cached)))
  (define same-text? (and cached (equal? cached-version text-version)))
  (define can-edit? (and cached (eq? kind 'edit)
                         (equal? cached-version base-text-version)))
  (define-values (cs dirty)
    (cond
      [same-text? (values cached-cs '())]
      [can-edit?
       (define-values (cs* dirty*)
         (color-edit*/lines cached-cs lines edits))
       (values cs* dirty*)]
      [else (values (color-open-lines lines) 'all)]))
  (define bracket (color-state-bracket-roles cs))
  (define match-roles
    (cc:bracket-match-roles/lines bracket focus lines))
  (define suppress (cc:focus-suppress (color-state-word-roles cs) focus))
  (define focus-lines (cc:focus-affected-lines suppress match-roles))
  (define n (length lines))
  (define cache* (list text-version cs token focus-lines))
  (cond
    [(and cached
          (equal? base-key cached-token)
          (not (eq? dirty 'all))
          (or same-text? can-edit?))
     (define old-focus-lines
       (cc:map-old-lines edits (or cached-focus-lines '())))
     (define changed-lines
       (for/list ([ln (in-list
                       (sort (remove-duplicates
                              (append old-focus-lines focus-lines
                                      (if (list? dirty) dirty '())))
                             <))]
                  #:when (< ln n))
         ln))
     (define pairs
       (for/list ([lr (in-list
                       (cc:faces-dirty-lines
                        (color-state-syntax-roles cs)
                        (color-state-word-roles cs)
                        (color-state-bracket-roles cs)
                        suppress match-roles changed-lines))])
         (cons (car lr) (vector->list (cdr lr)))))
     (cc:face-response token 'delta pairs cache*)]
    [else
     (cc:face-response
      token 'full
      (cc:faces-track->rows (compute-track cs suppress match-roles))
      cache*)]))

(define racket-face-service
  (service 'face/racket-color compute-face-rows))

(define (handle-face caps world ps did version token mode rows)
  (cond
    [(not (cc:color-state? ps)) (values world ps '())]
    [else
     (define entry (cc:color-state-ref ps did))
     (cond
       [(not entry) (values world ps '())]
       [else
        (define current (q-doc-version world did))
        (define result-focus
          (and (pair? token) (pair? (cdr token)) (cadr token)))
        (define latest?
          (and (equal? (cc:color-entry-version entry) version)
               (equal? (cc:color-entry-focus entry) result-focus)))
        (define entry*
          (cc:color-entry (if latest? current (cc:color-entry-version entry))
                          (cc:color-entry-focus entry)))
        (values world (cc:color-state-set ps did entry*) '())])]))

(define racket-color-plugin
  (make-plugin
   #:id 'racket-color
   #:state (cc:color-state-empty)
   #:hooks
   (list (make-hook #:owner 'racket-color #:id 'incremental-color
                    #:operation 'changes #:phase 'derive #:priority 1
                    #:fn changes-color))
   #:sync sync-color
   #:services (list racket-face-service)
   #:handle-face handle-face))
