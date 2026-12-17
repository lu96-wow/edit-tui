#lang racket

;;; rebuild/edit-tui/plugins/racket-color.rkt —— Racket 语法 / 同词 / 括号着色
;;;
;;; sync 路径：
;;;   · changes 用纯 color-edit*/lines 只重扫脏行；未受影响行的缓存复用；
;;;   · 写回只更新脏 face 行（或整轨），base-version CAS；
;;;   · 缓存放在 world.analysis（可重建派生切片，不进 durable snapshot）。
;;; async 路径：
;;;   · 主线程只提交 (face/compute ...) effect，记录 (version . focus) 请求；
;;;   · shell face worker 按 doc 合并最新请求、算完整 face track；
;;;   · face-result 按 version CAS 整轨写回，再发 paint/重绘。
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
         "../model/world.rkt"
         "../lang/racket/color/color.rkt"
         (only-in "../lang/racket/color/bracket.rkt" bracket-pair-map)
         (only-in "../lang/shared/bracket.rkt" generic-bracket-position-at-focus)
         (prefix-in cc: "color-common.rkt"))

(provide racket-color-plugin
         (struct-out color-entry))

(define cache-key 'racket-color-cache)

(struct color-entry
  (version focus cs pairs-version pairs)
  #:transparent)

(define (racket-doc? world did)
  (or (eq? (q-doc-mode world did) 'racket)
      (let ([lines (q-doc-lines world did)])
        (and (pair? lines)
             (regexp-match? #rx"^[ \t]*#lang[ \t]+racket" (car lines))))))

(define (state-entry ps did)
  (and (hash? ps) (hash-ref ps did #f)))

(define (entry-current? e version focus)
  (and (pair? e)
       (equal? (car e) version)
       (equal? (cdr e) focus)))

(define (first-view-id world did)
  (for/first ([vid (in-list (or (q-view-ids-for-doc world did) '()))]) vid))

(define (alloc-face-req world)
  (define-values (req sess*)
    (session-alloc-req-id (world-session world)))
  (values (world-with-session world sess*) req))

;;; ════════════════ 纯计算辅助 ════════════════

(define (match-info cs focus lines text-version old-entry)
  (define bracket (color-state-bracket-roles cs))
  (define bpos (and focus
                    (generic-bracket-position-at-focus bracket focus)))
  (cond
    [(not bpos)
     (values #f
             (and old-entry (color-entry-pairs-version old-entry))
             (and old-entry (color-entry-pairs old-entry)))]
    [else
     (define cached-pairs
       (and old-entry
            (equal? (color-entry-pairs-version old-entry) text-version)
            (color-entry-pairs old-entry)))
     (define pairs* (or cached-pairs
                        (bracket-pair-map (string-join lines "\n"))))
     (values (cc:bracket-match-roles bracket focus pairs*)
             text-version pairs*)]))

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
  (define lines (and doc (doc-lines doc)))
  (define version (and doc (doc-version doc)))
  (define vids (and doc (q-view-ids-for-doc world did)))
  (cond
    [(or (not doc) (not version) (not lines) (null? vids)
         (not (racket-doc? world did)))
     (values world (if (hash? ps) (hash-remove ps did) (hash))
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
        (define ps* (hash-set (if (hash? ps) ps (hash)) did
                              (cons post-version focus)))
        (values w1 ps* cache*)])]))

(define (sync-doc-async world ps did)
  (define doc (q-doc world did))
  (define lines (and doc (doc-lines doc)))
  (define version (and doc (doc-version doc)))
  (define vids (and doc (q-view-ids-for-doc world did)))
  (cond
    [(or (not doc) (not version) (not lines) (null? vids)
         (not (racket-doc? world did)))
     (values world (if (hash? ps) (hash-remove ps did) (hash)) '())]
    [else
     (define focus (cc:doc-focus-info world did))
     (define req-entry (state-entry ps did))
     (cond
       [(entry-current? req-entry version focus)
        (values world ps '())]
       [else
        (define-values (w1 req) (alloc-face-req world))
        (define eff
          (effect 'face/compute req did version 'face/racket-color
                  (list lines focus)))
        (define ps* (hash-set (if (hash? ps) ps (hash))
                              did (cons version focus)))
        (values w1 ps* (list eff))])]))

(define (sync-color caps world ps)
  (define ps0 (if (hash? ps) ps (hash)))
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
     (define cache0 (or (world-analysis-ref world cache-key) (hash)))
     (define-values (w1 ps1 cache1)
       (for/fold ([w world] [ps ps0] [cache cache0])
                 ([did (in-list (q-user-doc-ids world))])
         (sync-doc-sync w ps cache did)))
     (define w2 (world-analysis-set w1 cache-key cache1))
     (values w2 ps1 '())]))

;;; ════════════════ changes hook ════════════════

(define (changes-color caps world ctx ps)
  (define ps0 (if (hash? ps) ps (hash)))
  (define did (change-context-doc-id ctx))
  (define base-version (change-context-base-version ctx))
  (define version (change-context-version ctx))
  (define changes (change-context-changes ctx))
  (define doc (q-doc world did))
  (define lines (and doc (doc-lines doc)))
  (cond
    [(or (not doc) (not lines)
         (not (eq? (doc-role doc) 'user))
         (not (racket-doc? world did)))
     (values world ps0 '())]
    [(q-async? world)
     (define focus (cc:doc-focus-info world did))
     (define-values (w1 req) (alloc-face-req world))
     (define eff
       (effect 'face/compute req did version 'face/racket-color
               (list lines focus)))
     (values w1
             (hash-set ps0 did (cons version focus))
             (list eff))]
    [else
     (define cache0 (or (world-analysis-ref world cache-key) (hash)))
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
     (define w2 (world-analysis-set w1 cache-key cache*))
     (values w2
             (hash-set ps0 did (cons post-version focus))
             '())]))

;;; ════════════════ async face service / result ════════════════

(define (compute-face-rows payload)
  (define-values (lines focus) (apply values payload))
  (define cs (color-open-lines lines))
  (define bracket (color-state-bracket-roles cs))
  (define bpos (and focus
                    (generic-bracket-position-at-focus bracket focus)))
  (define match-roles
    (and bpos
         (let ([pairs (bracket-pair-map (string-join lines "\n"))])
           (cc:bracket-match-roles bracket focus pairs))))
  (define suppress (cc:focus-suppress (color-state-word-roles cs) focus))
  (cc:faces-track->rows (compute-track cs suppress match-roles)))

(define racket-face-service
  (service 'face/racket-color compute-face-rows))

(define (handle-face caps world ps did version rows)
  (cond
    [(not (hash? ps)) (values world ps '())]
    [else
     (define entry (hash-ref ps did #f))
     (cond
       [(not entry) (values world ps '())]
       [else
        (define current (q-doc-version world did))
        (values world (hash-set ps did (cons current (cdr entry))) '())])]))

(define racket-color-plugin
  (make-plugin
   #:id 'racket-color
   #:state (hash)
   #:hooks
   (list (make-hook #:owner 'racket-color #:id 'incremental-color
                    #:operation 'changes #:phase 'derive #:priority 1
                    #:fn changes-color))
   #:sync sync-color
   #:services (list racket-face-service)
   #:handle-face handle-face))
