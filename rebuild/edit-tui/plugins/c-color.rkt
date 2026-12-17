#lang racket

;;; rebuild/edit-tui/plugins/c-color.rkt —— C 语法 + 通用括号着色
;;;
;;; sync：c-color-edit*/lines + generic-bracket-edit*/lines 只重扫脏行；
;;; 缓存放 world.analysis（可重建，不进 snapshot）；写回带 base-version CAS。
;;; async：提交 face/compute effect，face-result 整轨 CAS 写回。

(require (except-in racket/list range)
         "../api/value.rkt"
         "../api/plugin.rkt"
         "../api/query.rkt"
         "../api/doc.rkt"
         "../api/session.rkt"
         "../api/runtime.rkt"
         "../api/workspace.rkt"
         "../model/world.rkt"
         "../lang/c/color/color.rkt"
         (only-in "../lang/shared/bracket.rkt"
                  generic-bracket-open-lines
                  generic-bracket-edit*/lines
                  generic-bracket-state-bracket-roles
                  generic-bracket-position-at-focus
                  generic-bracket-pair-map/lines)
         (prefix-in cc: "color-common.rkt"))

(provide c-color-plugin
         (struct-out c-entry))

(define cache-key 'c-color-cache)

(struct c-entry
  (version focus cs bstate pairs-version pairs)
  #:transparent)

(define (c-doc? world did)
  (eq? (q-doc-mode world did) 'c))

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

(define (merge-dirty a b)
  (cond
    [(or (eq? a 'all) (eq? b 'all)) 'all]
    [else (sort (remove-duplicates (append a b)) <)]))

(define (match-info bstate focus lines text-version old-entry)
  (define bracket (generic-bracket-state-bracket-roles bstate))
  (define bpos (and focus
                    (generic-bracket-position-at-focus bracket focus)))
  (cond
    [(not bpos)
     (values #f
             (and old-entry (c-entry-pairs-version old-entry))
             (and old-entry (c-entry-pairs old-entry)))]
    [else
     (define cached-pairs
       (and old-entry
            (equal? (c-entry-pairs-version old-entry) text-version)
            (c-entry-pairs old-entry)))
     (define pairs* (or cached-pairs
                        (generic-bracket-pair-map/lines lines)))
     (values (cc:bracket-match-roles bracket focus pairs*)
             text-version pairs*)]))

(define (compute-track cs bstate match-roles)
  (define syntax (list->vector (c-color-syntax-roles cs)))
  (define bracket (generic-bracket-state-bracket-roles bstate))
  (cc:faces-track syntax #f bracket #f match-roles))

(define (write-full-track! world did version cs bstate match-roles)
  (define vid (first-view-id world did))
  (cond
    [(not vid) (values world #f version)]
    [else
     (define track (compute-track cs bstate match-roles))
     (define-values (w1 accepted?)
       (world-set-view-face-track!
        world vid track
        #:base-version version
        #:key (list 'c-color did version match-roles)))
     (values w1 accepted? (q-doc-version w1 did))]))

(define (write-dirty-track! world did version cs bstate dirty match-roles)
  (define vid (first-view-id world did))
  (cond
    [(or (not vid) (null? dirty)) (values world #f version)]
    [else
     (define syntax (list->vector (c-color-syntax-roles cs)))
     (define bracket (generic-bracket-state-bracket-roles bstate))
     (define lines
       (cc:faces-dirty-lines syntax #f bracket #f match-roles dirty))
     (define-values (w1 accepted?)
       (world-set-view-face-lines!
        world vid lines
        #:base-version version
        #:key (list 'c-color did version match-roles dirty)))
     (values w1 accepted? (q-doc-version w1 did))]))

;;; ════════════════ sync ════════════════

(define (sync-doc-sync world ps cache did)
  (define doc (q-doc world did))
  (define lines (and doc (doc-lines doc)))
  (define version (and doc (doc-version doc)))
  (define vids (and doc (q-view-ids-for-doc world did)))
  (cond
    [(or (not doc) (not version) (not lines) (null? vids)
         (not (c-doc? world did)))
     (values world (if (hash? ps) (hash-remove ps did) (hash))
             (hash-remove cache did))]
    [else
     (define focus (cc:doc-focus-info world did))
     (define old-entry (hash-ref cache did #f))
     (define req-entry (state-entry ps did))
     (cond
       [(and old-entry
            (equal? (c-entry-version old-entry) version)
            (entry-current? req-entry version focus))
        (values world ps cache)]
       [else
        (define same-text? (and old-entry
                                (equal? (c-entry-version old-entry) version)))
        (define cs
          (if same-text? (c-entry-cs old-entry) (c-color-open-lines lines)))
        (define bstate
          (if same-text?
              (c-entry-bstate old-entry)
              (generic-bracket-open-lines lines)))
        (define-values (match-roles pairs-version pairs)
          (match-info bstate focus lines version old-entry))
        (define-values (w1 accepted? post-version)
          (write-full-track! world did version cs bstate match-roles))
        (define pairs-version*
          (if (equal? pairs-version version) post-version pairs-version))
        (define entry
          (c-entry post-version focus cs bstate pairs-version* pairs))
        (values w1
                (hash-set (if (hash? ps) ps (hash)) did
                          (cons post-version focus))
                (hash-set cache did entry))])]))

(define (sync-doc-async world ps did)
  (define doc (q-doc world did))
  (define lines (and doc (doc-lines doc)))
  (define version (and doc (doc-version doc)))
  (define vids (and doc (q-view-ids-for-doc world did)))
  (cond
    [(or (not doc) (not version) (not lines) (null? vids)
         (not (c-doc? world did)))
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
          (effect 'face/compute req did version 'face/c-color
                  (list lines focus)))
        (values w1
                (hash-set (if (hash? ps) ps (hash)) did (cons version focus))
                (list eff))])]))

(define (sync-color caps world ps)
  (define ps0 (if (hash? ps) ps (hash)))
  (cond
    [(q-async? world)
     (define-values (w1 ps1 fx1)
       (for/fold ([w world] [ps ps0] [fx '()])
                 ([did (in-list (q-user-doc-ids world))])
         (define-values (w* ps* fx*) (sync-doc-async w ps did))
         (values w* ps* (append fx fx*))))
     (values w1 ps1 fx1)]
    [else
     (define cache0 (or (world-analysis-ref world cache-key) (hash)))
     (define-values (w1 ps1 cache1)
       (for/fold ([w world] [ps ps0] [cache cache0])
                 ([did (in-list (q-user-doc-ids world))])
         (sync-doc-sync w ps cache did)))
     (values (world-analysis-set w1 cache-key cache1) ps1 '())]))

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
         (not (c-doc? world did)))
     (values world ps0 '())]
    [(q-async? world)
     (define focus (cc:doc-focus-info world did))
     (define-values (w1 req) (alloc-face-req world))
     (define eff
       (effect 'face/compute req did version 'face/c-color
               (list lines focus)))
     (values w1 (hash-set ps0 did (cons version focus)) (list eff))]
    [else
     (define cache0 (or (world-analysis-ref world cache-key) (hash)))
     (define old-entry (hash-ref cache0 did #f))
     (define edits (cc:changes->line-edits changes))
     (define incremental?
       (and old-entry
            (equal? (c-entry-version old-entry) base-version)))
     (define-values (cs dirty-color)
       (if incremental?
           (c-color-edit*/lines (c-entry-cs old-entry) lines edits)
           (values (c-color-open-lines lines) 'all)))
     (define-values (bstate dirty-bracket)
       (if incremental?
           (generic-bracket-edit*/lines (c-entry-bstate old-entry) lines edits)
           (values (generic-bracket-open-lines lines) 'all)))
     (define dirty (merge-dirty dirty-color dirty-bracket))
     (define focus (cc:doc-focus-info world did))
     (define-values (match-roles pairs-version pairs)
       (match-info bstate focus lines version old-entry))
     (define-values (w1 accepted? post-version)
       (cond
         [(eq? dirty 'all)
          (write-full-track! world did version cs bstate match-roles)]
         [(pair? dirty)
          (write-dirty-track! world did version cs bstate dirty match-roles)]
         [else (values world #t version)]))
     (define pairs-version*
       (if (equal? pairs-version version) post-version pairs-version))
     (define entry
       (c-entry post-version focus cs bstate pairs-version* pairs))
     (define w2 (world-analysis-set w1 cache-key
                                    (hash-set cache0 did entry)))
     (values w2 (hash-set ps0 did (cons post-version focus)) '())]))

;;; ════════════════ async face service / result ════════════════

(define (compute-face-rows payload)
  (define-values (lines focus) (apply values payload))
  (define cs (c-color-open-lines lines))
  (define bstate (generic-bracket-open-lines lines))
  (define bracket (generic-bracket-state-bracket-roles bstate))
  (define bpos (and focus
                    (generic-bracket-position-at-focus bracket focus)))
  (define match-roles
    (and bpos
         (let ([pairs (generic-bracket-pair-map/lines lines)])
           (cc:bracket-match-roles bracket focus pairs))))
  (cc:faces-track->rows
   (compute-track cs bstate match-roles)))

(define c-face-service
  (service 'face/c-color compute-face-rows))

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

(define c-color-plugin
  (make-plugin
   #:id 'c-color
   #:state (hash)
   #:hooks
   (list (make-hook #:owner 'c-color #:id 'c-incremental-color
                    #:operation 'changes #:phase 'derive #:priority 2
                    #:fn changes-color))
   #:sync sync-color
   #:services (list c-face-service)
   #:handle-face handle-face))
