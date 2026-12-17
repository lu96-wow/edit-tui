#lang racket

;;; rebuild/edit-tui/plugins/bracket-color.rkt —— text mode 通用括号着色
;;;
;;; 只处理 text mode（或没有 mode）的 user doc；Racket / C 由各自插件合成括号。
;;; sync 增量只重扫脏行；async 走 face/compute -> face-result 整轨 CAS。

(require (except-in racket/list range)
         "../api/value.rkt"
         "../api/plugin.rkt"
         "../api/query.rkt"
         "../api/doc.rkt"
         "../api/session.rkt"
         "../api/runtime.rkt"
         "../api/workspace.rkt"
         "../model/world.rkt"
         (only-in "../lang/shared/bracket.rkt"
                  generic-bracket-open-lines
                  generic-bracket-edit*/lines
                  generic-bracket-state-bracket-roles
                  generic-bracket-position-at-focus
                  generic-bracket-pair-map/lines)
         (prefix-in cc: "color-common.rkt"))

(provide bracket-color-plugin
         (struct-out text-bracket-entry))

(define cache-key 'bracket-color-cache)

(struct text-bracket-entry
  (version focus bstate pairs-version pairs)
  #:transparent)

(define (text-doc? world did)
  (let ([mode (q-doc-mode world did)])
    (or (eq? mode 'text) (not mode))))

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

(define (match-info bstate focus lines text-version old-entry)
  (define bracket (generic-bracket-state-bracket-roles bstate))
  (define bpos (and focus
                    (generic-bracket-position-at-focus bracket focus)))
  (cond
    [(not bpos)
     (values #f
             (and old-entry (text-bracket-entry-pairs-version old-entry))
             (and old-entry (text-bracket-entry-pairs old-entry)))]
    [else
     (define cached-pairs
       (and old-entry
            (equal? (text-bracket-entry-pairs-version old-entry)
                    text-version)
            (text-bracket-entry-pairs old-entry)))
     (define pairs* (or cached-pairs
                        (generic-bracket-pair-map/lines lines)))
     (values (cc:bracket-match-roles bracket focus pairs*)
             text-version pairs*)]))

(define (compute-track bstate match-roles)
  (define bracket (generic-bracket-state-bracket-roles bstate))
  (cc:faces-track #f #f bracket #f match-roles))

(define (write-full-track! world did version bstate match-roles)
  (define vid (first-view-id world did))
  (cond
    [(not vid) (values world #f version)]
    [else
     (define track (compute-track bstate match-roles))
     (define-values (w1 accepted?)
       (world-set-view-face-track!
        world vid track
        #:base-version version
        #:key (list 'bracket-color did version match-roles)))
     (values w1 accepted? (q-doc-version w1 did))]))

(define (write-dirty-track! world did version bstate dirty match-roles)
  (define vid (first-view-id world did))
  (cond
    [(or (not vid) (null? dirty)) (values world #f version)]
    [else
     (define bracket (generic-bracket-state-bracket-roles bstate))
     (define lines
       (cc:faces-dirty-lines #f #f bracket #f match-roles dirty))
     (define-values (w1 accepted?)
       (world-set-view-face-lines!
        world vid lines
        #:base-version version
        #:key (list 'bracket-color did version match-roles dirty)))
     (values w1 accepted? (q-doc-version w1 did))]))

(define (sync-doc-sync world ps cache did)
  (define doc (q-doc world did))
  (define lines (and doc (doc-lines doc)))
  (define version (and doc (doc-version doc)))
  (define vids (and doc (q-view-ids-for-doc world did)))
  (cond
    [(or (not doc) (not version) (not lines) (null? vids)
         (not (text-doc? world did)))
     (values world (if (hash? ps) (hash-remove ps did) (hash))
             (hash-remove cache did))]
    [else
     (define focus (cc:doc-focus-info world did))
     (define old-entry (hash-ref cache did #f))
     (define req-entry (state-entry ps did))
     (cond
       [(and old-entry
            (equal? (text-bracket-entry-version old-entry) version)
            (entry-current? req-entry version focus))
        (values world ps cache)]
       [else
        (define bstate
          (if (and old-entry
                   (equal? (text-bracket-entry-version old-entry) version))
              (text-bracket-entry-bstate old-entry)
              (generic-bracket-open-lines lines)))
        (define-values (match-roles pairs-version pairs)
          (match-info bstate focus lines version old-entry))
        (define-values (w1 accepted? post-version)
          (write-full-track! world did version bstate match-roles))
        (define pairs-version*
          (if (equal? pairs-version version) post-version pairs-version))
        (define entry
          (text-bracket-entry post-version focus bstate pairs-version* pairs))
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
         (not (text-doc? world did)))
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
          (effect 'face/compute req did version 'face/bracket-color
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
         (not (text-doc? world did)))
     (values world ps0 '())]
    [(q-async? world)
     (define focus (cc:doc-focus-info world did))
     (define-values (w1 req) (alloc-face-req world))
     (define eff
       (effect 'face/compute req did version 'face/bracket-color
               (list lines focus)))
     (values w1 (hash-set ps0 did (cons version focus)) (list eff))]
    [else
     (define cache0 (or (world-analysis-ref world cache-key) (hash)))
     (define old-entry (hash-ref cache0 did #f))
     (define edits (cc:changes->line-edits changes))
     (define-values (bstate dirty)
       (if (and old-entry
                (equal? (text-bracket-entry-version old-entry) base-version))
           (generic-bracket-edit*/lines
            (text-bracket-entry-bstate old-entry) lines edits)
           (values (generic-bracket-open-lines lines) 'all)))
     (define focus (cc:doc-focus-info world did))
     (define-values (match-roles pairs-version pairs)
       (match-info bstate focus lines version old-entry))
     (define-values (w1 accepted? post-version)
       (cond
         [(eq? dirty 'all)
          (write-full-track! world did version bstate match-roles)]
         [(pair? dirty)
          (write-dirty-track! world did version bstate dirty match-roles)]
         [else (values world #t version)]))
     (define pairs-version*
       (if (equal? pairs-version version) post-version pairs-version))
     (define entry
       (text-bracket-entry post-version focus bstate pairs-version* pairs))
     (define w2 (world-analysis-set w1 cache-key
                                    (hash-set cache0 did entry)))
     (values w2 (hash-set ps0 did (cons post-version focus)) '())]))

(define (compute-face-rows payload)
  (define-values (lines focus) (apply values payload))
  (define bstate (generic-bracket-open-lines lines))
  (define bracket (generic-bracket-state-bracket-roles bstate))
  (define bpos (and focus
                    (generic-bracket-position-at-focus bracket focus)))
  (define match-roles
    (and bpos
         (let ([pairs (generic-bracket-pair-map/lines lines)])
           (cc:bracket-match-roles bracket focus pairs))))
  (cc:faces-track->rows (compute-track bstate match-roles)))

(define bracket-face-service
  (service 'face/bracket-color compute-face-rows))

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

(define bracket-color-plugin
  (make-plugin
   #:id 'bracket-color
   #:state (hash)
   #:hooks
   (list (make-hook #:owner 'bracket-color #:id 'incremental-bracket-color
                    #:operation 'changes #:phase 'derive #:priority 10
                    #:fn changes-color))
   #:sync sync-color
   #:services (list bracket-face-service)
   #:handle-face handle-face))
