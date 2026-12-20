#lang racket

;;; edit-tui/plugins/c-color.rkt —— C 语法 + 通用括号 + 通用同词着色
;;;
;;; sync：c-color-edit*/lines + generic-bracket-edit*/lines 只重扫脏行；
;;; 缓存放 world.derived.face-cache（可重建，不进 snapshot）；写回带 base-version CAS。
;;; async：提交 face/compute effect，face-result 按 token 返回 delta 行，回退时 full rows；按 version CAS 写回。

(require (except-in racket/list range)
         "../api/value.rkt"
         "../api/plugin.rkt"
         "../api/query.rkt"
         "../api/doc.rkt"
         "../api/session.rkt"
         "../api/runtime.rkt"
         "../api/workspace.rkt"
         (only-in "../api/lang/c.rkt"
                  c-color-open-lines c-color-edit*/lines c-color-syntax-roles)
         (only-in "../api/lang/shared.rkt"
                  generic-bracket-open-lines
                  generic-bracket-edit*/lines
                  generic-bracket-state-bracket-roles
                  generic-bracket-position-at-focus
                  generic-bracket-pair-map/roles
                  generic-word-color-line
                  generic-word-color-lines)
         (prefix-in cc: "color-common.rkt"))

(provide c-color-plugin
         (struct-out c-entry))

(define cache-key 'c-color-cache)

(struct c-entry
  (version focus cs bstate pairs-version pairs)
  #:transparent)

(define (c-doc? world did)
  (eq? (q-doc-mode world did) 'c))

(define (state-entry ps did) (cc:color-state-ref ps did))

(define (entry-current? e version focus)
  (cc:color-entry-current? e version focus))

(define (first-view-id world did)
  (for/first ([vid (in-list (or (q-view-ids-for-doc world did) '()))]) vid))

(define (alloc-face-req world)
  (world-alloc-req-id world))

(define (merge-dirty a b)
  (cond
    [(or (eq? a 'all) (eq? b 'all)) 'all]
    [else (sort (remove-duplicates (append a b)) <)]))

(define (match-info bstate focus lines text-version _old-entry)
  (define bracket (generic-bracket-state-bracket-roles bstate))
  (values (cc:bracket-match-roles/lines bracket focus lines)
          text-version #f))

(define (line-at lines ln)
  (and (exact-nonnegative-integer? ln)
       (< ln (length lines))
       (list-ref lines ln)))

(define (focus-word-suppress lines focus)
  (and focus
       (let ([line (line-at lines (car focus))])
         (and line
              (cc:focus-suppress-line (generic-word-color-line line) focus)))))

(define (compute-track lines cs bstate suppress match-roles)
  (define syntax (list->vector (c-color-syntax-roles cs)))
  (define bracket (generic-bracket-state-bracket-roles bstate))
  (define word-lines (list->vector (generic-word-color-lines lines)))
  (cc:faces-track syntax word-lines bracket suppress match-roles))

(define (write-full-track! world did version lines cs bstate suppress match-roles)
  (define vid (first-view-id world did))
  (cond
    [(not vid) (values world #f version)]
    [else
     (define track (compute-track lines cs bstate suppress match-roles))
     (define-values (w1 accepted?)
       (world-set-view-face-track!
        world vid track
        #:base-version version
        #:key (list 'c-color did version suppress match-roles)))
     (values w1 accepted? (q-doc-version w1 did))]))

(define (write-dirty-track! world did version lines cs bstate dirty suppress match-roles)
  (define vid (first-view-id world did))
  (cond
    [(or (not vid) (null? dirty)) (values world #f version)]
    [else
     (define syntax (list->vector (c-color-syntax-roles cs)))
     (define bracket (generic-bracket-state-bracket-roles bstate))
     (define rows
       (for/list ([ln (in-list dirty)]
                  #:when (and (< ln (length lines))
                              (< ln (vector-length syntax))
                              (< ln (vector-length bracket))))
         (define line (list-ref lines ln))
         (cons ln (vector->list
                   (cc:line->faces (vector-ref syntax ln)
                                   (generic-word-color-line line)
                                   (vector-ref bracket ln)
                                   suppress match-roles ln)))))
     (define-values (w1 accepted?)
       (world-set-view-face-lines!
        world vid rows
        #:base-version version
        #:key (list 'c-color did version suppress match-roles dirty)))
     (values w1 accepted? (q-doc-version w1 did))]))

;;; ════════════════ sync ════════════════

(define (sync-doc-sync world ps cache did)
  (define doc (q-doc world did))
  (define version (and doc (doc-version doc)))
  (define vids (and doc (q-view-ids-for-doc world did)))
  (cond
    [(or (not doc) (not version) (null? vids)
         (not (c-doc? world did)))
     (values world (cc:color-state-remove ps did)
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
        (define lines (doc-lines doc))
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
        (define suppress (focus-word-suppress lines focus))
        (define-values (w1 accepted? post-version)
          (write-full-track! world did version lines cs bstate suppress match-roles))
        (define pairs-version*
          (if (equal? pairs-version version) post-version pairs-version))
        (define entry
          (c-entry post-version focus cs bstate pairs-version* pairs))
        (values w1
                (cc:color-state-set ps did
                          (cc:color-entry post-version focus))
                (hash-set cache did entry))])]))

(define (sync-doc-async world ps did)
  (define doc (q-doc world did))
  (define version (and doc (doc-version doc)))
  (define vids (and doc (q-view-ids-for-doc world did)))
  (cond
    [(or (not doc) (not version) (null? vids)
         (not (c-doc? world did)))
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
          (effect 'face/compute req did version 'face/c-color
                  (cc:make-face-request did text-version text-version 'sync
                                        '() focus base-key)
                  world))
        (values w1
                (cc:color-state-set ps did
                          (cc:color-entry version focus))
                (list eff))])]))

(define (sync-color caps world ps)
  (define ps0 (if (cc:color-state? ps) ps (cc:color-state-empty)))
  (cond
    [(q-async? world)
     (define-values (w1 ps1 fx1)
       (for/fold ([w world] [ps ps0] [fx '()])
                 ([did (in-list (q-user-doc-ids world))])
         (define-values (w* ps* fx*) (sync-doc-async w ps did))
         (values w* ps* (append fx fx*))))
     (values w1 ps1 fx1)]
    [else
     (define cache0 (or (world-face-cache-ref world cache-key) (hash)))
     (define-values (w1 ps1 cache1)
       (for/fold ([w world] [ps ps0] [cache cache0])
                 ([did (in-list (q-user-doc-ids world))])
         (sync-doc-sync w ps cache did)))
     (values (world-face-cache-set w1 cache-key cache1) ps1 '())]))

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
         (not (c-doc? world did)))
     (values world ps0 '())]
    [(q-async? world)
     (define focus (cc:doc-focus-info world did))
     (define text-version (doc-content-version doc))
     (define base-text-version (change-context-base-content-version ctx))
     (define edits-data (cc:changes->line-edit-data changes))
     (define base-key (q-doc-face-key world did))
     (define-values (w1 req) (alloc-face-req world))
     (define eff
       (effect 'face/compute req did version 'face/c-color
               (cc:make-face-request did base-text-version text-version 'edit
                                     edits-data focus base-key)
               world))
     (values w1 (cc:color-state-set ps0 did
                              (cc:color-entry version focus))
             (list eff))]
    [else
     (define lines (doc-lines doc))
     (define cache0 (or (world-face-cache-ref world cache-key) (hash)))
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
     (define suppress (focus-word-suppress lines focus))
     (define old-focus (and old-entry (c-entry-focus old-entry)))
     (define dirty*
       (cond
         [(eq? dirty 'all) 'all]
         [else
          (sort (remove-duplicates
                 (append dirty
                         (if focus (list (car focus)) '())
                         (if old-focus (list (car old-focus)) '())))
                <)]))
     (define-values (w1 accepted? post-version)
       (cond
         [(eq? dirty* 'all)
          (write-full-track! world did version lines cs bstate suppress match-roles)]
         [(pair? dirty*)
          (write-dirty-track! world did version lines cs bstate dirty* suppress match-roles)]
         [else (values world #t version)]))
     (define pairs-version*
       (if (equal? pairs-version version) post-version pairs-version))
     (define entry
       (c-entry post-version focus cs bstate pairs-version* pairs))
     (define w2 (world-face-cache-set w1 cache-key
                                    (hash-set cache0 did entry)))
     (values w2 (cc:color-state-set ps0 did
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
  ;; cache = (list text-version syntax-state bracket-state token focus-lines)
  (define cached-version (and cached (car cached)))
  (define cached-cs (and cached (cadr cached)))
  (define cached-bstate (and cached (caddr cached)))
  (define cached-token (and cached (cadddr cached)))
  (define cached-focus-lines (and cached (list-ref cached 4)))
  (define same-text? (and cached (equal? cached-version text-version)))
  (define can-edit? (and cached (eq? kind 'edit)
                         (equal? cached-version base-text-version)))
  (define-values (cs bstate dirty)
    (cond
      [same-text? (values cached-cs cached-bstate '())]
      [can-edit?
       (define-values (cs* dc)
         (c-color-edit*/lines cached-cs lines edits))
       (define-values (bs* db)
         (generic-bracket-edit*/lines cached-bstate lines edits))
       (values cs* bs* (merge-dirty dc db))]
      [else (values (c-color-open-lines lines)
                    (generic-bracket-open-lines lines)
                    'all)]))
  (define bracket (generic-bracket-state-bracket-roles bstate))
  (define match-roles
    (cc:bracket-match-roles/lines bracket focus lines))
  (define suppress (focus-word-suppress lines focus))
  (define focus-lines (cc:focus-affected-lines suppress match-roles))
  (define n (length lines))
  (define cache* (list text-version cs bstate token focus-lines))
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
     (define syntax (list->vector (c-color-syntax-roles cs)))
     (define pairs
       (for/list ([ln (in-list changed-lines)]
                  #:when (and (< ln (vector-length syntax))
                              (< ln (vector-length bracket))))
         (define line (list-ref lines ln))
         (cons ln (vector->list
                   (cc:line->faces (vector-ref syntax ln)
                                   (generic-word-color-line line)
                                   (vector-ref bracket ln)
                                   suppress match-roles ln)))))
     (cc:face-response token 'delta pairs cache*)]
    [else
     (cc:face-response
      token 'full
      (cc:faces-track->rows (compute-track lines cs bstate suppress match-roles))
      cache*)]))

(define c-face-service
  (service 'face/c-color compute-face-rows))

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

(define c-color-plugin
  (make-plugin
   #:id 'c-color
   #:state (cc:color-state-empty)
   #:hooks
   (list (make-hook #:owner 'c-color #:id 'c-incremental-color
                    #:operation 'changes #:phase 'derive #:priority 2
                    #:fn changes-color))
   #:sync sync-color
   #:services (list c-face-service)
   #:handle-face handle-face))
