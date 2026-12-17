#lang racket

;;; rebuild/edit-tui/plugins/workspace.rkt —— 纯 workspace/source 分析切片 + timer/job
;;;
;;; sync 模式：changes hook 直接安装纯分析结果。
;;; async 模式：changes hook 只 schedule debounce timer；timer 提交 analysis job；
;;; job-result 按 (did, version) CAS 安装到 world.analysis.workspace。

(require (except-in racket/list range)
         racket/string
         "../api/value.rkt"
         "../api/plugin.rkt"
         "../api/query.rkt"
         "../api/runtime.rkt"
         "../api/doc.rkt"
         "../api/workspace.rkt"
         "../api/session.rkt")

(provide workspace-plugin
         workspace-analysis-service
         workspace-state? workspace-state-requests
         analyze-text)

;; analysis entry = (entry path version symbols)
(define (entry? x) (and (list? x) (= (length x) 4) (eq? (car x) 'entry)))
(define (entry-path x) (list-ref x 1))
(define (entry-version x) (list-ref x 2))
(define (entry-symbols x) (list-ref x 3))

;; request = (request kind target-version timer-id job-id)
(define (request kind ver tid jid) (list 'request kind ver tid jid))
(define (req-kind r) (list-ref r 1))
(define (req-ver r) (list-ref r 2))
(define (req-tid r) (list-ref r 3))
(define (req-jid r) (list-ref r 4))

(define (wstate reqs) (list 'workspace-state reqs))
(define (workspace-state? x) (and (list? x) (= (length x) 2) (eq? (car x) 'workspace-state)))
(define (workspace-state-requests ps) (if (workspace-state? ps) (cadr ps) (hash)))
(define (set-req ps did r)
  (wstate (hash-set (workspace-state-requests ps) did r)))
(define (del-req ps did)
  (wstate (hash-remove (workspace-state-requests ps) did)))
(define (get-req ps did) (hash-ref (workspace-state-requests ps) did #f))

(define (analyze-text path text)
  (define toks (regexp-match* #px"[A-Za-z_][A-Za-z0-9_?!-]*" (or text "")))
  (sort (remove-duplicates toks) string<?))

(define (make-entry path version text)
  (list 'entry path version (analyze-text path text)))

(define (world-source-snapshots world)
  (for/list ([r (in-list (resources-list (q-resources world)))]
             #:when (eq? (q-doc-role world (resource-doc-id r)) 'user))
    (define did (resource-doc-id r))
    (list did (or (resource-path r) "") (q-doc-version world did)
          (or (q-doc-text world did) ""))))

(define (workspace-install world did path version text)
  (define ws0 (or (world-workspace-slice world) (hash)))
  (world-set-workspace-slice
   world (hash-set ws0 did (make-entry path version text))))

(define (sync-workspace caps world ps)
  (define snaps (world-source-snapshots world))
  (define w0 (world-set-sources-slice world snaps))
  (define reqs (workspace-state-requests ps))
  (define active (map car snaps))
  (define ps0 (wstate (for/hash ([(did r) (in-hash reqs)]
                                 #:when (member did active))
                        (values did r))))
  (cond
    [(not (q-async? w0))
     (define ws0 (or (world-workspace-slice w0) (hash)))
     (define-values (w1 ws*)
       (for/fold ([w w0] [ws ws0]) ([snap (in-list snaps)])
         (define-values (did path ver text) (apply values snap))
         (define old (hash-ref ws did #f))
         (cond
           [(and old (entry? old)
                 (equal? (entry-path old) path)
                 (equal? (entry-version old) ver))
            (values w ws)]
           [else
            (values w (hash-set ws did (make-entry path ver text)))])))
     ;; drop stale
     (define ws** (for/hash ([(did e) (in-hash ws*)] #:when (member did active))
                    (values did e)))
     (values (world-set-workspace-slice w1 ws**) ps0 '())]
    [else
     ;; async：只对缺失 / 过期且没有同版本 in-flight request 的 doc 提交 full job
     (define ws0 (or (world-workspace-slice w0) (hash)))
     (define-values (w1 ps1 fx1)
       (for/fold ([w w0] [ps ps0] [fx '()]) ([snap (in-list snaps)])
         (define-values (did path ver text) (apply values snap))
         (define old (hash-ref ws0 did #f))
         (define req (get-req ps did))
         (cond
           [(and old (entry? old)
                 (equal? (entry-path old) path)
                 (equal? (entry-version old) ver))
            (values w ps fx)]
           [(and req (equal? (req-ver req) ver))
            (values w ps fx)]
           [else
            (define-values (ps-a cancel-fx)
              (if req
                  (values (del-req ps did)
                          (if (req-tid req)
                              (list (effect 'timer/cancel (req-tid req)))
                              '()))
                  (values ps '())))
            (define-values (w2 job-fx job)
              (submit-job! caps w 'workspace-analysis
                           (list did path text ver) (list 'workspace did ver)))
            (values w2
                    (set-req ps-a did (request 'full ver #f (job-id job)))
                    (append fx cancel-fx job-fx))])))
     (values w1 ps1 fx1)]))
(define (handle-changes caps world ctx ps)
  (define did (change-context-doc-id ctx))
  (define doc (q-doc world did))
  (cond
    [(or (not doc) (not (eq? (doc-role doc) 'user)))
     (values world ps '())]
    [(not (q-async? world))
     (define path (or (let ([r (q-resource-for-doc world did)]) (and r (resource-path r))) ""))
     (values (workspace-install world did path (q-doc-version world did)
                                (or (q-doc-text world did) ""))
             ps '())]
    [else
     (define old-req (get-req ps did))
     (define old-fx (if (and old-req (req-tid old-req))
                        (list (effect 'timer/cancel (req-tid old-req)))
                        '()))
     (define-values (w1 fx1 tid) (schedule-timer! world 100))
     (define ps* (set-req ps did (request 'incremental (q-doc-version world did) tid #f)))
     (values w1 ps* (append old-fx fx1))]))

(define (handle-timer caps world ps ev)
  (define tid (list-ref ev 1))
  (define hit
    (for/first ([(did r) (in-hash (workspace-state-requests ps))]
                #:when (equal? (req-tid r) tid))
      (cons did r)))
  (cond
    [(not hit) (values world ps '())]
    [else
     (define did (car hit))
     (define r (cdr hit))
     (define ps1 (del-req ps did))
     (define doc (q-doc world did))
     (define res (q-resource-for-doc world did))
     (cond
       [(or (not doc) (not (eq? (doc-role doc) 'user)) (not res))
        (values world ps1 '())]
       [(not (equal? (doc-version doc) (req-ver r)))
        ;; 版本已变化，下一次 sync/changes 会重新调度
        (values world ps1 '())]
       [else
        (define path (or (resource-path res) ""))
        (define-values (w1 fx1 job)
          (submit-job! caps world 'workspace-analysis
                       (list did path (doc-text doc) (doc-version doc))
                       (list 'workspace did (doc-version doc))))
        (define ps2 (set-req ps1 did (request 'incremental (doc-version doc) #f (job-id job))))
        (values w1 ps2 fx1)])]))

(define (handle-job caps world ps ev)
  (define kind (list-ref ev 2))
  (define result (list-ref ev 3))
  (define id (list-ref ev 1))
  (define tag (list-ref ev 4))
  (cond
    [(not (eq? kind 'workspace-analysis)) (values world ps '())]
    [(not (and (pair? tag) (eq? (car tag) 'workspace))) (values world ps '())]
    [else
     (define did (cadr tag))
     (define ver (caddr tag))
     (define req (get-req ps did))
     (cond
       [(not (and req (equal? (req-jid req) id))) (values world ps '())]
       [(job-error? result)
        (define ps* (del-req ps did))
        (values (flash-world world
                             (format "workspace analysis failed: ~a"
                                     (job-error-message result)))
                ps* '())]
       [else
        (define ps* (del-req ps did))
        (define doc (q-doc world did))
        (cond
          [(or (not doc) (not (equal? (doc-version doc) ver)))
           (values world ps* '())]
          [(not (entry? result)) (values world ps* '())]
          [else
           (define ws0 (or (world-workspace-slice world) (hash)))
           (values (world-set-workspace-slice world (hash-set ws0 did result))
                   ps* '())])])]))

(define workspace-analysis-service
  (service 'workspace-analysis
           (lambda (payload)
             (define-values (did path text ver) (apply values payload))
             (make-entry path ver text))))

(define workspace-plugin
  (make-plugin
   #:id 'workspace
   #:state (wstate (hash))
   #:hooks
   (list (make-hook #:owner 'workspace #:id 'incremental-analysis
                    #:operation 'changes #:phase 'derive #:priority -100
                    #:fn handle-changes))
   #:sync sync-workspace
   #:services (list workspace-analysis-service)
   #:handle-timer handle-timer
   #:handle-job handle-job))
