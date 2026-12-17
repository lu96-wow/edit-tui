#lang racket

;;; rebuild/edit-tui/plugins/workspace.rkt —— 纯 workspace/source 分析切片 + timer/job
;;;
;;; 数据流：
;;;   world 资源 + user doc 文本
;;;     -> source-store（buffer 快照，open buffer 优先）
;;;     -> racket workspace（纯 module-analysis，含顶层 form-entry）
;;;
;;; sync 模式：changes hook 直接 analysis-edit；sync 补齐缺失/路径变化的全部分析。
;;; async 模式：changes hook 只 schedule debounce timer；timer 提交
;;; workspace-analysis-edit job；没有 changes 的路径由 sync 提交 workspace-analysis
;;; 全量 job。结果按 job-id + (doc-id, version) CAS 安装到 world.analysis.workspace。
;;;
;;; 只有 Racket user buffer 进入 Racket workspace；C/text 文档不参与。

(require (except-in racket/list range)
         racket/string
         "../api/value.rkt"
         "../api/plugin.rkt"
         "../api/query.rkt"
         "../api/runtime.rkt"
         "../api/doc.rkt"
         "../api/workspace.rkt"
         "../api/session.rkt"
         "../lang/source/api.rkt"
         (only-in "../lang/racket/api.rkt"
                  analyze-source
                  module-analysis?
                  line-edit
                  workspace-empty workspace-doc workspace-docs
                  workspace-normalize-path workspace-remove-doc
                  workspace-set-entry workspace-set-doc
                  workspace-set-analysis workspace-reanalyze-entry
                  document-entry-id document-entry-path
                  document-entry-version document-entry-analysis)
         (only-in "../lang/racket/parse/codec.rkt"
                  document-entry->sexpr sexpr->document-entry
                  module-analysis->sexpr sexpr->module-analysis))

(provide workspace-plugin
         workspace-analysis-service
         workspace-analysis-edit-service
         workspace-state? workspace-state-requests
         analyze-text)

;; request = (request kind target-version timer-id job-id path)
(define (request kind ver tid jid path) (list 'request kind ver tid jid path))
(define (req-kind r) (list-ref r 1))
(define (req-ver r) (list-ref r 2))
(define (req-tid r) (list-ref r 3))
(define (req-jid r) (list-ref r 4))
(define (req-path r) (list-ref r 5))

(define (wstate reqs) (list 'workspace-state reqs))
(define (workspace-state? x) (and (list? x) (= (length x) 2) (eq? (car x) 'workspace-state)))
(define (workspace-state-requests ps) (if (workspace-state? ps) (cadr ps) (hash)))
(define (set-req ps did r)
  (wstate (hash-set (workspace-state-requests ps) did r)))
(define (del-req ps did)
  (wstate (hash-remove (workspace-state-requests ps) did)))
(define (get-req ps did) (hash-ref (workspace-state-requests ps) did #f))

(define workspace-debounce-ms 100)

(define (analyze-text path text) (analyze-source path text))

;;; ════════════════ 资源 / source 快照 ════════════════

(define (active-racket-resources world)
  (for/list ([r (in-list (resources-list (q-resources world)))]
             #:when (eq? (resource-mode r) 'racket)
             #:do [(define did (resource-doc-id r))
                   (define doc (q-doc world did))]
             #:when (and doc (eq? (doc-role doc) 'user)))
    r))

(define (resource-workspace-path r)
  (define p (resource-path r))
  (and p (workspace-normalize-path p)))

(define (build-source-store world active)
  (for/fold ([store source-store-empty]) ([r (in-list active)])
    (define did (resource-doc-id r))
    (define doc (q-doc world did))
    (source-store-set-buffer store did
                             (resource-workspace-path r)
                             (doc-text doc)
                             #:version (doc-version doc))))

(define (workspace-prune-docs ws active-ids)
  (for/fold ([ws ws]) ([id (in-list (hash-keys (workspace-docs ws)))])
    (if (member id active-ids)
        ws
        (workspace-remove-doc ws id))))

;; 取消某个 request 未触发的 timer；返回 (values ps' effects)。
(define (drop-request ps did)
  (define req (get-req ps did))
  (cond
    [(not req) (values ps '())]
    [else
     (values (del-req ps did)
             (if (req-tid req)
                 (list (effect 'timer/cancel (req-tid req)))
                 '()))]))

(define (prune-requests ps active-ids)
  (define stale
    (for/list ([(did r) (in-hash (workspace-state-requests ps))]
               #:unless (member did active-ids))
      did))
  (for/fold ([ps ps] [fx '()]) ([did (in-list stale)])
    (define-values (ps* fx*) (drop-request ps did))
    (values ps* (append fx fx*))))

(define (sync-entry ws did path text ver)
  (define old (workspace-doc ws did))
  (define path* (workspace-normalize-path path))
  (cond
    [(and old
          (equal? (document-entry-path old) path*)
          (equal? (document-entry-version old) ver))
     ws]
    [(and old (equal? (document-entry-path old) path*))
     (workspace-set-entry ws
                          (workspace-reanalyze-entry old path text #:version ver))]
    [else
     (workspace-set-doc ws did path text #:version ver)]))

;;; ════════════════ sync ════════════════

(define (sync-workspace caps world ps)
  (define active (active-racket-resources world))
  (define active-ids (map resource-doc-id active))
  (define store (build-source-store world active))
  (define-values (ps0 prune-fx) (prune-requests ps active-ids))
  (define ws0 (workspace-prune-docs (or (q-workspace world) workspace-empty)
                                    active-ids))
  (define w0 (world-set-sources-slice world store))

  (cond
    [(not (q-async? world))
     (define ws*
       (for/fold ([ws ws0]) ([r (in-list active)])
         (define did (resource-doc-id r))
         (define doc (q-doc world did))
         (sync-entry ws did (resource-workspace-path r)
                     (doc-text doc) (doc-version doc))))
     (values (world-set-workspace-slice w0 ws*) ps0 prune-fx)]

    [else
     ;; async：只对缺失 / 路径或版本不匹配且没有同版本 in-flight request 的文档
     ;; 提交全量 job。debounce 中已有 request 的文档不重复提交。
     (define ws-base (world-set-workspace-slice w0 ws0))
     (define-values (w1 ps1 fx1)
       (for/fold ([w ws-base] [ps ps0] [fx '()]) ([r (in-list active)])
         (define did (resource-doc-id r))
         (define doc (q-doc world did))
         (define path (resource-workspace-path r))
         (define ver (doc-version doc))
         (define text (doc-text doc))
         (define old (workspace-doc ws0 did))
         (define req (get-req ps did))
         (cond
           ;; 已有当前版本分析；若还有过期的 pending request，取消。
           [(and old
                 (equal? (document-entry-path old) path)
                 (equal? (document-entry-version old) ver))
            (define-values (ps* fx*) (drop-request ps did))
            (values w ps* (append fx fx*))]
           ;; 已经有一个针对同一路径 / 版本的请求在路上。
           [(and req
                 (equal? (req-path req) path)
                 (equal? (req-ver req) ver))
            (values w ps fx)]
           [else
            (define-values (ps-a cancel-fx) (drop-request ps did))
            (define-values (w2 job-fx job)
              (submit-job! caps w 'workspace-analysis
                           (list did path text ver)
                           (list did ver)))
            (values w2
                    (set-req ps-a did (request 'full ver #f (job-id job) path))
                    (append fx cancel-fx job-fx))])))
     (values w1 ps1 (append prune-fx fx1))]))

;;; ════════════════ changes ════════════════

(define (changes->line-edits changes)
  (for/list ([ch (in-list changes)])
    (define before (change-before ch))
    (define after (change-after ch))
    (line-edit (point-line (range-start before))
               (point-line (range-end before))
               (point-line (range-start after))
               (point-line (range-end after)))))

(define (apply-changes-sync world did path)
  (define doc (q-doc world did))
  (define text (doc-text doc))
  (define ver (doc-version doc))
  (define ws0 (or (q-workspace world) workspace-empty))
  (define old (workspace-doc ws0 did))
  (define path* (workspace-normalize-path path))
  (define ws*
    (cond
      [(and old (equal? (document-entry-path old) path*))
       ;; 同步路径保持原行为：直接 analysis-edit（用全部 changes 算旧文本到新文本）。
       (workspace-set-entry ws0
                            (workspace-reanalyze-entry old path text #:version ver))]
      [else (workspace-set-doc ws0 did path text #:version ver)]))
  (define store0 (or (q-sources world) source-store-empty))
  (define store* (source-store-set-buffer store0 did path* text #:version ver))
  (world-set-sources-slice (world-set-workspace-slice world ws*) store*))

(define (handle-changes caps world ctx ps)
  (define did (change-context-doc-id ctx))
  (define doc (q-doc world did))
  (define res (q-resource-for-doc world did))
  (cond
    [(or (not doc)
         (not (eq? (doc-role doc) 'user))
         (not res)
         (not (eq? (resource-mode res) 'racket)))
     (define-values (ps* fx*) (drop-request ps did))
     (values world ps* fx*)]
    [(not (q-async? world))
     (define path (or (resource-workspace-path res) #f))
     (values (apply-changes-sync world did path) ps '())]
    [else
     (define path (resource-workspace-path res))
     (define ver (doc-version doc))
     (define-values (ps-a cancel-fx) (drop-request ps did))
     (define-values (w1 fx1 tid) (schedule-timer! world workspace-debounce-ms))
     (define ps* (set-req ps-a did (request 'incremental ver tid #f path)))
     (values w1 ps* (append cancel-fx fx1))]))

;;; ════════════════ timer ════════════════

(define (request-by-timer ps tid)
  (for/first ([(did r) (in-hash (workspace-state-requests ps))]
              #:when (equal? (req-tid r) tid))
    (cons did r)))

(define (handle-timer caps world ps ev)
  (define tid (list-ref ev 1))
  (define hit (request-by-timer ps tid))
  (cond
    [(not hit) (values world ps '())]
    [else
     (define did (car hit))
     (define r (cdr hit))
     (define ps1 (del-req ps did))
     (define doc (q-doc world did))
     (define res (q-resource-for-doc world did))
     (cond
       [(or (not doc)
            (not (eq? (doc-role doc) 'user))
            (not res)
            (not (eq? (resource-mode res) 'racket)))
        (values world ps1 '())]
       [(not (equal? (doc-version doc) (req-ver r)))
        ;; 版本已变化；下一次 sync 会重新安排 full。
        (values world ps1 '())]
       [else
        (define path (resource-workspace-path res))
        (define ws0 (or (q-workspace world) workspace-empty))
        (define old (workspace-doc ws0 did))
        (cond
          [(or (not old)
               (not (equal? (document-entry-path old) path)))
           ;; 没有可靠 base analysis：清掉 request，让 sync 安排全量。
           (values world ps1 '())]
          [(equal? (document-entry-version old) (req-ver r))
           (values world ps1 '())]
          [else
           (define payload
             (list did path (document-entry->sexpr old)
                   (doc-text doc) (doc-version doc)))
           (define-values (w1 fx1 job)
             (submit-job! caps world 'workspace-analysis-edit
                          payload (list did (doc-version doc))))
           (define ps2
             (set-req ps1 did
                      (request 'incremental (doc-version doc) #f
                               (job-id job) path)))
           (values w1 ps2 fx1)])])]))

;;; ════════════════ job ════════════════

(define (job-result-analysis kind result did ver)
  (case kind
    [(workspace-analysis)
     (sexpr->module-analysis result)]
    [(workspace-analysis-edit)
     (and (list? result)
          (= (length result) 3)
          (equal? (list-ref result 0) did)
          (equal? (list-ref result 1) ver)
          (let ([a (sexpr->module-analysis (list-ref result 2))])
            a))]
    [else #f]))

(define (handle-job caps world ps ev)
  (define id (list-ref ev 1))
  (define kind (list-ref ev 2))
  (define result (list-ref ev 3))
  (define tag (list-ref ev 4))
  (cond
    [(not (memq kind '(workspace-analysis workspace-analysis-edit)))
     (values world ps '())]
    [(not (and (list? tag) (= (length tag) 2)))
     (values world ps '())]
    [else
     (define did (car tag))
     (define ver (cadr tag))
     (define req (get-req ps did))
     (cond
       ;; 旧 job / 已被新 request 取代。
       [(not (and req (equal? (req-jid req) id)))
        (values world ps '())]
       [(job-error? result)
        ;; 保留 request，避免同一版本每帧重试；下一次编辑会替换它。
        (values (flash-world world
                             (format "workspace analysis failed: ~a"
                                     (job-error-message result)))
                ps '())]
       [else
        (define ps1 (del-req ps did))
        (define doc (q-doc world did))
        (define res (q-resource-for-doc world did))
        (define analysis (job-result-analysis kind result did ver))
        (cond
          [(not analysis) (values world ps1 '())]
          [(or (not doc)
               (not (eq? (doc-role doc) 'user))
               (not res)
               (not (eq? (resource-mode res) 'racket))
               (not (equal? (doc-version doc) ver)))
           (values world ps1 '())]
          [else
           (define path (resource-workspace-path res))
           (cond
             [(not (equal? (req-path req) path))
              (values world ps1 '())]
             [else
              (define ws0 (or (q-workspace world) workspace-empty))
              (define ws1
                (workspace-set-analysis ws0 did path (doc-text doc) ver analysis))
              (define store0 (or (q-sources world) source-store-empty))
              (define store1 (source-store-set-buffer store0 did path (doc-text doc)
                                                      #:version ver))
              (values (world-set-sources-slice
                       (world-set-workspace-slice world ws1) store1)
                      ps1 '())])])])]))

;;; ════════════════ services / plugin ════════════════

(define workspace-analysis-service
  (service 'workspace-analysis
           (lambda (payload)
             (define-values (_did path text _ver) (apply values payload))
             (module-analysis->sexpr (analyze-source path text)))))

(define workspace-analysis-edit-service
  (service 'workspace-analysis-edit
           (lambda (payload)
             (define-values (did path old-data text ver) (apply values payload))
             (define old (sexpr->document-entry old-data))
             (define entry (workspace-reanalyze-entry old path text #:version ver))
             (list did ver
                   (module-analysis->sexpr
                    (document-entry-analysis entry))))))

(define workspace-plugin
  (make-plugin
   #:id 'workspace
   #:state (wstate (hash))
   #:hooks
   (list (make-hook #:owner 'workspace #:id 'incremental-analysis
                    #:operation 'changes #:phase 'derive #:priority -100
                    #:fn handle-changes))
   #:sync sync-workspace
   #:services (list workspace-analysis-service
                    workspace-analysis-edit-service)
   #:handle-timer handle-timer
   #:handle-job handle-job))
