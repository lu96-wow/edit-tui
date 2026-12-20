#lang racket

(require rackunit
         racket/file
         racket/path
         racket/string
         "../edit-tui/app/bootstrap.rkt"
         "../edit-tui/core/model/world.rkt"
         "../edit-tui/core/model/query.rkt"
         "../edit-tui/core/model/resource.rkt"
         "../edit-tui/core/model/session.rkt"
         "../edit-tui/core/model/program.rkt"
         "../edit-tui/core/ops/step.rkt"
         "../edit-tui/core/ops/surface.rkt"
         "../edit-tui/core/ops/workflow.rkt"
         "../edit-tui/plugins/workspace.rkt"
         "../edit-tui/host/effects.rkt"
         "../edit-tui/core/api.rkt"
         "../edit-tui/core/job/api.rkt"
         "../edit-tui/lang/racket/api.rkt"
         "../edit-tui/lang/racket/parse/codec.rkt"
         "../edit-tui/api/lang/source.rkt")

(define (step-one program w ev)
  (step (make-caps program) w ev))

(define (sexpr-pure? x)
  (cond
    [(or (number? x) (string? x) (symbol? x) (boolean? x) (char? x) (bytes? x)
         (null? x) (void? x)) #t]
    [(pair? x) (and (sexpr-pure? (car x)) (sexpr-pure? (cdr x)))]
    [(vector? x) (for/and ([v (in-vector x)]) (sexpr-pure? v))]
    [(hash? x) (for/and ([(k v) (in-hash x)])
                 (and (sexpr-pure? k) (sexpr-pure? v)))]
    [else #f]))

;;; ════════════════ 1. 同步 workspace：完整 analysis + 增量编辑 ════════════════

(define sample
  (string-append "#lang racket\n"
                 "(provide answer)\n"
                 "(define (answer x)\n"
                 "  (let ([secret x]) secret))\n"))

(define-values (program w0)
  (bootstrap #:initial-text sample
             #:initial-name "main.rkt"
             #:initial-path "/tmp/edit-workspace-main.rkt"
             #:plugins (list workspace-plugin)
             #:screen (rect 0 0 80 24)))
(define caps (make-caps program))

(define-values (w1 _fx1) (step caps w0 (list 'resize 80 24)))
;; 光标移动不是编辑：源码快照对象应复用，不能被 prune 后重建。
(define snap1 (source-store-ref (q-sources w1) (source-id 'buffer editor-doc-id)))
(check-true (and snap1 #t))
(define-values (w1-moved _fx1-moved) (step caps w1 (list 'key (key 'down))))
(define snap2 (source-store-ref (q-sources w1-moved) (source-id 'buffer editor-doc-id)))
(check-eq? snap1 snap2)
(define ws1 (q-workspace w1))
(check-true (and (workspace? ws1) #t))
(define e1 (workspace-doc ws1 editor-doc-id))
(check-true (and e1 #t))
(check-equal? (document-entry-version e1) (q-doc-version w1 editor-doc-id))
(check-equal? (document-entry-path e1)
              (workspace-normalize-path "/tmp/edit-workspace-main.rkt"))
(define analysis1 (workspace-analysis ws1 editor-doc-id))
(check-equal? (module-analysis-lang analysis1) 'racket)
(check-true (and (member 'answer (module-analysis-definitions analysis1)) #t))
(check-true (and (member "answer" (module-analysis-provides analysis1)) #t))
(check-true (and (member "secret" (module-analysis-bindings analysis1)) #t))
(define full1 (analyze-source "/tmp/edit-workspace-main.rkt" sample))
(check-equal? (module-analysis-definitions analysis1)
              (module-analysis-definitions full1))
(check-equal? (module-analysis-provides analysis1)
              (module-analysis-provides full1))
(check-equal? (module-analysis-requires analysis1)
              (module-analysis-requires full1))

;; 编辑：同步路径直接增量更新，不等下一次 sync。
(define-values (w2 _u2) (surface-set-point! caps w1 editor-vid 4 0))
(define-values (w3 _fx3)
  (surface-insert! caps w2 editor-vid "(define (added-name) 7)\n"))
(define text3 (q-doc-text w3 editor-doc-id))
(define analysis3 (workspace-analysis (q-workspace w3) editor-doc-id))
(define full3 (analyze-source "/tmp/edit-workspace-main.rkt" text3))
(check-equal? (module-analysis-definitions analysis3)
              (module-analysis-definitions full3))
(check-true (and (member 'added-name (module-analysis-definitions analysis3)) #t))
(check-equal? (module-analysis-bindings analysis3)
              (module-analysis-bindings full3))
(check-equal? (module-analysis-provides analysis3)
              (module-analysis-provides full3))
(check-equal? (document-entry-version
               (workspace-doc (q-workspace w3) editor-doc-id))
              (q-doc-version w3 editor-doc-id))

;;; ════════════════ 2. 跨 buffer：require 本地 buffer / docs 本地定义 ════════════════

(define root (make-temporary-directory))
(define dep-path (path->string (simplify-path (build-path root "dep.rkt"))))
(define main-path (path->string (simplify-path (build-path root "main.rkt"))))
(define dep-text
  "#lang racket\n(provide dep-name)\n(define (dep-name x)\n  (+ x 1))\n")
(define main-text
  "#lang racket\n(require \"dep.rkt\")\n(define x dep-)\n")
(display-to-file dep-text dep-path #:exists 'truncate)
(display-to-file main-text main-path #:exists 'truncate)

(define-values (program2 wa)
  (bootstrap #:initial-text main-text
             #:initial-name "main.rkt"
             #:initial-path main-path
             #:plugins (list workspace-plugin)
             #:screen (rect 0 0 80 24)))
(define caps2 (make-caps program2))
(define-values (wb _fxb) (open-file! caps2 wa dep-path))
(define req
  (for/first ([e (in-list _fxb)]
              #:when (and (pair? e) (eq? (car e) 'effect) (eq? (cadr e) 'fs/read)))
    (caddr e)))
(define-values (wc _fxc) (step caps2 wb (list 'io-result req #t dep-text)))
(define dep-res (resources-find-path (q-resources wc) dep-path))
(check-true (and dep-res #t))
(define dep-did (resource-doc-id dep-res))
(define-values (wd _fxd) (step caps2 wc (list 'resize 80 24)))
(define ws2 (q-workspace wd))
(check-true (and (workspace-doc ws2 editor-doc-id) #t))
(check-true (and (workspace-doc ws2 dep-did) #t))
(check-true (and (member "dep-name" (workspace-imported-names ws2 editor-doc-id)) #t))
(check-true (and (member "dep-name" (workspace-export-names ws2 dep-did)) #t))
(define hit (workspace-local-def ws2 editor-doc-id "dep-name"))
(check-true (and hit #t))
(check-equal? (car hit) dep-did)
(check-true (string-contains? (cdr hit) "(define (dep-name x)"))
;; completion 直接消费 workspace 分析结果（跨 buffer，无需重新解析）。
(define cands
  (completion-at main-path main-text 2 12 #:workspace ws2 #:id editor-doc-id))
(check-true (and (member "dep-name" cands) #t))

;; buffer 优先于磁盘：在 dep 的 buffer 里追加导出，workspace 跟着更新。
(define dep-view
  (for/first ([vid (in-list (q-view-ids-for-doc wd dep-did))]) vid))
(define-values (we _ue) (surface-set-point! caps2 wd dep-view 4 0))
(define-values (wf _fxf)
  (surface-insert! caps2 we dep-view "(provide buffer-only)\n(define (buffer-only) 9)\n"))
(define ws3 (q-workspace wf))
(check-true (and (member "buffer-only" (workspace-export-names ws3 dep-did)) #t))
(check-true (and (member "buffer-only"
                         (workspace-local-pool ws3 dep-did)) #t))

;; 关闭 dep：workspace 移除。
(define dep-rid (resource-id dep-res))
(define-values (wg _fxg) (close-resource! caps2 wf dep-rid))
(define-values (wh _fxh) (step caps2 wg (list 'resize 80 24)))
(check-false (workspace-doc (q-workspace wh) dep-did))
(check-true (and (workspace-doc (q-workspace wh) editor-doc-id) #t))
(delete-directory/files root)

;;; ════════════════ 3. world S-expr 可序列化（analysis codec） ════════════════

(define (world-sexpr-roundtrip w)
  (define sx (world->sexpr w))
  (check-true (sexpr-pure? sx))
  (define w* (sexpr->world sx))
  (check-equal? (world->sexpr w*) sx)
  w*)

(define wx (world-sexpr-roundtrip w3))
(check-true (and (member 'added-name
                      (module-analysis-definitions
                       (workspace-analysis (q-workspace wx) editor-doc-id))) #t))

;;; ════════════════ 4. 异步：debounce timer -> incremental job -> CAS 安装 ════════════════

(let ()
  (define-values (aprogram aw0)
    (bootstrap #:initial-text "#lang racket\n(define (first) 1)\n"
               #:initial-name "async.rkt"
               #:initial-path "/tmp/edit-workspace-async.rkt"
               #:plugins (list workspace-plugin)
               #:async? #t
               #:screen (rect 0 0 80 24)))
  (define acaps (make-caps aprogram))
  (define registry (program-service-registry aprogram))

  (define (finish-jobs w fx)
    (define events (run-effects fx registry))
    (for/fold ([cur w]) ([ev (in-list events)])
      (define-values (w* _fx*) (step acaps cur ev))
      w*))

  ;; 初次 sync：没有 changes，走全量 job。
  (define-values (aw1 afx1) (step acaps aw0 (list 'resize 80 24)))
  (define full-job
    (for/first ([e (in-list afx1)]
                #:when (and (pair? e) (eq? (car e) 'effect)
                            (eq? (cadr e) 'job/submit)
                            (eq? (cadddr e) 'workspace-analysis)))
      e))
  (check-true (and full-job #t))
  (check-equal? (list-ref full-job 5) (list editor-doc-id (q-doc-version aw1 editor-doc-id)))
  (define aw2 (finish-jobs aw1 afx1))
  (check-true (and (workspace-doc (q-workspace aw2) editor-doc-id) #t))
  (define av2 (document-entry-version (workspace-doc (q-workspace aw2) editor-doc-id)))

  ;; 编辑两次：旧 timer 被取消，只提交最新目标版本。
  (define-values (aw2p _uu) (surface-set-point! acaps aw2 editor-vid 2 0))
  (define-values (aw3 fx-edit1) (step acaps aw2p (list 'key (key 'x))))
  (define timer1
    (for/first ([e (in-list fx-edit1)]
                #:when (and (pair? e) (eq? (car e) 'effect)
                            (eq? (cadr e) 'timer/schedule)))
      e))
  (check-true (and timer1 #t))
  (define tid1 (caddr timer1))
  (define-values (aw4 fx-edit2) (step acaps aw3 (list 'key (key 'y))))
  (define timer2
    (for/first ([e (in-list fx-edit2)]
                #:when (and (pair? e) (eq? (car e) 'effect)
                            (eq? (cadr e) 'timer/schedule)))
      e))
  (check-true (and timer2 #t))
  (define tid2 (caddr timer2))
  (check-not-equal? tid1 tid2)
  (check-true
   (for/or ([e (in-list fx-edit2)])
     (and (pair? e) (eq? (car e) 'effect)
          (eq? (cadr e) 'timer/cancel) (equal? (caddr e) tid1))))
  ;; workspace 仍停留在上一次安装版本。
  (check-equal? (document-entry-version
                 (workspace-doc (q-workspace aw4) editor-doc-id)) av2)

  ;; 旧 timer 事件被忽略，最新 timer 提交 edit job。
  (define-values (aw5 _fx5) (step acaps aw4 (list 'timer tid1)))
  (check-equal? (length (session-pending-jobs (world-session aw5))) 0)
  (define-values (aw6 fx-editjob) (step acaps aw5 (list 'timer tid2)))
  (define edit-job
    (for/first ([e (in-list fx-editjob)]
                #:when (and (pair? e) (eq? (car e) 'effect)
                            (eq? (cadr e) 'job/submit)
                            (eq? (cadddr e) 'workspace-analysis-edit)))
      e))
  (check-true (and edit-job #t))
  (define target-ver (q-doc-version aw6 editor-doc-id))
  (check-equal? (list-ref edit-job 5) (list editor-doc-id target-ver))
  (define aw7 (finish-jobs aw6 fx-editjob))
  (define ae7 (workspace-doc (q-workspace aw7) editor-doc-id))
  (check-equal? (document-entry-version ae7) target-ver)
  (define atext7 (q-doc-text aw7 editor-doc-id))
  (define afull7 (analyze-source "/tmp/edit-workspace-async.rkt" atext7))
  (check-equal? (module-analysis-definitions (workspace-analysis (q-workspace aw7) editor-doc-id))
                (module-analysis-definitions afull7))
  (check-equal? (module-analysis-bindings (workspace-analysis (q-workspace aw7) editor-doc-id))
                (module-analysis-bindings afull7))

  ;; 过期 job 结果丢弃（错误 request-id / 旧版本）。
  (define before-ws (q-workspace aw7))
  (define fake-id 9999)
  (define fake-result
    (module-analysis->sexpr (analyze-source #f "#lang racket\n(define (stale) 0)\n")))
  (define-values (aw8 _fx8)
    (step acaps aw7 (list 'job-result fake-id 'workspace-analysis
                          fake-result (list editor-doc-id 0))))
  (check-equal? (q-workspace aw8) before-ws))

;;; ════════════════ 点对 S-expr（.rktd）分析全函数 ════════════════
(let ()
  (define rktd-text
    (string-append
     ";; source config\n"
     "(keymap\n"
     "  (feature . core)\n"
     "  (plugin . #f)\n"
     "  (groups\n"
     "    ((id . core.global)\n"
     "     (commands\n"
     "       ((command . core/help)\n"
     "        (scope . global)\n"
     "        (keys \"C-x h\")\n"
     "        (help (en . \"Help\") (zh-CN . \"帮助\")))))))\n"))
  (check-true (module-analysis? (analyze-source "/tmp/config.rktd" rktd-text)))
  (define-values (p w0)
    (bootstrap #:initial-text rktd-text
               #:initial-name "config.rktd"
               #:initial-path "/tmp/config.rktd"
               #:plugins (list workspace-plugin)
               #:screen (rect 0 0 80 24)))
  (define-values (w1 _fx1) (step-one p w0 (list 'resize 80 24)))
  (check-equal? (q-errors w1) '())
  (check-true (and (workspace-doc (q-workspace w1) editor-doc-id) #t)))

(displayln "edit-tui-test/workspace-parity.rkt: ok")
