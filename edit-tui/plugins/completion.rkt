#lang racket

;;; edit-tui/plugins/completion.rkt —— 补全菜单（纯状态 + timer/job/overlay）
;;;
;;; 流程：
;;;   changes -> 立即收起弹窗，取消旧 timer，schedule 停顿延迟（接受候选后的下一次变化被 suppress）
;;;   timer   -> 停顿达到延迟后，本地候选同步开菜单 + 提交 completion job
;;;   job     -> 校验 request-id，更新候选 / docs 联动
;;;   菜单    -> overlay 显示候选；Up/Down/Tab/Enter/Esc；C-o 手动打开
;;;
;;; Racket 候选来自 workspace 跨 buffer 分析 / require 导出；C 支持 include 上下文。

(require (except-in racket/list range)
         racket/string
         "../api/value.rkt"
         "../api/plugin.rkt"
         "../api/query.rkt"
         "../api/layout.rkt"
         "../api/runtime.rkt"
         "../api/edit.rkt"
         "../api/display.rkt"
         "../api/session.rkt"
         (only-in "../api/lang/racket.rkt"
                  completion-prefix completion-at completion-insert-text
                  completion-filter completion-rank
                  completion-local-pool completion-pool
                  make-completion-context
                  workspace-doc)
         "../api/state-codec.rkt"
         "completion-display.rkt"
         (only-in "../api/lang/c.rkt"
                  c-completion-prefix c-completion-at c-include-context?
                  c-completion-pool c-completion-filter c-completion-rank))

(provide make-completion-plugin
         completion-plugin-state?
         completion-state-open?
         completion-state-candidates
         completion-state-index
         completion-state-request-id
         completion-state-timer-id
         completion-state-suppress-next?
         completion-state-popup-rect
         completion-service)

;; state = 命名记录 (completion-state (schema . 1) (target-vid . ...) ...)
;; popup-rect = #f | (x y w h)  （纯数据）
(define (cstate tv td ver prefix cands idx open? req tid al ac suppress
                popup inner scroll-start)
  (make-record 'completion-state
               (list (cons 'schema 1)
                     (cons 'target-vid tv)
                     (cons 'target-did td)
                     (cons 'target-version ver)
                     (cons 'prefix prefix)
                     (cons 'candidates cands)
                     (cons 'index idx)
                     (cons 'open? open?)
                     (cons 'request-id req)
                     (cons 'timer-id tid)
                     (cons 'anchor-line al)
                     (cons 'anchor-column ac)
                     (cons 'suppress-next? suppress)
                     (cons 'popup-rect popup)
                     (cons 'inner-width inner)
                     (cons 'scroll-start scroll-start))))
(define (cstate? x) (record? x 'completion-state))
(define (cs-ref ps key [default #f]) (record-ref ps key default))
(define (cs-set ps key v) (record-set ps key v))
(define (cs-set-many ps kvs) (record-set* ps kvs))

(define (completion-plugin-state? x) (cstate? x))
(define (completion-state-open? ps) (and (cstate? ps) (cs-ref ps 'open?)))
(define (completion-state-candidates ps) (and (cstate? ps) (cs-ref ps 'candidates)))
(define (completion-state-index ps) (and (cstate? ps) (cs-ref ps 'index)))
(define (completion-state-request-id ps) (and (cstate? ps) (cs-ref ps 'request-id)))
(define (completion-state-timer-id ps) (and (cstate? ps) (cs-ref ps 'timer-id)))
(define (completion-state-suppress-next? ps) (and (cstate? ps) (cs-ref ps 'suppress-next?)))
(define (completion-state-popup-rect ps) (and (cstate? ps) (cs-ref ps 'popup-rect)))

(define (completion-view-id world)
  (q-display-view-id-for world 'completion 'main))

(define (completion-display-id world)
  (q-display-id-for world 'completion 'main))

(define (empty-cstate)
  (cstate #f #f #f "" '() 0 #f #f #f 0 0 #f #f 1 0))

(define (rect->data r) (and r (list (rect-x r) (rect-y r) (rect-w r) (rect-h r))))
(define (data->rect x)
  (and (list? x) (= (length x) 4)
       (apply rect x)))

;;; ════════════════ 候选计算（纯；service 与本地首屏共用） ════════════════

(define (exact-prefix-first cands prefix)
  (define (exact? x) (string=? x prefix))
  (append (filter exact? cands)
          (filter (lambda (x) (not (exact? x))) cands)))

(define (doc-binding-of caps world did)
  (and did (program-doc-binding (caps-program caps) world did)))

;; 通过 doc-binding 用源文档的文本 / workspace / 资源生成原始候选池。
(define (source-candidate-pool snapshot source-did mode line local-only? [cache #f])
  (define doc (q-doc snapshot source-did))
  (define text (and doc (doc-text doc)))
  (cond
    [(or (not doc) (not text)) '()]
    [else
     (case mode
       [(racket)
        (define res (q-resource-for-doc snapshot source-did))
        (define path (and res (resource-path res)))
        (define ws (q-workspace snapshot))
        (define open (q-open-texts snapshot))
        (define ctx
          (with-handlers ([exn:fail? (lambda (_) #f)])
            (make-completion-context
             path text
             #:open (if (and ws (workspace-doc ws source-did))
                        (hash)
                        (open-texts->hash open))
             #:workspace ws
             #:id source-did
             #:line line)))
        (cond
          [(not ctx) '()]
          [local-only? (completion-local-pool ctx)]
          [else (completion-pool ctx cache)])]
       [(c) (c-completion-pool text)]
       [else '()])]))

;; 把源语言候选翻译成 mirror 语言候选，再按 mirror 当前 prefix 过滤排序。
(define (bound-candidates binding source-cands prefix)
  (define to-mirror (doc-binding-word->mirror binding))
  (define translated
    (remove-duplicates
     (for/list ([c (in-list source-cands)])
       (define t (to-mirror c))
       (if (string? t) t c))))
  (define mode (doc-binding-mode binding))
  (define filtered
    (case mode
      [(c) (c-completion-filter translated prefix)]
      [else (completion-filter translated prefix)]))
  (define ranked
    (case mode
      [(c) (c-completion-rank filtered)]
      [else (completion-rank filtered)]))
  (exact-prefix-first ranked prefix))

;; request = (list did version line col local-only? [binding-data])；
;; binding-data = (list 'doc-binding source-did source-version mode)。
;; 绑定文档的 job 返回源语言完整候选池，由主线程翻译/过滤。
(define (compute-candidates snapshot payload [cache #f])
  (define binding-data (and (= (length payload) 6) (list-ref payload 5)))
  (define-values (did version line col local-only?)
    (apply values (if binding-data (take payload 5) payload)))
  (define doc (q-doc snapshot did))
  (cond
    [(or (not doc)
         (not (equal? (q-doc-content-version snapshot did) version)))
     '()]
    [binding-data
     (define source-did (list-ref binding-data 1))
     (define source-version (list-ref binding-data 2))
     (define mode (list-ref binding-data 3))
     (cond
       [(not (equal? (q-doc-content-version snapshot source-did) source-version))
        '()]
       [else
        (source-candidate-pool snapshot source-did mode line local-only? cache)])]
    [else
     (define mode (q-doc-mode snapshot did))
     (define res (q-resource-for-doc snapshot did))
     (define path (and res (resource-path res)))
     (define ws (q-workspace snapshot))
     (define open (q-open-texts snapshot))
     (define text (doc-text doc))
     (with-handlers ([exn:fail? (lambda (_) '())])
       (case mode
         [(c) (c-completion-at path text line col #:local-only? local-only?)]
         [(racket)
          (completion-at path text line col
                         #:open (if (and ws (workspace-doc ws did))
                                    (hash)
                                    (open-texts->hash open))
                         #:workspace ws
                         #:id did
                         #:local-only? local-only?
                         #:cache cache)]
         [else '()]))]))

(define (completion-service snapshot payload [cache #f])
  (compute-candidates snapshot payload cache))
(define completion-service-obj (service 'completion completion-service))

;; 候选可以包含 prefix 本身；只有存在“更长/其他候选”时才弹菜单。
(define (has-other-candidates? candidates prefix)
  (for/or ([c (in-list candidates)])
    (not (string=? c prefix))))

;;; ════════════════ 目标 / 前缀 ════════════════

(define (current-target caps world)
  (define vid (q-focus-view-id world))
  (define did (and vid (q-view-doc-id world vid)))
  (define doc (and did (q-doc world did)))
  (define binding (and did (doc-binding-of caps world did)))
  (define mode (or (and binding (doc-binding-mode binding))
                   (and did (q-doc-mode world did))))
  (and vid did doc
       (or (eq? (doc-role doc) 'user) binding)
       (memq mode '(racket c))
       (list vid did mode binding)))

(define (prefix-at world vid mode)
  (define text (q-view-text world vid))
  (define line (q-view-point-line world vid))
  (define col (q-view-point-column world vid))
  (cond
    [(or (not text) (not line) (not col)) #f]
    [(eq? mode 'c) (c-completion-prefix text line col)]
    [else (completion-prefix text line col)]))

(define (empty-prefix-ok? world vid mode)
  (and (eq? mode 'c)
       (let ([text (q-view-text world vid)]
             [line (q-view-point-line world vid)]
             [col (q-view-point-column world vid)])
         (and text line col (c-include-context? text line col)))))

;; 自动补全只允许在“输入/删除后的原位置”触发：光标移动 / 焦点切换后不触发。
(define (anchor-moved? world ps)
  (define vid (cs-ref ps 'target-vid))
  (define line (cs-ref ps 'anchor-line))
  (define col (cs-ref ps 'anchor-column))
  (cond
    [(not vid) #t]
    [else
     (define cur-line (q-view-point-line world vid))
     (define cur-col (q-view-point-column world vid))
     (or (not (equal? cur-line line))
         (not (equal? cur-col col))
         (not (equal? (q-focus-view-id world) vid)))]))

;; 自动触发时，光标前一个字符必须是字母（数字 / 标点 / 空白后不弹补全）。
(define (cursor-after-letter? world vid)
  (define lines (q-view-lines world vid))
  (define line (q-view-point-line world vid))
  (define col (q-view-point-column world vid))
  (and lines line col
       (exact-nonnegative-integer? line)
       (exact-nonnegative-integer? col)
       (< line (length lines))
       (positive? col)
       (let* ([s (list-ref lines line)]
              [c (min col (string-length s))])
         (and (positive? c)
              (char-alphabetic? (string-ref s (sub1 c)))))))

(define completion-delay-ms 600)

(define (clear-popup-fields ps)
  (cs-set-many ps (list (cons 'popup-rect #f)
                        (cons 'inner-width 1)
                        (cons 'scroll-start 0))))

;; 只清掉菜单内容 / 显隐 / 请求，不动 timer-id（供输入期间隐藏、保留新排的 timer）。
(define (hide-state ps)
  (if (not (cstate? ps))
      ps
      (cs-set-many ps (list (cons 'candidates '()) (cons 'index 0) (cons 'open? #f)
                            (cons 'request-id #f) (cons 'popup-rect #f)
                            (cons 'inner-width 1) (cons 'scroll-start 0)))))

(define (close-state ps)
  (if (not (cstate? ps))
      ps
      (cs-set (hide-state ps) 'timer-id #f)))

(define (focused-target? world ps)
  (and (cstate? ps)
       (cs-ref ps 'open?)
       (cs-ref ps 'target-vid)
       (equal? (cs-ref ps 'target-vid) (q-focus-view-id world))))

;;; ════════════════ 打开 / 提交 job ════════════════

(define (docs-show-actions caps name)
  (if (and name (program-action-handler (caps-program caps) 'docs/show))
      ;; 标记 'follow：这是补全菜单选中候选的联动预览，不应被文档查询失败回退
      ;; 拉回上一个候选的旧文档；是否覆盖显示仍由 docs 锁定状态决定。
      (list (action 'docs/show name 'follow))
      '()))

(define (open-completion! caps world ps vid did mode
                           #:force-open? [force-open? #f])
  (cond
    [(not (cstate? ps)) (values world ps '())]
    [else
     (define doc (q-doc world did))
     (define version (and doc (doc-content-version doc)))
     (define prefix (prefix-at world vid mode))
     (cond
       [(or (not prefix)
            (and (zero? (string-length prefix))
                 (not (empty-prefix-ok? world vid mode))))
        (values world (close-state ps) '())]
       [else
        (define line (q-view-point-line world vid))
        (define col (q-view-point-column world vid))
        (define binding (doc-binding-of caps world did))
        (define local
          (if binding
              (bound-candidates
               binding
               (source-candidate-pool world
                                      (doc-binding-source-doc-id binding)
                                      (doc-binding-mode binding)
                                      line #t)
               prefix)
              (compute-candidates world (list did version line col #t))))
        (define open? (and (pair? local)
                           (or force-open?
                               (has-other-candidates? local prefix))))
        (define c1
          (cs-set-many (empty-cstate)
                       (list (cons 'target-vid vid)
                             (cons 'target-did did)
                             (cons 'target-version version)
                             (cons 'prefix prefix)
                             (cons 'candidates local)
                             (cons 'index 0)
                             (cons 'open? open?)
                             (cons 'anchor-line line)
                             (cons 'anchor-column col))))
        (define full-payload
          (if binding
              (let ([source-did (doc-binding-source-doc-id binding)])
                (list did version line col #f
                      (list 'doc-binding
                            source-did
                            (q-doc-content-version world source-did)
                            (doc-binding-mode binding))))
              (list did version line col #f)))
        (define-values (w1 fx1 job)
          (submit-job! caps world 'completion full-payload
                       (list 'completion version)))
        ;; 没有其它候选（只有当前输入本身）时也发 docs/show：
        ;; 这样文档面板会跟随输入更新，而不是停留在旧词上。
        (define actions
          (if (pair? local)
              (docs-show-actions caps (car local))
              '()))
        (values w1
                (cs-set c1 'request-id (job-id job))
                (append fx1 actions))])]))

;;; ════════════════ timer ════════════════

(define (handle-timer caps world ps ev)
  (define tid (list-ref ev 1))
  (cond
    [(not (cstate? ps)) (values world ps '())]
    [(not (equal? tid (cs-ref ps 'timer-id))) (values world ps '())]
    [else
     (define ps1 (cs-set ps 'timer-id #f))
     (cond
       [(or (q-input world) (q-modal world)) (values world ps1 '())]
       [else
        (define target (current-target caps world))
        (cond
          [(not target) (values world (close-state ps1) '())]
          [else
           (define-values (vid did mode _binding) (apply values target))
           (cond
             [(or (anchor-moved? world ps1)
                  (not (cursor-after-letter? world vid)))
              (values world (close-state ps1) '())]
             [else
              (open-completion! caps world ps1 vid did mode)])])])]))

;;; ════════════════ changes hook ════════════════

(define (handle-changes caps world ctx ps)
  (cond
    [(not (cstate? ps)) (values world ps '())]
    [(cs-ref ps 'suppress-next?)
     (values world (cs-set ps 'suppress-next? #f) '())]
    [else
     (define did (change-context-doc-id ctx))
     (define version (q-doc-content-version world did))
     (define fvid (q-focus-view-id world))
     (define fdid (and fvid (q-view-doc-id world fvid)))
     (cond
       [(or (not fvid) (not (equal? did fdid))) (values world ps '())]
       [else
        ;; 文本一变化，旧的 completion job 结果就过期了；清掉 request-id，
        ;; 防止旧 prefix 的候选在稍后返回时把文档面板拉回去。
        (define base
          (cs-set-many ps (list (cons 'target-vid fvid)
                                (cons 'target-did did)
                                (cons 'target-version version)
                                (cons 'anchor-line (q-view-point-line world fvid))
                                (cons 'anchor-column (q-view-point-column world fvid)))))
        ;; 用户还在继续输入：先收起当前弹窗（若开着），等停顿达到延迟后再重开。
        (define ps1 (hide-state base))
        (define binding (doc-binding-of caps world did))
        (define mode (or (and binding (doc-binding-mode binding))
                         (q-doc-mode world did)))
        (cond
          [(not (memq mode '(racket c)))
           (define old-tid (cs-ref ps1 'timer-id))
           (values world (cs-set ps1 'timer-id #f)
                   (if old-tid (list (effect 'timer/cancel old-tid)) '()))]
          [else
           (define old-tid (cs-ref ps1 'timer-id))
           (define-values (w1 fx1 tid) (schedule-timer! world completion-delay-ms))
           (define ps2 (cs-set ps1 'timer-id tid))
           (values w1 ps2
                   (append (if old-tid (list (effect 'timer/cancel old-tid)) '())
                           fx1))])])]))

;;; ════════════════ job handler ════════════════

(define (handle-job caps world ps ev)
  (define kind (list-ref ev 2))
  (define result (list-ref ev 3))
  (define id (list-ref ev 1))
  (cond
    [(not (cstate? ps)) (values world ps '())]
    [(not (eq? kind 'completion)) (values world ps '())]
    [(not (equal? id (cs-ref ps 'request-id))) (values world ps '())]
    [(job-error? result)
     (values world (cs-set ps 'request-id #f) '())]
    [(not (and (list? result) (andmap string? result)))
     (values world (cs-set ps 'request-id #f) '())]
    [(null? result)
     (values world (close-state (cs-set ps 'request-id #f)) '())]
    [else
     (define prefix (cs-ref ps 'prefix))
     (define target-did (cs-ref ps 'target-did))
     (define binding (and target-did (doc-binding-of caps world target-did)))
     (define candidate-pool
       (if binding
           (bound-candidates binding result prefix)
           result))
     (cond
       [(null? candidate-pool)
        (values world (close-state (cs-set ps 'request-id #f)) '())]
       [else
        (define old-cands (cs-ref ps 'candidates '()))
        (define old-idx (cs-ref ps 'index))
        (define old-selected
          (and (pair? old-cands)
               (list-ref old-cands (min old-idx (sub1 (length old-cands))))))
        (define idx (min old-idx (sub1 (length candidate-pool))))
        ;; 手动 C-o 已打开的菜单即使最终只有当前词本身也保持显示。
        (define open? (or (cs-ref ps 'open?)
                          (has-other-candidates? candidate-pool prefix)))
        (define ps*
          (cs-set-many (cs-set ps 'request-id #f)
                       (list (cons 'candidates candidate-pool)
                             (cons 'index idx)
                             (cons 'open? open?))))
        (define selected (list-ref candidate-pool idx))
        ;; 选中项没变就不重复发 docs/show，避免同一个词重复排队查询。
        (define actions
          (if (not (equal? old-selected selected))
              (docs-show-actions caps selected)
              '()))
        (values world ps* actions)])]))

;;; ════════════════ 显示同步（纯显示逻辑在 completion-display.rkt） ════════════════

(define (sync-completion caps world ps)
  (cond
    [(not (cstate? ps)) (values world ps '())]
    [else
     (define tid (cs-ref ps 'timer-id))
     (cond
       [(and tid (anchor-moved? world ps))
        ;; 光标移动 / 焦点切换会取消尚未触发的自动补全 timer。
        (values world (cs-set ps 'timer-id #f)
                (list (effect 'timer/cancel tid)))]
       [else
        (define-values (world* disp)
          (display-ensure! world 'completion 'main #:name "*completion*"))
        (cond
          [(not (cs-ref ps 'open?))
           (define ps* (if (cs-ref ps 'popup-rect) (clear-popup-fields ps) ps))
           (define-values (w1 _changed?)
             (display-write! world* disp '("") (list #f)))
           (values w1 ps* '())]
          [else
           (define vid (cs-ref ps 'target-vid))
           (define did (cs-ref ps 'target-did))
           (define version (and did (q-doc-content-version world* did)))
           (define line (and vid (q-view-point-line world* vid)))
           (define col (and vid (q-view-point-column world* vid)))
           (define fvid (q-focus-view-id world*))
           (cond
             [(or (not vid) (not version) (not line) (not col))
              (values world* (close-state ps) '())]
             [(not (equal? version (cs-ref ps 'target-version)))
              (values world* (close-state ps) '())]
             [(or (not (equal? line (cs-ref ps 'anchor-line)))
                  (not (equal? col (cs-ref ps 'anchor-column))))
              (values world* (close-state ps) '())]
             [(and fvid (not (equal? fvid vid)))
              (values world* (close-state ps) '())]
             [else
              (define cands (cs-ref ps 'candidates))
              (cond
                [(null? cands) (values world* (close-state ps) '())]
                [else
                 (define idx (min (cs-ref ps 'index) (sub1 (length cands))))
                 (define content (q-content-rect world*))
                 (define pos
                   (and content vid
                        (world-view-point->screen world* vid
                                                  (cs-ref ps 'anchor-line)
                                                  (cs-ref ps 'anchor-column))))
                 (define layout
                   (layout-popup cands idx content pos (cs-ref ps 'scroll-start 0)))
                 (cond
                   [(not layout)
                    (values world* (clear-popup-fields ps) '())]
                   [else
                    (define ps*
                      (cs-set-many ps
                                   (list (cons 'index idx)
                                         (cons 'popup-rect
                                               (rect->data (popup-layout-rect layout)))
                                         (cons 'inner-width (popup-layout-inner-width layout))
                                         (cons 'scroll-start (popup-layout-scroll-start layout)))))
                    (define-values (w1 _changed?)
                      (display-write! world*
                                      disp
                                      (popup-layout-lines layout)
                                      (popup-layout-faces layout)))
                    (define-values (w2 _ok?)
                      (display-set-cursor! w1
                                           disp
                                           (popup-layout-cursor-row layout)
                                           #:column 0))
                    (values w2 ps* '())])])])])])]))

;;; ════════════════ 命令 ════════════════

(define (move-index ps step)
  (define n (length (cs-ref ps 'candidates)))
  (if (zero? n)
      ps
      (cs-set ps 'index (modulo (+ (cs-ref ps 'index) step) n))))

(define (move-selection caps world ps step)
  (cond
    [(or (not (cstate? ps))
         (not (cs-ref ps 'open?))
         (null? (cs-ref ps 'candidates)))
     (values world ps '())]
    [else
     (define ps* (move-index ps step))
     (define idx (cs-ref ps* 'index))
     (values world ps*
             (docs-show-actions caps (list-ref (cs-ref ps* 'candidates) idx)))]))

(define (accept-command caps world ps)
  (define cands (cs-ref ps 'candidates))
  (define idx (cs-ref ps 'index))
  (define cand (and (pair? cands) (< idx (length cands)) (list-ref cands idx)))
  (cond
    [(not cand)
     (values world (close-state ps) '())]
    [else
     (define vid (cs-ref ps 'target-vid))
     (define prefix (cs-ref ps 'prefix))
     (define ins (completion-insert-text cand prefix))
     (define ps* (cs-set-many (close-state ps)
                              (list (cons 'suppress-next? #t))))
     (cond
       [(zero? (string-length ins)) (values world ps* '())]
       [else
        (define-values (w1 fx1)
          (surface-insert! caps world vid ins))
        (values w1 ps* fx1)])]))

(define (manual-open-command caps world ps)
  (define-values (world* _disp)
    (display-ensure! world 'completion 'main #:name "*completion*"))
  (define target (current-target caps world*))
  (cond
    [(not target)
     (values (flash-world world* "completion: focus is not Racket/C editor") ps '())]
    [else
     (define-values (vid did mode _binding) (apply values target))
     (open-completion! caps world* ps vid did mode #:force-open? #t)]))

;;; ════════════════ overlay / plugin ════════════════

(define (overlay-fn world ps)
  (cond
    [(not (and (cstate? ps) (cs-ref ps 'open?) (cs-ref ps 'popup-rect))) '()]
    [else
     (define r (data->rect (cs-ref ps 'popup-rect)))
     (define target-vid (cs-ref ps 'target-vid))
     (define pvid (completion-view-id world))
     (cond
       [(or (not r) (not pvid)
            (not (equal? (q-focus-view-id world) target-vid))) '()]
       [else
        (list (make-editor-overlay pvid r
                                   #:anchor-view-id target-vid
                                   #:face 'float-border
                                   #:deep 100
                                   #:weight 100))])]))

(define (guarded-open world ps)
  (focused-target? world ps))

(define (make-completion-plugin)
  ;; worker / shell 显式持有的候选缓存（module-paths / module-exports）。
  (define service-cache (make-hash))
  (define service-lock (make-semaphore 1))
  (define cached-service
    (service 'completion
             (lambda (snapshot payload)
               (call-with-semaphore
                service-lock
                (lambda () (completion-service snapshot payload service-cache))))))
  (define (guarded-command run)
    (make-guarded-command
     #:when (lambda (caps world ps) (guarded-open world ps))
     #:run run))
  (define (close-command caps world ps)
    (values world (close-state ps) '()))
  (define commands
    (list
     (command-group
      'global
      (keys
       [(key 'o 'ctrl) manual-open-command]))
     (command-group
      'completion
      (keys
       [(key 'up)
        (guarded-command
         (lambda (caps world ps) (move-selection caps world ps -1)))]
       [(key 'down)
        (guarded-command
         (lambda (caps world ps) (move-selection caps world ps 1)))]
       [(key 'tab)
        (guarded-command
         (lambda (caps world ps) (move-selection caps world ps 1)))]
       [(key 'enter)
        (guarded-command
         (lambda (caps world ps) (accept-command caps world ps)))]
       [(key 'escape) (guarded-command close-command)]
       [(key 'g 'ctrl) (guarded-command close-command)]))))
  (make-plugin
   #:id 'completion
   #:state (empty-cstate)
   #:theme
   (list
    (list 'completion (style (rgb 200 200 200) #f '()))
    (list 'completion-item (style (rgb 200 200 200) #f '()))
    (list 'completion-selected (style (rgb 10 10 10) (rgb 120 180 240) '(bold))))
   #:help-lines
   (list
    "Completion"
    "  C-o              手动打开补全（Racket / C）"
    "  Up / Down        移动候选"
    "  Tab              下一个候选"
    "  Enter            接受候选"
    "  Esc / C-g        关闭补全")
   #:commands commands
   #:sync sync-completion
   #:overlays overlay-fn
   #:key-owner (lambda (world ps)
                 (and (cstate? ps)
                      (cs-ref ps 'open?)
                      'completion))
   #:services (list cached-service)
   #:hooks
   (list (make-hook #:owner 'completion #:id 'retrigger
                    #:operation 'changes #:phase 'observe #:priority 50
                    #:fn handle-changes))
   #:handle-timer handle-timer
   #:handle-job handle-job))
