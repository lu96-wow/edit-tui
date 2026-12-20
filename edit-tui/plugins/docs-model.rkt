#lang racket

(require racket/string
         "../rebuild/messages/catalogs.rkt")

(define docs-empty-text
  (hash-ref (catalog-for-locale "en") 'docs.empty-text))
(define docs-doc-header
  (hash-ref (catalog-for-locale "en") 'docs.doc-header))
(define docs-query-failed-text
  (hash-ref (catalog-for-locale "en") 'docs.query.failed-text))

;;; edit-tui/plugins/docs-model.rkt —— docs 面板状态与 FIFO 文档队列（纯）
;;;
;;; lines / faces / name 是当前显示内容；entries / index 是已成功查询的文档
;;; 历史队列（从旧到新）。导航只改 index，不会重排 entries；新文档永远追加到
;;; 队尾，超过上限从队首淘汰未锁定的条目。锁定条目不会被淘汰。
;;;
;;; 查询状态与显示状态分开：
;;;   · name/lines/faces = 当前显示；request-id/request-name/request-mode = 当前异步请求；
;;;   · 锁定只约束自动/补全联动结果，且是否显示在结果到达时按当时锁定状态判断；
;;;   · request-mode：'manual（强制查询）/ 'auto（普通查询）/ 'follow（补全联动）；
;;;   · pending-* 用于查询失败回退：开始查询时先显示本地预览，如果最终查询失败，
;;;     且之前有文档内容，就恢复之前的显示（补全联动失败则直接跟随当前候选）。

(provide (struct-out docs-entry)
         (struct-out docs-auto-lock)
         (struct-out docs-state)
         empty-docs-state
         docs-faces
         docs-queue-limit
         make-docs-entry
         docs-result-missing?
         docs-has-content?
         docs-current-entry
         docs-state-show-index
         docs-history-step
         docs-history-add
         docs-history-toggle-lock
         docs-state-set-preview
         docs-state-fail-query
         docs-state-show-failure
         docs-state-restore-pending
         docs-state-pending-silent
         docs-state-clear-pending
         docs-state-locked?
         docs-state-effective-locked?
         docs-state-set-pending-auto-lock
         docs-state-apply-pending-auto-lock
         docs-state-prune-auto-locks
         docs-state->sexpr docs-sexpr->state)

(define docs-queue-limit 20)

(struct docs-entry
  (name
   lines
   faces
   locked?
   auto-lock)     ; #f | docs-auto-lock：绑定到某个括号范围的自动锁定
  #:transparent)

;; C-d f 的自动锁定锚点：锁定只在光标仍位于这个 view/doc 的括号范围内时有效。
(struct docs-auto-lock
  (view-id
   doc-id
   open   ; (cons line col)
   close) ; (cons line col)
  #:transparent)

(struct docs-state
  (pane-id
   lines
   faces
   request-id
   request-name   ; 当前 in-flight docs job 查询的名字 | #f
   request-mode   ; 'manual（强制）/ 'auto（普通查询）/ 'follow（补全联动）| #f
   name
   entries        ; (listof docs-entry)，旧 -> 新
   index          ; 当前条目下标 | #f
   pending-display? ; 查询开始时是否覆盖了当前显示（预览）
   pending-show-result? ; 查询开始时是否允许切换显示（结果到达时仍会重新检查锁定）
   pending-prev-lines
   pending-prev-faces
   pending-prev-name
   pending-auto-lock ; C-d f 查询返回后要应用到新条目的锚点 | #f
   content-rev    ; 当前显示内容（lines/faces/name）变化时 +1
   synced-rev)    ; sync-docs! 已经写进 view 的 content-rev
  #:transparent)


(define (catalog-values-for key)
  (for/list ([loc (in-list (hash-keys locale-catalogs))])
    (define v (hash-ref (catalog-for-locale loc) key #f))
    v))

(define docs-empty-texts
  (filter string? (catalog-values-for 'docs.empty-text)))
(define docs-local-headers
  (filter string? (catalog-values-for 'docs.local-def-header)))
(define docs-missing-texts
  (append
   (filter string? (catalog-values-for 'docs.missing.local))
   (filter string? (catalog-values-for 'docs.missing.context))
   (filter string? (catalog-values-for 'docs.missing.modules))
   (filter string? (catalog-values-for 'docs.missing.identifier))))

(define (docs-empty-lines? lines)
  (and (list? lines)
       (= (length lines) 1)
       (member (car lines) docs-empty-texts)
       #t))

(define (empty-docs-state pane-id [empty-text docs-empty-text])
  (docs-state pane-id
              (list empty-text)
              (list 'docs-dim)
              #f
              #f
              #f
              #f
              '()
              #f
              #f
              #f
              #f
              #f
              #f
              #f
              0
              -1))

;; 只有显示内容真的变化时才推进 content-rev，避免同内容重复刷新。
(define (bump-if-lines-changed ps lines faces name)
  (define changed?
    (not (and (equal? lines (docs-state-lines ps))
              (equal? faces (docs-state-faces ps))
              (equal? name (docs-state-name ps)))))
  (if changed? (add1 (docs-state-content-rev ps)) (docs-state-content-rev ps)))

(define (docs-faces lines)
  (for/list ([line (in-list lines)] [i (in-naturals)])
    (cond
      [(zero? i) 'docs-title]
      [(or (string-prefix? line "──")
           (and (member line docs-empty-texts) #t))
       'docs-dim]
      [else 'docs-body])))

(define (make-docs-entry lines)
  (docs-entry (and (pair? lines) (car lines))
              lines
              (docs-faces lines)
              #f
              #f))

(define (docs-current-entry ps)
  (and (docs-state? ps)
       (let ([es (docs-state-entries ps)]
             [i (docs-state-index ps)])
         (and i (exact-nonnegative-integer? i)
              (< i (length es))
              (list-ref es i)))))

(define (docs-has-content? ps)
  (and (docs-state? ps)
       (or (docs-current-entry ps)
           (let ([lines (docs-state-lines ps)])
             (and (pair? lines) (not (docs-empty-lines? lines)))))))

;; 查询结果里只有“没找到/无法解析”，且没有本地定义时才视为失败。
;; 判定使用所有已注册 locale 的固定文案，避免随当前语言变化失效。
(define (docs-result-missing? lines)
  (and (list? lines)
       (andmap string? lines)
       (not (for/or ([h (in-list docs-local-headers)]) (member h lines)))
       (or (for/or ([t* (in-list docs-missing-texts)]) (member t* lines))
           (member "(no manual entry)" lines)
           (for/or ([l (in-list lines)])
             (regexp-match? #rx"没有找到 .* 的 C libc 手册页" l))
           #f)))

(define (docs-state-clear-pending ps)
  (struct-copy docs-state ps
               [pending-display? #f]
               [pending-show-result? #f]
               [pending-prev-lines #f]
               [pending-prev-faces #f]
               [pending-prev-name #f]))

;; 查询期间不覆盖当前显示，但成功后若内容有变化仍切到新结果（同名词重查）。
(define (docs-state-pending-silent ps)
  (struct-copy docs-state ps
               [pending-display? #f]
               [pending-show-result? #t]
               [pending-prev-lines #f]
               [pending-prev-faces #f]
               [pending-prev-name #f]))

;; 补全联动查询失败/无文档时：直接显示该候选的失败结果，不把旧候选文档当作
;; “查询成功”继续显示（锁定状态由调用方先判断）。
(define (docs-state-show-failure ps lines)
  (define faces (docs-faces lines))
  (define name (and (pair? lines) (car lines)))
  (struct-copy docs-state ps
               [lines lines]
               [faces faces]
               [name name]
               [content-rev (bump-if-lines-changed ps lines faces name)]
               [request-id #f]
               [request-name #f]
               [request-mode #f]
               [pending-display? #f]
               [pending-show-result? #f]
               [pending-prev-lines #f]
               [pending-prev-faces #f]
               [pending-prev-name #f]))

(define (docs-state-set-preview ps lines)
  (define faces (docs-faces lines))
  (define name (and (pair? lines) (car lines)))
  (struct-copy docs-state ps
               [lines lines]
               [faces faces]
               [name name]
               [content-rev (bump-if-lines-changed ps lines faces name)]
               [pending-display? #t]
               [pending-show-result? #t]
               [pending-prev-lines (docs-state-lines ps)]
               [pending-prev-faces (docs-state-faces ps)]
               [pending-prev-name (docs-state-name ps)]))

(define (docs-state-show-index ps i)
  (define es (docs-state-entries ps))
  (define entry (list-ref es i))
  (define lines (docs-entry-lines entry))
  (define faces (docs-entry-faces entry))
  (define name (docs-entry-name entry))
  (struct-copy docs-state ps
               [lines lines]
               [faces faces]
               [name name]
               [content-rev (bump-if-lines-changed ps lines faces name)]
               [index i]
               [request-id #f]
               [request-name #f]
               [request-mode #f]
               [pending-display? #f]
               [pending-show-result? #f]
               [pending-prev-lines #f]
               [pending-prev-faces #f]
               [pending-prev-name #f]))

(define (entry-index es entry)
  (let loop ([xs es] [i 0])
    (cond
      [(null? xs) #f]
      [(eq? (car xs) entry) i]
      [else (loop (cdr xs) (add1 i))])))

;; 队首淘汰：跳过锁定条目；全是锁定条目时停止淘汰。
(define (trim-history entries keep-entry)
  (let loop ([es entries] [changed? #f])
    (cond
      [(<= (length es) docs-queue-limit)
       (values es (or changed?
                      (not (= (length es) (length entries)))))]
      [else
       (define drop-i
         (for/first ([e (in-list es)]
                     [i (in-naturals)]
                     #:when (not (docs-entry-locked? e)))
           i))
       (cond
         [(not drop-i)
          (values es changed?)]
         [else
          (define removed (list-ref es drop-i))
          (loop (append (take es drop-i) (drop es (add1 drop-i)))
                (or changed? (eq? removed keep-entry)))])])))

;; 把成功查询得到的文档追加到队尾。display? = #f 用于“当前锁定，但后台仍把
;; 新文档排到队尾”场景：队列更新，但当前显示保持在锁定条目。
(define (docs-history-add ps lines [display? #t])
  (define entry (make-docs-entry lines))
  (define old-current (docs-current-entry ps))
  (define es0 (append (docs-state-entries ps) (list entry)))
  (define-values (es _removed-current?)
    (trim-history es0 old-current))
  (define new-index
    (if display?
        (entry-index es entry)
        (or (and old-current (entry-index es old-current))
            (let ([i (docs-state-index ps)])
              (and i (< i (length es)) i))
            0)))
  (define ps1
    (struct-copy docs-state ps
                 [entries es]
                 [index new-index]
                 [request-id #f]
                 [request-name #f]
                 [request-mode #f]
                 [pending-display? #f]
                 [pending-show-result? #f]
                 [pending-prev-lines #f]
                 [pending-prev-faces #f]
                 [pending-prev-name #f]))
  (if (and display? new-index)
      (let* ([e (list-ref es new-index)]
             [lines (docs-entry-lines e)]
             [faces (docs-entry-faces e)]
             [name (docs-entry-name e)])
        (struct-copy docs-state ps1
                     [lines lines]
                     [faces faces]
                     [name name]
                     [content-rev (bump-if-lines-changed ps lines faces name)]))
      ps1))

(define (docs-history-step ps step)
  (define es (docs-state-entries ps))
  (define i (docs-state-index ps))
  (cond
    [(or (not i) (null? es))
     (values ps #f)]
    [else
     (define ni (max 0 (min (sub1 (length es)) (+ i step))))
     (if (= ni i)
         (values ps #f)
         (values (docs-state-show-index ps ni) #t))]))

(define (docs-history-toggle-lock ps)
  (define es (docs-state-entries ps))
  (define i (docs-state-index ps))
  (cond
    [(or (not i) (>= i (length es)))
     (values ps #f #f)]
    [else
     (define e (list-ref es i))
     (define locked* (not (docs-entry-locked? e)))
     (define e* (struct-copy docs-entry e
                             [locked? locked*]
                             [auto-lock #f]))
     (define es* (for/list ([x (in-list es)] [k (in-naturals)])
                   (if (= k i) e* x)))
     (values (struct-copy docs-state ps
                          [entries es*]
                          [pending-auto-lock #f])
             #t
             locked*)]))

;; 查询失败：如果开始时覆盖了显示且之前确实有内容，恢复之前的显示；
;; 否则若有 failure-lines（例如“没找到文档”），把它作为当前内容显示。
(define (loading-preview-lines? lines)
  (and (pair? lines) (equal? (last lines) "(loading…)")))

(define (docs-state-fail-query ps [failure-lines #f])
  (define cur (docs-current-entry ps))
  (define locked-display?
    (and cur (not (docs-state-pending-display? ps))))
  (define prev-has-content?
    (and (docs-state-pending-display? ps)
         (let ([pl (docs-state-pending-prev-lines ps)])
           (and (pair? pl)
                (not (docs-empty-lines? pl))))))
  (cond
    [locked-display?
     (struct-copy docs-state ps
                  [request-id #f]
                  [request-name #f]
                  [request-mode #f]
                  [pending-display? #f]
                  [pending-show-result? #f]
                  [pending-prev-lines #f]
                  [pending-prev-faces #f]
                  [pending-prev-name #f])]
    [prev-has-content?
     (define lines (docs-state-pending-prev-lines ps))
     (define faces (docs-state-pending-prev-faces ps))
     (define name (docs-state-pending-prev-name ps))
     (struct-copy docs-state ps
                  [lines lines]
                  [faces faces]
                  [name name]
                  [content-rev (bump-if-lines-changed ps lines faces name)]
                  [request-id #f]
                  [request-name #f]
                  [request-mode #f]
                  [pending-display? #f]
                  [pending-show-result? #f]
                  [pending-prev-lines #f]
                  [pending-prev-faces #f]
                  [pending-prev-name #f])]
    [failure-lines
     (define lines failure-lines)
     (define faces (docs-faces lines))
     (define name (and (pair? lines) (car lines)))
     (struct-copy docs-state ps
                  [lines lines]
                  [faces faces]
                  [name name]
                  [content-rev (bump-if-lines-changed ps lines faces name)]
                  [request-id #f]
                  [request-name #f]
                  [request-mode #f]
                  [pending-display? #f]
                  [pending-show-result? #f]
                  [pending-prev-lines #f]
                  [pending-prev-faces #f]
                  [pending-prev-name #f])]
    [else
     (define cleared
       (struct-copy docs-state ps
                    [request-id #f]
                    [request-name #f]
                    [request-mode #f]
                    [pending-display? #f]
                    [pending-show-result? #f]
                    [pending-prev-lines #f]
                    [pending-prev-faces #f]
                    [pending-prev-name #f]))
     ;; 没有旧内容可恢复时也不能永远停在 loading 预览。
     (cond
       [(not (loading-preview-lines? (docs-state-lines cleared))) cleared]
       [else
        (define name (or (docs-state-name cleared) ""))
        (define lines (list name docs-doc-header docs-query-failed-text))
        (define faces (docs-faces lines))
        (struct-copy docs-state cleared
                     [lines lines]
                     [faces faces]
                     [content-rev
                      (bump-if-lines-changed cleared lines faces name)])])]))

;; 查询结果与之前显示内容相同：如果开始时覆盖了预览，就恢复原显示；
;; 不追加重复队列项，不重置 docs 光标。
(define (docs-state-restore-pending ps)
  (cond
    [(docs-state-pending-display? ps)
     (define lines (docs-state-pending-prev-lines ps))
     (define faces (docs-state-pending-prev-faces ps))
     (define name (docs-state-pending-prev-name ps))
     (struct-copy docs-state ps
                  [lines lines]
                  [faces faces]
                  [name name]
                  [content-rev (bump-if-lines-changed ps lines faces name)]
                  [request-id #f]
                  [request-name #f]
                  [request-mode #f]
                  [pending-display? #f]
                  [pending-show-result? #f]
                  [pending-prev-lines #f]
                  [pending-prev-faces #f]
                  [pending-prev-name #f])]
    [else
     (struct-copy docs-state ps
                  [request-id #f]
                  [request-name #f]
                  [request-mode #f]
                  [pending-display? #f]
                  [pending-show-result? #f]
                  [pending-prev-lines #f]
                  [pending-prev-faces #f]
                  [pending-prev-name #f])]))


;;; ════════════════ 自动锁定（C-d f） ════════════════

(define (pos<? a b)
  (or (< (car a) (car b))
      (and (= (car a) (car b)) (< (cdr a) (cdr b)))))

(define (pos<=? a b)
  (or (pos<? a b) (equal? a b)))

;; 锚点是否仍包含当前光标：必须是同一 view / doc，且位置在括号范围内。
(define (docs-auto-lock-contains? lock view-id doc-id line col)
  (and lock
       (exact-nonnegative-integer? line)
       (exact-nonnegative-integer? col)
       (equal? (docs-auto-lock-view-id lock) view-id)
       (equal? (docs-auto-lock-doc-id lock) doc-id)
       (let ([p (cons line col)])
         (and (pos<=? (docs-auto-lock-open lock) p)
              (pos<=? p (docs-auto-lock-close lock))))))

(define (docs-state-locked? ps)
  (let ([e (docs-current-entry ps)])
    (and e (docs-entry-locked? e) #t)))

;; 状态栏用：自动锁定在光标已离开括号范围时立即按未锁定显示，
;; 不必等下一次插件 sync 把状态真正清掉。
(define (docs-state-effective-locked? ps focus-editor? view-id doc-id line col)
  (define e (docs-current-entry ps))
  (and e
       (docs-entry-locked? e)
       (let ([a (docs-entry-auto-lock e)])
         (or (not a)
             (not focus-editor?)
             (docs-auto-lock-contains? a view-id doc-id line col)))))

(define (lock-entry-at-index es i lock)
  (for/list ([e (in-list es)] [k (in-naturals)])
    (if (and i (= k i))
        (struct-copy docs-entry e
                     [locked? #t]
                     [auto-lock lock])
        e)))

;; C-d f 发起查询时调用：立即锁当前条目（若有），并记住锚点，等新结果成为
;; 当前条目后再把自动锁定转移过去。
(define (docs-state-set-pending-auto-lock ps lock)
  (define es (lock-entry-at-index (docs-state-entries ps)
                                  (docs-state-index ps)
                                  lock))
  (struct-copy docs-state ps
               [entries es]
               [pending-auto-lock lock]))

(define (docs-state-apply-pending-auto-lock ps)
  (define a (docs-state-pending-auto-lock ps))
  (cond
    [(not a) ps]
    [else
     (define es (lock-entry-at-index (docs-state-entries ps)
                                     (docs-state-index ps)
                                     a))
     (struct-copy docs-state ps
                  [entries es]
                  [pending-auto-lock #f])]))

;; 光标离开某个自动锁定括号范围：清掉该条目的自动锁定并解锁。
(define (docs-state-prune-auto-locks ps view-id doc-id line col)
  (define (outside? e)
    (define a (docs-entry-auto-lock e))
    (and a (not (docs-auto-lock-contains? a view-id doc-id line col))))
  (define es0 (docs-state-entries ps))
  (define es*
    (for/list ([e (in-list es0)])
      (if (outside? e)
          (struct-copy docs-entry e [locked? #f] [auto-lock #f])
          e)))
  (define pend (docs-state-pending-auto-lock ps))
  (define pend*
    (and pend
         (and (docs-auto-lock-contains? pend view-id doc-id line col)
              pend)))
  (if (and (equal? es0 es*) (eq? pend pend*))
      ps
      (struct-copy docs-state ps
                   [entries es*]
                   [pending-auto-lock pend*])))


;;; ════════════════ S-expr codec（plugin state 必须是可序列化纯值） ════════════════

(define (pos->sexpr p) (and p (cons (car p) (cdr p))))
(define (sexpr->pos x)
  (and (pair? x)
       (exact-nonnegative-integer? (car x))
       (exact-nonnegative-integer? (cdr x))
       x))

(define (auto-lock->sexpr a)
  (and a
       (list 'docs-auto-lock
             (docs-auto-lock-view-id a)
             (docs-auto-lock-doc-id a)
             (pos->sexpr (docs-auto-lock-open a))
             (pos->sexpr (docs-auto-lock-close a)))))

(define (sexpr->auto-lock x)
  (and (list? x) (= (length x) 5) (eq? (car x) 'docs-auto-lock)
       (let ([o (sexpr->pos (list-ref x 3))]
             [c (sexpr->pos (list-ref x 4))])
         (and o c (docs-auto-lock (list-ref x 1) (list-ref x 2) o c)))))

(define (entry->sexpr e)
  (list 'docs-entry
        (docs-entry-name e)
        (docs-entry-lines e)
        (docs-entry-faces e)
        (and (docs-entry-locked? e) #t)
        (auto-lock->sexpr (docs-entry-auto-lock e))))

(define (sexpr->entry x)
  (if (and (list? x) (= (length x) 6) (eq? (car x) 'docs-entry))
      (docs-entry (list-ref x 1)
                  (let ([v (list-ref x 2)]) (if (list? v) v '()))
                  (let ([v (list-ref x 3)]) (if (list? v) v '()))
                  (and (list-ref x 4) #t)
                  (sexpr->auto-lock (list-ref x 5)))
      #f))

(define (docs-state->sexpr ps)
  (list 'docs-state
        (docs-state-pane-id ps)
        (docs-state-lines ps)
        (docs-state-faces ps)
        (docs-state-request-id ps)
        (docs-state-request-name ps)
        (docs-state-request-mode ps)
        (docs-state-name ps)
        (for/list ([e (in-list (docs-state-entries ps))]) (entry->sexpr e))
        (docs-state-index ps)
        (and (docs-state-pending-display? ps) #t)
        (and (docs-state-pending-show-result? ps) #t)
        (docs-state-pending-prev-lines ps)
        (docs-state-pending-prev-faces ps)
        (docs-state-pending-prev-name ps)
        (auto-lock->sexpr (docs-state-pending-auto-lock ps))
        (docs-state-content-rev ps)
        (docs-state-synced-rev ps)))

;; 兼容旧的 16 项 docs-state（没有 request-name / request-mode）。
(define (docs-sexpr->state x)
  (cond
    [(and (list? x) (= (length x) 18) (eq? (car x) 'docs-state))
     (docs-state (list-ref x 1)
                 (let ([v (list-ref x 2)]) (if (list? v) v '()))
                 (let ([v (list-ref x 3)]) (if (list? v) v '()))
                 (list-ref x 4)
                 (list-ref x 5)
                 (let ([v (list-ref x 6)])
                   (if (memq v '(manual auto follow)) v (and v 'auto)))
                 (list-ref x 7)
                 (let ([v (list-ref x 8)])
                   (if (list? v) (filter values (map sexpr->entry v)) '()))
                 (list-ref x 9)
                 (and (list-ref x 10) #t)
                 (and (list-ref x 11) #t)
                 (list-ref x 12)
                 (list-ref x 13)
                 (list-ref x 14)
                 (sexpr->auto-lock (list-ref x 15))
                 (let ([v (list-ref x 16)]) (if (exact-nonnegative-integer? v) v 0))
                 (let ([v (list-ref x 17)]) (if (integer? v) v -1)))]
    [(and (list? x) (= (length x) 16) (eq? (car x) 'docs-state))
     (let ([req (list-ref x 4)]
           [name (list-ref x 5)]
           [entries-data (list-ref x 6)])
       (docs-state (list-ref x 1)
                   (let ([v (list-ref x 2)]) (if (list? v) v '()))
                   (let ([v (list-ref x 3)]) (if (list? v) v '()))
                   req
                   (and req name)
                   (and req 'auto)
                   name
                   (if (list? entries-data)
                       (filter values (map sexpr->entry entries-data))
                       '())
                   (list-ref x 7)
                   (and (list-ref x 8) #t)
                   (and (list-ref x 9) #t)
                   (list-ref x 10)
                   (list-ref x 11)
                   (list-ref x 12)
                   (sexpr->auto-lock (list-ref x 13))
                   (let ([v (list-ref x 14)]) (if (exact-nonnegative-integer? v) v 0))
                   (let ([v (list-ref x 15)]) (if (integer? v) v -1))))]
    [else #f]))
