#lang racket

(require racket/string)

;;; edit-tui/plugins/docs/model.rkt —— docs 面板状态与 FIFO 文档队列（纯）
;;;
;;; lines / faces / name 是当前显示内容；entries / index 是已成功查询的文档
;;; 历史队列（从旧到新）。导航只改 index，不会重排 entries；新文档永远追加到
;;; 队尾，超过上限从队首淘汰未锁定的条目。锁定条目不会被淘汰。
;;;
;;; pending-* 用于查询失败回退：开始查询时先显示本地预览，如果最终查询失败，
;;; 且之前有文档内容，就恢复之前的显示。

(provide (struct-out docs-entry)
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
         docs-state-restore-pending
         docs-state-pending-silent
         docs-state-clear-pending)

(define docs-queue-limit 20)

(struct docs-entry
  (name
   lines
   faces
   locked?)
  #:transparent)

(struct docs-state
  (view
   panel-id
   lines
   faces
   request-id
   name
   entries        ; (listof docs-entry)，旧 -> 新
   index          ; 当前条目下标 | #f
   pending-display? ; 查询开始时是否覆盖了当前显示（预览）
   pending-show-result? ; 查询成功后是否切换显示（锁定时为 #f）
   pending-prev-lines
   pending-prev-faces
   pending-prev-name
   content-rev    ; 当前显示内容（lines/faces/name）变化时 +1
   synced-rev)    ; sync-docs! 已经写进 view 的 content-rev
  #:transparent)

(define (empty-docs-state view panel-id)
  (docs-state view panel-id
              (list "No docs yet")
              (list 'docs-dim)
              #f
              #f
              '()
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
      [(or (string-prefix? line "──") (string=? line "No docs yet")) 'docs-dim]
      [else 'docs-body])))

(define (make-docs-entry lines)
  (docs-entry (and (pair? lines) (car lines))
              lines
              (docs-faces lines)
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
             (and (pair? lines) (not (equal? lines '("No docs yet"))))))))

;; 查询结果里只有“没找到/无法解析”，且没有本地定义时才视为失败。
(define (docs-result-missing? lines)
  (and (list? lines)
       (andmap string? lines)
       (not (member "── 本地定义 ──" lines))
       (or (member "没有找到这个标识符的库文档。" lines)
           (member "无法解析当前文件的 #lang / require 上下文。" lines)
           (member "没有找到可查询的模块（缺少 #lang / require）。" lines)
           (member "这是本地文件里的定义；没有可查询的库文档。" lines)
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
                 [pending-display? #f]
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
     (define e* (struct-copy docs-entry e [locked? locked*]))
     (define es* (for/list ([x (in-list es)] [k (in-naturals)])
                   (if (= k i) e* x)))
     (values (struct-copy docs-state ps [entries es*])
             #t
             locked*)]))

;; 查询失败：如果开始时覆盖了显示且之前确实有内容，恢复之前的显示；
;; 否则若有 failure-lines（例如“没找到文档”），把它作为当前内容显示。
(define (docs-state-fail-query ps [failure-lines #f])
  (define cur (docs-current-entry ps))
  (define locked-display?
    (and cur (not (docs-state-pending-display? ps))))
  (define prev-has-content?
    (and (docs-state-pending-display? ps)
         (let ([pl (docs-state-pending-prev-lines ps)])
           (and (pair? pl)
                (not (equal? pl '("No docs yet")))))))
  (cond
    [locked-display?
     (struct-copy docs-state ps
                  [request-id #f]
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
                  [pending-display? #f]
                  [pending-show-result? #f]
                  [pending-prev-lines #f]
                  [pending-prev-faces #f]
                  [pending-prev-name #f])]
    [else
     (struct-copy docs-state ps
                  [request-id #f]
                  [pending-display? #f]
                  [pending-show-result? #f]
                  [pending-prev-lines #f]
                  [pending-prev-faces #f]
                  [pending-prev-name #f])]))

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
                  [pending-display? #f]
                  [pending-show-result? #f]
                  [pending-prev-lines #f]
                  [pending-prev-faces #f]
                  [pending-prev-name #f])]
    [else
     (struct-copy docs-state ps
                  [request-id #f]
                  [pending-display? #f]
                  [pending-show-result? #f]
                  [pending-prev-lines #f]
                  [pending-prev-faces #f]
                  [pending-prev-name #f])]))
