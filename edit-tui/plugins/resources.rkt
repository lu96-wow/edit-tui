#lang racket

;;; edit-tui/plugins/resources.rkt —— resources 面板（纯）

(require racket/string
         "../api/value.rkt"
         "../api/plugin.rkt"
         "../api/query.rkt"
         "../api/action.rkt"
         "../api/layout.rkt"
         "../api/session.rkt"
         "../api/display.rkt"
         "../api/state-codec.rkt")

(provide make-resources-plugin)

(define (state-make rows)
  (make-record 'resources-state
               (list (cons 'schema 1)
                     (cons 'rows rows))))
(define (state? ps) (record? ps 'resources-state))
(define (state-rows ps) (record-ref ps 'rows '()))

(define (resources-view-id world)
  (q-display-view-id-for world 'resources 'main))


(define (row-kind row) (list-ref row 0))
(define (row-rid row) (list-ref row 1))
(define (row-vid row) (list-ref row 2))
(define (row-text row) (list-ref row 3))
(define (row-face row) (list-ref row 4))

(define (resource-label world r)
  (define path (resource-path r))
  (if path
      (resource-display-path (q-workspace-root world) path)
      (resource-name r)))

(define (resources-rows world)
  (append*
   (for/list ([r (in-list (resources-list (q-resources world)))])
     (define did (resource-doc-id r))
     (define ver (q-doc-version world did))
     (define dirty? (resource-dirty? r ver))
     (define label (string-append (resource-label world r)
                                  (if dirty? " *" "")))
     (cons (list 'buffer (resource-id r) #f label
                 (if dirty? 'resource-pending 'resource-document))
           (for/list ([vid (in-list (or (q-view-ids-for-doc world did) '()))])
             (list 'view (resource-id r) vid
                   (format "  view ~a" vid) 'resource-view))))))

(define (sync-resources caps world ps)
  (cond
    [(not (state? ps)) (values world ps '())]
    [else
     (define-values (world* disp)
       (display-ensure! world 'resources 'main #:name "*resources*"))
     (define rows (resources-rows world*))
     (cond
       [(equal? rows (state-rows ps)) (values world* ps '())]
       [else
        (define-values (w2 _changed?)
          (display-write! world* disp (map row-text rows) (map row-face rows)))
        (values w2 (state-make rows) '())])]))

(define (resources-focused? world ps)
  (define vid (resources-view-id world))
  (and vid (eq? (q-focus-view-id world) vid)))

(define (current-row world ps)
  (define vid (resources-view-id world))
  (define rows (and (state? ps) (state-rows ps)))
  (define line (and vid (q-view-point-line world vid)))
  (and rows line (< line (length rows)) (list-ref rows line)))

(define (focus-or-place caps world vid)
  (define-values (w1 fx ok?) (world-focus-view-if-attached! world vid))
  (if ok?
      (values w1 '())
      (values (placement-start w1 vid) '())))

(define (enter-command caps world ps)
  (define row (current-row world ps))
  (cond
    [(not row) (values (flash-world world "resources: no line") ps '())]
    [(eq? (row-kind row) 'view)
     (define-values (w* fx) (focus-or-place caps world (row-vid row)))
     (values w* ps fx)]
    [else
     (define views (or (q-view-ids-for-doc world (row-rid row)) '()))
     (cond
       [(pair? views)
        (define-values (w* fx) (focus-or-place caps world (car views)))
        (values w* ps fx)]
       [else (values (flash-world world "resources: no view") ps '())])]))

(define (new-view-command caps world ps)
  (define row (current-row world ps))
  (if row
      (values world ps (list (action 'create-view (row-rid row))))
      (values (flash-world world "resources: no line") ps '())))

(define (delete-view-command caps world ps)
  (define row (current-row world ps))
  (cond
    [(not row) (values (flash-world world "resources: no line") ps '())]
    [(not (eq? (row-kind row) 'view)) (values (flash-world world "resources: select a view row") ps '())]
    [else (values world ps (list (action 'delete-view (row-vid row))))]))

(define (close-file-command caps world ps)
  (define row (current-row world ps))
  (if row
      (values world ps (list (action 'close-buffer (row-rid row))))
      (values (flash-world world "resources: no line") ps '())))

(define (make-resources-plugin)
  (make-plugin
   #:id 'resources
   #:state (state-make '())
   #:theme
   (list
    (list 'resource-document (style (rgb 200 200 200) #f '()))
    (list 'resource-view (style (rgb 140 160 190) #f '()))
    (list 'resource-focus (style (rgb 120 210 130) #f '(bold)))
    (list 'resource-pending (style (rgb 230 160 90) #f '(bold))))
   #:help-lines
   (list
    "resources panel"
    "  行含义：buffer 行显示 path / name + dirty *；view 行缩进显示 \"view N\""
    "  Enter            聚焦 buffer 的第一个 view / 选中的 view"
    "                   已挂载直接聚焦；detached 进入 placement，选目标 editor 后 Enter 放入"
    "  C-v n            为当前行所属 buffer 新建 view"
    "  C-v d            删除选中的 view（buffer 行上提示先选 view）"
    "  C-f d            关闭当前行所属文件（dirty 需确认）"
    "  C-r              刷新提示（列表随编辑自动同步）")
   #:command-scope 'resources
   #:display-scopes (list (list 'main 'resources))
   #:commands
   (keys
    [(key 'enter)
     (make-guarded-command
      #:when (lambda (caps world ps) (resources-focused? world ps))
      #:run (lambda (caps world ps) (enter-command caps world ps)))]
    [(key 'r 'ctrl)
     (make-guarded-command
      #:when (lambda (caps world ps) (resources-focused? world ps))
      #:run (lambda (caps world ps)
              (values (flash-world world "resources refreshed") ps '())))]
    [(key 'v 'ctrl) (key 'n)
     (make-guarded-command
      #:when (lambda (caps world ps) (resources-focused? world ps))
      #:run (lambda (caps world ps) (new-view-command caps world ps)))]
    [(key 'v 'ctrl) (key 'd)
     (make-guarded-command
      #:when (lambda (caps world ps) (resources-focused? world ps))
      #:run (lambda (caps world ps) (delete-view-command caps world ps)))]
    [(key 'f 'ctrl) (key 'd)
     (make-guarded-command
      #:when (lambda (caps world ps) (resources-focused? world ps))
      #:run (lambda (caps world ps) (close-file-command caps world ps)))])
   #:sync sync-resources))
