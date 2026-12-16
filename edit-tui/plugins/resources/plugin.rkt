#lang racket

;;; edit-tui/plugins/resources/plugin.rkt —— 资源管理面板
;;;
;;; 行投影与旧 resources 面板一致：
;;;   buffer 行（path/name + dirty *）
;;;     view 行（缩进）
;;;
;;; Enter：
;;;   buffer 行 -> 第一个 view
;;;   view 行   -> 该 view
;;; 已挂 pane：聚焦并切 active；detached：placement。
;;;
;;; C-v n：给当前行所属 buffer 新建 view
;;; C-v d：删除当前 view 行对应的 view
;;; C-f d：关闭当前行所属文件 / resource
;;; 创建 / 删除 / 关闭由 host action 解释。

(require racket/string
         "../../core/command/api.rkt"
         "../../editor/api/plugin.rkt"
         "../../editor/api/read.rkt"
         "../../editor/api/state.rkt"
         "../../editor/api/resource.rkt"
         "../../editor/api/action.rkt"
         "../../editor/api/view.rkt"
         "../../editor/api/layout.rkt"
         "../../features/placement/api.rkt")

(provide make-resources-plugin
         (struct-out resources-pane-state))

(struct resources-pane-state
  (view
   rows)  ; (listof (list kind resource-id view-id text face))
  #:transparent)

(define (row-kind row) (car row))
(define (row-resource-id row) (cadr row))
(define (row-view-id row) (caddr row))
(define (row-text row) (cadddr row))
(define (row-face row) (list-ref row 4))

(define (resource-label state r)
  (define path (resource-path r))
  (if path
      (resource-display-path (state-workspace-root state) path)
      (resource-name r)))

(define (resource-rows ed state)
  (append*
   (for/list ([r (in-list (resources-list (state-resources state)))])
     (define did (resource-doc-id r))
     (define version (editor-doc-version ed did))
     (define dirty? (resource-dirty? r version))
     (define label (string-append (resource-label state r)
                                  (if dirty? " *" "")))
     (cons (list 'buffer (resource-id r) #f label
                 (if dirty? 'resource-pending 'resource-document))
           (for/list ([vid (in-list (or (editor-view-ids-for-doc ed did) '()))])
             (list 'view (resource-id r) vid
                   (format "  view ~a" vid)
                   'resource-view))))))

(define (sync-resources ed state ps)
  (cond
    [(not (resources-pane-state? ps)) (values state ps)]
    [else
     (define rows (resource-rows ed state))
     (cond
       ;; 行文本 / face 都没变：不碰 view，也不更新插件状态。
       [(equal? rows (resources-pane-state-rows ps)) (values state ps)]
       [else
        (editor-set-view-content! ed
                                 (resources-pane-state-view ps)
                                 (map row-text rows)
                                 (map row-face rows))
        (values state (struct-copy resources-pane-state ps [rows rows]))])]))

(define (resources-focused? state vid)
  (eq? (editor-focus-view-id state) vid))

(define (current-row ed ps vid)
  (define rows (and (resources-pane-state? ps)
                    (resources-pane-state-rows ps)))
  (define line (editor-view-point-line ed vid))
  (and rows line (< line (length rows)) (list-ref rows line)))

(define (enter-command ed state ps vid)
  (define row (current-row ed ps vid))
  (cond
    [(not row)
     (values (state-with-flash state "resources: no line") ps '())]
    [(eq? (row-kind row) 'view)
     (define-values (s1 a1 attached?)
       (editor-focus-view-if-attached! ed state (row-view-id row)))
     (if attached?
         (values s1 ps a1)
         (values (editor-placement-start state (row-view-id row)) ps '()))]
    [else
     (define views (or (editor-view-ids-for-doc ed (row-resource-id row)) '()))
     (cond
       [(pair? views)
        (define-values (s1 a1 attached?)
          (editor-focus-view-if-attached! ed state (car views)))
        (if attached?
            (values s1 ps a1)
            (values (editor-placement-start state (car views)) ps '()))]
       [else
        (values (state-with-flash state "resources: no view") ps '())])]))

(define (refresh-command ed state ps)
  (values (state-with-flash state "resources refreshed") ps '()))

(define (close-file-command ed state ps vid)
  (define row (current-row ed ps vid))
  (cond
    [(not row)
     (values (state-with-flash state "resources: no line") ps '())]
    [else
     (values state ps (list (close-buffer-action (row-resource-id row))))]))
(define (new-view-command ed state ps vid)
  (define row (current-row ed ps vid))
  (cond
    [(not row)
     (values (state-with-flash state "resources: no line") ps '())]
    [else
     (values state ps (list (create-view-action (row-resource-id row))))]))

(define (delete-view-command ed state ps vid)
  (define row (current-row ed ps vid))
  (cond
    [(not row)
     (values (state-with-flash state "resources: no line") ps '())]
    [(not (eq? (row-kind row) 'view))
     (values (state-with-flash state "resources: select a view row") ps '())]
    [else
     (values state ps (list (delete-view-action (row-view-id row))))]))

(define (make-resources-plugin #:view vid)
  (make-plugin
   #:id 'resources
   #:state (resources-pane-state vid '())
   #:command-scope 'resources
   #:view-scopes (hash vid 'resources)
   #:commands
   (keys
    [(key 'enter)
     (make-guarded-command
      #:when (λ (ed state ps) (resources-focused? state vid))
      #:run (λ (ed state ps) (enter-command ed state ps vid)))]
    [(key 'r 'ctrl)
     (make-guarded-command
      #:when (λ (ed state ps) (resources-focused? state vid))
      #:run refresh-command)]
    [(key 'v 'ctrl) (key 'n)
     (make-guarded-command
      #:when (λ (ed state ps) (resources-focused? state vid))
      #:run (λ (ed state ps) (new-view-command ed state ps vid)))]
    [(key 'v 'ctrl) (key 'd)
     (make-guarded-command
      #:when (λ (ed state ps) (resources-focused? state vid))
      #:run (λ (ed state ps) (delete-view-command ed state ps vid)))]
    [(key 'f 'ctrl) (key 'd)
     (make-guarded-command
      #:when (λ (ed state ps) (resources-focused? state vid))
      #:run (λ (ed state ps) (close-file-command ed state ps vid)))])
   #:sync sync-resources))
