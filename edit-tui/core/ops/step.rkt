#lang racket

;;; edit-tui/ops/step.rkt —— 纯事件 step
;;;
;;; step(caps, world, event) -> (values world' effects)
;;; event 均为纯 S-expr：
;;;   (key tok) | (paste bytes) | (resize cols rows) | (quit)
;;;   (timer id) | (job-result id kind result tag)
;;;   (io-result req-id ok data) | (face-result did version token mode rows)
;;; 事件处理完后再跑 frame sync / 基础 UI 投影，最后解释 action effects。

(require (except-in racket/list range)
         racket/match
         "../api.rkt"
         "../job/api.rkt"
         "../layout/api.rkt"
         "../pane/api.rkt"
         "../projection/api.rkt"
         "../focus/api.rkt"
         "../model/query.rkt"
         "../model/store.rkt"
         "../model/doc.rkt"
         "../model/coords.rkt"
         "../model/world.rkt"
         "../model/session.rkt"
         "../model/frame.rkt"
         "../model/program.rkt"
         "../model/pure-data.rkt"
         (only-in "../event.rkt" event? event-kind)
         "./input.rkt"
         "./session.rkt"
         "./surface.rkt"
         (only-in "./workflow.rkt" handle-io-result!)
         "./runtime.rkt"
         (only-in "./action.rkt" resolve-action-effects)
         "./projection.rkt"
         "./hook.rkt"
         "../../rebuild/messages/plugin.rkt")

(provide step
         step-event
         sync-frame)

(define (record-error! w source owner context msg)
  (record-error/flash w source owner context msg))

(define (handle-face-result w did version key mode rows)
  (define doc (q-doc w did))
  (cond
    [(not doc) w]
    [(not (equal? version (doc-version doc))) w]
    [else
     (define-values (st* _)
       (store-update-doc (world-store w) did
                         (lambda (d)
                           (define d1
                             (case mode
                               [(delta) (faces-apply-row-changes d rows)]
                               [else (faces-apply-rows d rows)]))
                           (doc-with-face-key d1 key))))
     (world-with-store w st*)]))

;; 拖动指针编码：单条缝沿用旧的扁平形状；交点同时拖多条缝时存字段列表。
(define (drag->fields d)
  (list (drag-split-id d) (drag-axis d) (drag-start-row d) (drag-start-col d)
        (drag-start-ratio d) (drag-start-left d) (drag-fixed-side d)))

(define (fields->drag f)
  (drag (list-ref f 0) (list-ref f 1) (list-ref f 2) (list-ref f 3)
        (list-ref f 4) (list-ref f 5) (list-ref f 6)))

(define (drag-pointer ds)
  (cond
    [(null? ds) #f]
    [(null? (cdr ds))
     (apply list 'drag (drag->fields (car ds)))]
    [else
     (list 'drag #t (map drag->fields ds))]))

(define (pointer-drags ptr)
  (cond
    [(and (= (length ptr) 3) (eq? (cadr ptr) #t) (list? (caddr ptr)))
     (map fields->drag (caddr ptr))]
    [else
     (list (apply drag (cdr ptr)))]))

(define (step-event caps w ev)
  ;; flash 只在下一次按键事件开始时清除；异步 job/io/timer 结果不应清掉刚产生的提示。
  (define w0-raw
    (if (and (pair? ev) (eq? (car ev) 'key))
        (world-with-session w (session-clear-flash (world-session w)))
        w))
  (define kind (and (event? ev) (event-kind ev)))
  ;; 输入栏是抢占式模式：mouse / resize / quit 先关闭输入栏再处理事件。
  (define w0-closed
    (if (and (input-active? w0-raw) (memq kind '(mouse resize quit)))
        (input-close w0-raw)
        w0-raw))
  ;; 非 mouse 事件清理 select-drag 指针状态（旧事件归一化行为）。
  (define w0
    (if (memq kind '(key paste resize quit))
        (let ([p (q-pointer w0-closed)])
          (if (and (pair? p) (eq? (car p) 'select-drag))
              (world-with-session w0-closed
                                  (session-with-pointer (world-session w0-closed) #f))
              w0-closed))
        w0-closed))
  (match ev
    [(list 'key tok)
     (dispatch-key caps w0 tok)]
    [(list 'paste bytes)
     (cond
       [(input-active? w0)
        (input-paste w0 bytes)]
       [else
        (define vid (q-focus-view-id w0))
        (cond
          [(not vid)
           (values (flash-world w0 (tr caps 'core.flash.paste-no-focused-view)) '())]
          [(not (eq? (q-focus-pane-kind w0) 'editor))
           (values (flash-world w0 (tr caps 'core.flash.paste-not-editor)) '())]
          [else (surface-paste! caps w0 vid bytes)])])]
    [(list 'resize cols rows)
     (define fr (world-frame w0))
     (values (world-with-frame w0 (frame-set-screen fr (rect 0 0 cols rows))) '())]
    [(list 'quit)
     (values (world-with-session w0
                                 (session-with-quit
                                  (session-with-save-session (world-session w0) #t)
                                  #t))
             '())]
    [(list 'timer id)
     (run-plugin-timer-handlers caps w0 ev)]
    [(list 'job-result id kind result tag)
     (define w1 (world-with-session
                 w0 (session-finish-job (world-session w0) id result)))
     (define w2
       (if (job-error? result)
           (record-error! w1 'job #f (list kind tag)
                          (job-error-message result))
           w1))
     (define-values (w3 fx) (run-plugin-job-handlers caps w2 ev))
     (define w4 (world-with-session w3
                                    (session-forget-job (world-session w3) id)))
     (values w4 fx)]
    [(list 'io-result req ok? data)
     (handle-io-result! caps w0 req ok? data)]
    [(list 'face-result did version token mode rows)
     (define doc (q-doc w0 did))
     (define applied? (and doc (equal? version (doc-version doc))))
     (define w1 (handle-face-result w0 did version token mode rows))
     (if applied?
         (run-plugin-face-handlers caps w1 did version token mode rows)
         (values w1 '()))]
    [(list 'mouse token row col)
     (define l (q-layout w0))
     (define area (q-screen w0))
     (define fr (world-frame w0))
     (define sess (world-session w0))
     (define (set-pointer w p) (world-with-session w (session-with-pointer (world-session w) p)))
     (define (hit-info w l* area*)
       (layout-hit l* area* row col))
     (cond
       [(or (not l) (not area)) (values w0 '())]
       [else
        (case token
          [(press)
           (define h (hit-info w0 l area))
           (define m (q-modal w0))
           (define placement-click? (and (pair? m) (eq? (car m) 'placement)))
           (define (normal-press)
             (define seam (hit-seam h))
             (define w-base (set-pointer
                             (world-with-session w0 (session-with-pointer (world-session w0) #f))
                             #f))
             (cond
               [seam
                ;; 交点可能同时落在横向和纵向两条缝上：全部记下，move 时一起拖。
                (define solution (hit-solution h))
                (define seams-at
                  (filter (λ (s) (rect-contains? (seam-rect s) col row))
                          (layout-solution-seams solution)))
                (define ds
                  (filter values
                          (for/list ([s (in-list (if (null? seams-at)
                                                     (list seam)
                                                     seams-at))])
                            (layout-seam-drag-start
                             l area row col
                             #:config (frame-layout-config fr)
                             #:seam s
                             #:solution solution))))
                (cond
                  [(null? ds) (values w-base '())]
                  [else
                   (values (set-pointer w-base (drag-pointer ds)) '())])]
               [else
                (define pid (hit-pane-id h))
                (define p (and pid (layout-pane l pid)))
                (cond
                  [(and p (layout-pane-focusable? l (frame-layout-config fr) pid))
                   (define w1 (world-with-frame w-base
                                                (frame-set-layout fr (layout-set-focus l pid))))
                   (define cid (hit-content-pane-id h))
                   (define cp (and cid l (layout-pane l cid)))
                   (define cvid (and cp (pane-active cp)))
                   (cond
                     [(and cvid (memq (pane-kind cp) '(editor sidebar))
                           (hit-content-row h) (hit-content-col h))
                      (define-values (line col*)
                        (world-view-screen->point/nearest
                         w1 cvid (hit-content-row h) (hit-content-col h)))
                      (define-values (w2 fx2)
                        (surface-set-point! caps w1 cvid line col*))
                      (define w3 (set-pointer
                                  w2 (list 'select-drag cid cvid)))
                      (values w3 fx2)]
                     [else (values w1 '())])]
                  [else (values w-base '())])]))
           (cond
             [placement-click?
              (define pid (hit-pane-id h))
              (define p (and pid l (layout-pane l pid)))
              (cond
                [(and p (eq? (pane-kind p) 'editor))
                 (define-values (w* handled?)
                   (placement-commit-to-pane w0 pid caps))
                 (if handled? (values w* '()) (normal-press))]
                [else (normal-press)])]
             [else (normal-press)])]
          [(move)
           (define ptr (session-pointer sess))
           (cond
             [(and (list? ptr) (eq? (car ptr) 'drag))
              (define-values (l* ok?)
                (for/fold ([cur l] [moved? #f])
                          ([d (in-list (pointer-drags ptr))])
                  (define-values (l1 ok1?)
                    (layout-seam-drag-move cur area d row col
                                           #:config (frame-layout-config fr)))
                  (values l1 (or moved? ok1?))))
              (values (if ok?
                          (world-with-frame w0 (frame-set-layout fr l*))
                          w0)
                      '())]
             [(and (list? ptr) (eq? (car ptr) 'select-drag))
              (define pid (cadr ptr)) (define vid (caddr ptr))
              (define content (layout-content-rect l area pid))
              (cond
                [(not content) (values w0 '())]
                [else
                 (define r (- row (rect-y content)))
                 (define c (- col (rect-x content)))
                 (define h (rect-h content))
                 (define-values (w1 fx1)
                   (cond
                     [(< r 0) (surface-scroll! caps w0 vid -1)]
                     [(>= r h) (surface-scroll! caps w0 vid 1)]
                     [else (values w0 '())]))
                 (define-values (line col*)
                   (world-view-screen->point/nearest w1 vid r c))
                 (define-values (w2 fx2)
                   (surface-set-point! caps w1 vid line col* #t))
                 (values w2 (append fx1 fx2))])]
             [else (values w0 '())])]
          [(release)
           (values (set-pointer
                    (world-with-session w0 (session-with-pointer (world-session w0) #f))
                    #f)
                   '())]
          [(scroll-up scroll-down)
           (define h (hit-info w0 l area))
           (define pid (hit-pane-id h))
           (define p (and pid l (layout-pane l pid)))
           (define vid (and p (pane-active p)))
           (cond
             [(not vid) (values w0 '())]
             [else
              (surface-scroll! caps w0 vid
                               (if (eq? token 'scroll-up) -3 3))])]
          [else (values w0 '())])])]
    [_ (values w0 '())]))

;; 显示资源可能在插件 sync 中按需创建；每帧把 #:display-scopes 解析进 frame。
(define (sync-display-scopes caps w)
  (define entries (program-display-scopes (caps-program caps)))
  (define fr (world-frame w))
  (cond
    [(or (not fr) (null? entries)) w]
    [else
     (define scopes0 (frame-view-scopes fr))
     (define scopes
       (for/fold ([h scopes0])
                 ([entry (in-list entries)])
         (define owner (list-ref entry 0))
         (define key (list-ref entry 1))
         (define scope (list-ref entry 2))
         (define vid (q-display-view-id-for w owner key))
         (if vid (hash-set h vid scope) h)))
     (if (equal? scopes scopes0)
         w
         (world-with-frame w (frame-set-view-scopes fr scopes)))]))

;; 每帧 sync：显示 scope -> 基础投影 -> 插件 sync；不改变语义之外的隐藏状态。
(define (sync-frame caps w)
  (define w1 (world-sync-projections! w))
  (define-values (w2 fx) (run-plugin-syncs caps w1))
  (define w3 (sync-display-scopes caps w2))
  (resolve-action-effects caps w3 fx))

(define (step caps w ev)
  (define-values (w1 fx1) (step-event caps w ev))
  ;; 事件产生的 action effects 先解析，让 sync-frame 看到 action 修改后的 world / 插件状态。
  (define-values (w2 fx1*) (resolve-action-effects caps w1 fx1))
  (define-values (w3 fx2) (sync-frame caps w2))
  (define effects (append fx1* fx2))
  (for ([e (in-list effects)])
    (assert-effect-boundary! 'step/effect e))
  (values w3 effects))
