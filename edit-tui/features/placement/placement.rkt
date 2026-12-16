#lang racket

;;; edit-tui/features/placement/placement.rkt —— 把 view 放进目标 editor pane
;;;
;;; 旧行为：
;;;   打开新文件 / 已打开但 detached 的 view -> placement
;;;   ↑←→↓ 在 editor pane 之间移动焦点
;;;   Enter 放入当前焦点 editor
;;;   鼠标点 editor 也可放入
;;;   Esc 取消
;;;
;;; placement 是 State 上的一个临时模式；host 在 placement 激活时只用
;;; placement-command-table，不混入全局插件命令。

(require "../../core/command/api.rkt"
         "../../core/layout/api.rkt"
         "../../core/focus/api.rkt"
         "../../core/projection/api.rkt"
         (prefix-in p: "../../core/pane/api.rkt")
         "../../editor/api/state.rkt"
         "../../editor/api/layout.rkt")

(provide editor-placement-active?
         editor-placement-view-id
         editor-placement-start
         editor-placement-cancel
         editor-placement-commit
         editor-placement-focus!
         editor-placement-mouse!
         editor-place-into-pane!
         placement-command-table)

(define (editor-placement-active? state)
  (and (state-placement state) #t))

(define (editor-placement-view-id state)
  (state-placement state))

(define (first-editor-pane state)
  (for/first ([pid (in-list (or (editor-visible-editor-panes state) '()))])
    pid))

(define (focus-first-editor state)
  (define pid (first-editor-pane state))
  (cond
    [(not pid) state]
    [else
     (state-with-layout
      state (layout-set-focus (state-layout state) pid))]))

;; 开始 placement：view-id 已经在 engine 里，但还没挂到 pane。
(define (editor-placement-start state vid)
  (define state1
    (state-with-pending
     (state-with-placement state vid) '()))
  (if (eq? (editor-focus-pane-kind state1) 'editor)
      state1
      (focus-first-editor state1)))

(define (editor-placement-cancel ed state)
  (values (state-with-flash
           (state-with-placement state #f)
           "placement cancelled")
          '()))

;; 把 view 加入目标 pane，并让该 view 成为 active。
(define (editor-place-into-pane! ed state pid vid)
  (define l (state-layout state))
  (define-values (l* ok?) (layout-pane-add-view l pid vid))
  (cond
    [(not ok?)
     (values (state-with-flash state "place: target pane missing") #f)]
    [else
     (define l** (layout-set-focus l* pid))
     (values (state-with-flash
              (state-with-placement
               (state-with-layout state l**) #f)
              "view placed")
             #t)]))

(define (target-editor-pane state)
  (define focus (editor-focus-pane state))
  (cond
    [(and focus (eq? (p:pane-kind focus) 'editor)) (p:pane-id focus)]
    [else (first-editor-pane state)]))

(define (editor-placement-commit ed state)
  (define vid (editor-placement-view-id state))
  (define pid (target-editor-pane state))
  (cond
    [(not vid) (values state '())]
    [(not pid) (values (state-with-flash state "place: no editor pane") '())]
    [else
     (define-values (state* ok?) (editor-place-into-pane! ed state pid vid))
     (values state* '())]))

(define (next-editor-in-direction state from dir)
  (define l (state-layout state))
  (define area (state-screen state))
  (let loop ([at from] [seen '()])
    (define next (and l area
                      (layout-focus-neighbor l area (state-layout-config state) at dir)))
    (cond
      [(not next) #f]
      [(memv next seen) #f]
      [(eq? (p:pane-kind (layout-pane l next)) 'editor) next]
      [else (loop next (cons next seen))])))

(define (editor-placement-focus! ed state dir)
  (define from (editor-focus-pane-id state))
  (define to (next-editor-in-direction state from dir))
  (cond
    [to (values (state-with-layout
                 state
                 (layout-set-focus (state-layout state) to))
                '())]
    [else (values (state-with-flash state (format "place: no editor to the ~a" dir))
                  '())]))

;; 鼠标：placement 中点到 editor pane 就放入；返回 handled?。
(define (editor-placement-mouse! ed state row col)
  (define l (state-layout state))
  (define area (state-screen state))
  (cond
    [(or (not l) (not area)) (values state '() #f)]
    [else
     (define h (layout-hit l area row col))
     (define pid (hit-pane-id h))
     (define p (and pid (layout-pane l pid)))
     (cond
       [(and p (eq? (p:pane-kind p) 'editor) (editor-placement-view-id state))
        (define-values (state* ok?)
          (editor-place-into-pane! ed state pid (editor-placement-view-id state)))
        (values state* '() ok?)]
       [else (values state '() #f)])]))

(define (placement-command dir)
  (λ (ed state) (editor-placement-focus! ed state dir)))

(define placement-command-table
  (keys
   [(key 'enter)  (λ (ed state) (editor-placement-commit ed state))]
   [(key 'escape) (λ (ed state) (editor-placement-cancel ed state))]
   [(key 'left)   (placement-command 'left)]
   [(key 'right)  (placement-command 'right)]
   [(key 'up)     (placement-command 'up)]
   [(key 'down)   (placement-command 'down)]))
