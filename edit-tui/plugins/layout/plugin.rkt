#lang racket

;;; edit-tui/plugins/layout/plugin.rkt —— 布局命令插件
;;;
;;; 插件通过 commands 贡献 key -> command。命令是普通过程：
;;;   (ed state -> (values state' actions))
;;;
;;; host 只负责合并 command-table 并解释返回值；不需要知道 split/focus 的实现。

(require "../../core/command/api.rkt"
         "../../editor/api.rkt"
         "../../features/sidebar/api.rkt")

(provide layout-plugin)

;; 插件命令只写自己的 ps；布局操作返回的 state / actions 原样交给 host。
(define (with-ps command)
  (λ (ed state ps)
    (define-values (state* actions) (command ed state))
    (values state* ps actions)))

(define (split-command dir)
  (with-ps (λ (ed state) (editor-split! ed state dir))))

(define (focus-command dir)
  (with-ps (λ (ed state) (editor-focus! ed state dir))))

(define (resize-command dir)
  (with-ps (λ (ed state) (editor-resize! ed state dir))))

(define close-command (with-ps editor-close!))
(define cycle-sidebar-command (with-ps editor-cycle-sidebar-view!))

(define (next-tab-command ed state ps)
  (define-values (state* actions) (editor-cycle-editor-view! ed state 1))
  (values state* ps actions))

(define (prev-tab-command ed state ps)
  (define-values (state* actions) (editor-cycle-editor-view! ed state -1))
  (values state* ps actions))

(define toggle-sidebar-command (with-ps editor-toggle-sidebar!))

;; C-w c 进入 resize 模式。模式表独占键盘，方向键可以连续调整；C-b / Esc 退出。
(define resize-mode-table
  (keys
   [(key 'left)  (resize-command 'left)]
   [(key 'right) (resize-command 'right)]
   [(key 'up)    (resize-command 'up)]
   [(key 'down)  (resize-command 'down)]
   [(key 'b 'ctrl) (mode-exit-command)]
   [(key 'escape)  (mode-exit-command)]))

(define layout-command-table
  (keys
   [(key 'w 'ctrl) (key 'left)  (split-command 'left)]
   [(key 'w 'ctrl) (key 'right) (split-command 'right)]
   [(key 'w 'ctrl) (key 'up)    (split-command 'up)]
   [(key 'w 'ctrl) (key 'down)  (split-command 'down)]
   [(key 'w 'ctrl) (key 'c)     (make-mode-command 'resize resize-mode-table)]
   [(key 'w 'ctrl) (key 'd)     close-command]
   [(key 'x 'ctrl) (key 'left)  (focus-command 'left)]
   [(key 'x 'ctrl) (key 'right) (focus-command 'right)]
   [(key 'x 'ctrl) (key 'up)    (focus-command 'up)]
   [(key 'x 'ctrl) (key 'down)  (focus-command 'down)]
   [(key 'd 'ctrl)              close-command]
   [(key 'x 'ctrl) (key 'b)     cycle-sidebar-command]
   [(key 'x 'ctrl) (key (string->symbol "]")) next-tab-command]
   [(key 'x 'ctrl) (key (string->symbol "[")) prev-tab-command]
   [(key 'x 'ctrl) (key 'p)     prev-tab-command]
   [(key 'b 'ctrl)              toggle-sidebar-command]))

(define layout-plugin
  (make-plugin
   #:id 'layout
   #:state #t
   #:commands layout-command-table))
