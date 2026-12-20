#lang racket

;;; edit-tui/plugins/layout.rkt —— 布局命令插件

(require "../api/value.rkt"
         "../api/plugin.rkt"
         "../api/layout.rkt")

(provide layout-plugin)

(define (with-ps command)
  (lambda (caps w ps)
    (define-values (w* fx) (command caps w))
    (values w* ps fx)))

(define (split-command dir) (with-ps (lambda (caps w) (world-split! caps w dir))))
(define (focus-command dir) (with-ps (lambda (caps w) (world-focus! caps w dir))))
(define (resize-command dir) (with-ps (lambda (caps w) (world-resize! caps w dir))))
(define close-command (with-ps world-close!))
(define cycle-sidebar-command (with-ps world-cycle-sidebar-view!))
(define toggle-sidebar-command (with-ps world-toggle-sidebar!))

(define (next-tab-command caps w ps)
  (define-values (w* fx) (world-cycle-editor-view! caps w 1))
  (values w* ps fx))
(define (prev-tab-command caps w ps)
  (define-values (w* fx) (world-cycle-editor-view! caps w -1))
  (values w* ps fx))


(define layout-named-commands
  (list
   (cons 'layout/split-left (split-command 'left))
   (cons 'layout/split-right (split-command 'right))
   (cons 'layout/split-up (split-command 'up))
   (cons 'layout/split-down (split-command 'down))
   (cons 'layout/resize-mode (make-mode-command 'resize (keys)))
   (cons 'layout/close-pane close-command)
   (cons 'layout/focus-left (focus-command 'left))
   (cons 'layout/focus-right (focus-command 'right))
   (cons 'layout/focus-up (focus-command 'up))
   (cons 'layout/focus-down (focus-command 'down))
   (cons 'layout/cycle-sidebar cycle-sidebar-command)
   (cons 'layout/next-tab next-tab-command)
   (cons 'layout/prev-tab prev-tab-command)
   (cons 'layout/toggle-sidebar toggle-sidebar-command)
   (cons 'layout/resize-left (resize-command 'left))
   (cons 'layout/resize-right (resize-command 'right))
   (cons 'layout/resize-up (resize-command 'up))
   (cons 'layout/resize-down (resize-command 'down))
   (cons 'layout/resize-exit (mode-exit-command))))

(define layout-plugin
  (make-plugin
   #:id 'layout
   #:state #t
   #:named-commands layout-named-commands))
