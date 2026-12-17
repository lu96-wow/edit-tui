#lang racket

;;; rebuild/edit-tui/plugins/layout.rkt —— 布局命令插件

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

(define resize-mode-table
  (keys
   [(key 'left) (resize-command 'left)]
   [(key 'right) (resize-command 'right)]
   [(key 'up) (resize-command 'up)]
   [(key 'down) (resize-command 'down)]
   [(key 'b 'ctrl) (mode-exit-command)]
   [(key 'escape) (mode-exit-command)]))

(define layout-command-table
  (keys
   [(key 'w 'ctrl) (key 'left) (split-command 'left)]
   [(key 'w 'ctrl) (key 'right) (split-command 'right)]
   [(key 'w 'ctrl) (key 'up) (split-command 'up)]
   [(key 'w 'ctrl) (key 'down) (split-command 'down)]
   [(key 'w 'ctrl) (key 'c) (make-mode-command 'resize resize-mode-table)]
   [(key 'w 'ctrl) (key 'd) close-command]
   [(key 'x 'ctrl) (key 'left) (focus-command 'left)]
   [(key 'x 'ctrl) (key 'right) (focus-command 'right)]
   [(key 'x 'ctrl) (key 'up) (focus-command 'up)]
   [(key 'x 'ctrl) (key 'down) (focus-command 'down)]
   [(key 'x 'ctrl) (key 'b) cycle-sidebar-command]
   [(key 'x 'ctrl) (key (string->symbol "]")) next-tab-command]
   [(key 'x 'ctrl) (key (string->symbol "[")) prev-tab-command]
   [(key 'x 'ctrl) (key 'p) prev-tab-command]
   [(key 'b 'ctrl) toggle-sidebar-command]))

(define layout-plugin
  (make-plugin
   #:id 'layout
   #:state #t
   #:commands layout-command-table))
