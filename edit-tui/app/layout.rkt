#lang racket

;;; edit-tui/app/layout.rkt —— app 初始布局装配
;;;
;;; 这是 host assembly：知道 editor / status / sidebar / docs 这些具体 kind。
;;; editor/layout.rkt 只保留通用布局操作，不再知道这些具体面板。

(require "../core/layout/api.rkt"
         (prefix-in p: "../core/pane/api.rkt")
         "../config/layout/default.rkt")

(provide make-editor-layout
         default-layout-config)

(define (make-editor-layout #:editor-view editor-vid
                            #:editor-pane-id [editor-pid 'editor]
                            #:status-view [status-vid #f]
                            #:status-views [status-views
                                           (if status-vid (list status-vid) '())]
                            #:status-pane-id [status-pid 'status]
                            #:sidebar-view [sidebar-vid #f]
                            #:sidebar-views [sidebar-views
                                            (if sidebar-vid (list sidebar-vid) '())]
                            #:sidebar-pane-id [sidebar-pid 'filetree]
                            #:sidebar-w [sidebar-w 24]
                            #:docs-view [docs-vid #f]
                            #:docs-pane-id [docs-pid 'docs]
                            #:docs-ratio [docs-ratio 20/23]
                            #:errors-view [errors-vid #f]
                            #:errors-pane-id [errors-pid 'errors]
                            #:errors-ratio [errors-ratio 15/23])
  (define editor-pane
    (p:make-pane editor-pid 'editor
                  #:views (list editor-vid)
                  #:active editor-vid
                  #:borders '(up down left right)))
  (define l0
    (make-layout #:root (make-leaf editor-pid)
                 #:panes (hash editor-pid editor-pane)
                 #:focus editor-pid))
  (define l1
    (cond
      [(null? sidebar-views) l0]
      [else
       (define sidebar-pane
         (p:make-pane sidebar-pid 'sidebar
                       #:views sidebar-views
                       #:active (car sidebar-views)
                       #:fixed-w sidebar-w
                       #:borders '(right)))
       (define-values (l* ok?)
         (layout-pane-attach l0 editor-pid 'left sidebar-pane))
       (unless ok?
         (error 'make-editor-layout "sidebar attach failed"))
       l*]))
  (define l2
    (cond
      [(null? status-views) l1]
      [else
       (define status-pane
         (p:make-pane status-pid 'status
                       #:views status-views
                       #:active (car status-views)
                       #:fixed-h 1))
       (define-values (l* ok?)
         (layout-pane-attach l1 editor-pid 'down status-pane))
       (unless ok?
         (error 'make-editor-layout "status attach failed"))
       l*]))
  (define l3
    (cond
      [(not docs-vid) l2]
      [else
       (define docs-pane
         (p:make-pane docs-pid 'docs
                       #:views (list docs-vid)
                       #:active docs-vid
                       #:borders '(up down left right)))
       (define-values (l* ok?)
         (layout-pane-attach l2 editor-pid 'down docs-pane #:ratio docs-ratio))
       (unless ok?
         (error 'make-editor-layout "docs attach failed"))
       l*]))
  (cond
    [(not errors-vid) l3]
    [else
     (define errors-pane
       (p:make-pane errors-pid 'errors
                     #:views (list errors-vid)
                     #:active errors-vid
                     #:borders '(up down left right)))
     (define-values (l* ok?)
       (layout-pane-attach l3 editor-pid 'down errors-pane #:ratio errors-ratio))
     (unless ok?
       (error 'make-editor-layout "errors attach failed"))
     l*]))
