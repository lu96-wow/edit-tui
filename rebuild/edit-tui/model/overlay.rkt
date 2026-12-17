#lang racket

;;; rebuild/edit-tui/model/overlay.rkt —— 插件浮层描述（纯值）

(provide (struct-out editor-overlay) make-editor-overlay)

(struct editor-overlay
  (view-id anchor-view-id rect borders face weight deep)
  #:transparent)

(define (make-editor-overlay view-id rect
                             #:anchor-view-id [anchor-view-id #f]
                             #:borders [borders '(up down left right)]
                             #:face [face 'float-border]
                             #:weight [weight 100]
                             #:deep [deep 100])
  (editor-overlay view-id anchor-view-id rect borders face weight deep))
