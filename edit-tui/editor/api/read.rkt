#lang racket

;;; edit-tui/editor/api/read.rkt —— 文档 / view 只读查询
;;;
;;; ed + id 查询；不把 engine 句柄交给插件。

(require "../context.rkt"
         "../engine/read.rkt")

(provide editor-view-text
         editor-doc-text
         editor-doc-lines
         editor-view-lines
         editor-doc-version
         editor-doc-readonly?
         editor-view-doc-id
         editor-doc-kind
         editor-view-kind
         editor-doc-ids
         editor-user-doc-ids
         editor-ui-doc-ids
         editor-user-view-ids
         editor-ui-view-ids
         editor-view-ids-for-doc
         editor-view-point-line
         editor-view-point-column
         editor-view-primary-range
         editor-view-range-text
         editor-view-anchor-point
         editor-view-width
         editor-view-height
         editor-view-line-numbers?
         editor-view-cursor-screen-position
         editor-view-face-at)

(define (editor-view-text ed vid)
  (engine-view-text (editor-engine ed) vid))
(define (editor-doc-text ed did)
  (engine-doc-text (editor-engine ed) did))
(define (editor-doc-lines ed did)
  (engine-doc-lines (editor-engine ed) did))

(define (editor-view-lines ed vid)
  (define engine (editor-engine ed))
  (define did (engine-view-doc-id engine vid))
  (and did (engine-doc-lines engine did)))
(define (editor-doc-version ed did)
  (engine-doc-version (editor-engine ed) did))
(define (editor-doc-readonly? ed did)
  (engine-doc-readonly-flag (editor-engine ed) did))
(define (editor-view-doc-id ed vid)
  (engine-view-doc-id (editor-engine ed) vid))
(define (editor-doc-kind ed did)
  (engine-doc-kind (editor-engine ed) did))
(define (editor-view-kind ed vid)
  (engine-view-kind (editor-engine ed) vid))
(define (editor-doc-ids ed)
  (engine-doc-ids (editor-engine ed)))
(define (editor-user-doc-ids ed)
  (engine-user-doc-ids (editor-engine ed)))
(define (editor-ui-doc-ids ed)
  (engine-ui-doc-ids (editor-engine ed)))
(define (editor-user-view-ids ed)
  (engine-user-view-ids (editor-engine ed)))
(define (editor-ui-view-ids ed)
  (engine-ui-view-ids (editor-engine ed)))
(define (editor-view-ids-for-doc ed did)
  (engine-view-ids-for-doc (editor-engine ed) did))
(define (editor-view-point-line ed vid)
  (engine-view-point-line (editor-engine ed) vid))
(define (editor-view-point-column ed vid)
  (engine-view-point-column (editor-engine ed) vid))
(define (editor-view-primary-range ed vid)
  (engine-view-primary-range (editor-engine ed) vid))
(define (editor-view-range-text ed vid r)
  (engine-view-range-text (editor-engine ed) vid r))
(define (editor-view-anchor-point ed vid)
  (engine-view-anchor-point (editor-engine ed) vid))
(define (editor-view-width ed vid)
  (engine-view-width (editor-engine ed) vid))
(define (editor-view-height ed vid)
  (engine-view-height (editor-engine ed) vid))
(define (editor-view-line-numbers? ed vid)
  (engine-view-line-numbers? (editor-engine ed) vid))
(define (editor-view-cursor-screen-position ed vid)
  (engine-view-cursor-screen-position (editor-engine ed) vid))
(define (editor-view-face-at ed vid line col)
  (engine-view-face-at (editor-engine ed) vid line col))
