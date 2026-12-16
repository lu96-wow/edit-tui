#lang racket

;;; edit-tui/editor/api/edit.rkt —— 编辑操作面
;;;
;;; 所有用户可见编辑 / 选区 / 视口 / 历史操作都走 surface（带 hook / changes）。

(require "../ops/surface.rkt")

(provide editor-insert!
         editor-delete!
         editor-paste!
         editor-move!
         editor-set-point!
         editor-select!
         editor-scroll!
         editor-undo!
         editor-redo!
         editor-kill-line!
         editor-ensure!
         editor-replace-range!
         editor-replace-lines!
         editor-replace-text!)

(define (editor-insert! ed state vid text)
  (surface-insert! ed state vid text))
(define (editor-delete! ed state vid kind)
  (surface-delete! ed state vid kind))
(define (editor-paste! ed state vid bytes)
  (surface-paste! ed state vid bytes))
(define (editor-move! ed state vid dir [extend? #f])
  (surface-move! ed state vid dir extend?))
(define (editor-set-point! ed state vid line col [extend? #f])
  (surface-set-point! ed state vid line col extend?))
(define (editor-select! ed state vid sels)
  (surface-select! ed state vid sels))
(define (editor-scroll! ed state vid which)
  (surface-scroll! ed state vid which))
(define (editor-undo! ed state vid)
  (surface-undo! ed state vid))
(define (editor-redo! ed state vid)
  (surface-redo! ed state vid))
(define (editor-kill-line! ed state vid)
  (surface-kill-line! ed state vid))
(define (editor-ensure! ed state vid)
  (surface-ensure! ed state vid))
(define (editor-replace-range! ed state vid r text)
  (surface-replace-range! ed state vid r text))
(define (editor-replace-lines! ed state vid start-line end-line lines)
  (surface-replace-lines! ed state vid start-line end-line lines))
(define (editor-replace-text! ed state vid text)
  (surface-replace-text! ed state vid text))
