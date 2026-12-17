#lang racket

;;; api/value.rkt —— core 纯值词汇（文本位置 / 选区 / 变更 / 矩形）
;;;
;;; 只导出不可变值和纯变换：不碰 buffer / view / document，不做 IO。

(require "../text/base/width.rkt"
         "../text/base/point.rkt"
         "../text/base/range.rkt"
         "../text/base/selection.rkt"
         "../text/base/change.rkt"
         "../view/base/rect.rkt")

(provide
 ;; point
 point point? point-line point-column
 point<? point=? point<=?
 ;; range
 range range? range-of range-start range-end range-normalize range-empty?
 ;; selection
 caret caret? selection selection? selection-point selection-range selection-empty?
 selection-anchor selection-head
 selection-go selection-extend selection-normalize
 ;; selections
 selections selections? selections-one selections-of
 selections-count selections-items selections-primary selections-primary-index
 selections-add selections-remove selections-set-primary selections-map
 selections-go selections-extend selections-normalize selections-dedupe selections-clamp
 ;; change
 change change? change-kind change-before change-after change-empty?
 ;; display width
 string-display-width
 char-display-width
 ;; rect
 rect rect? rect-x rect-y rect-w rect-h rect-right rect-bottom
 rect-inset rect-inset-sides rect-contains?)
