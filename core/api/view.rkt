#lang racket

;;; api/view.rkt —— view 公开能力：生命周期 / 选区导航 / 视口 / 查询
;;;
;;; view 是 buffer 的一位查看者：保存 selections + viewport；文本 / face 属于 buffer。

(require "../editor/state.rkt"
         "../editor/ops.rkt"
         "../editor/query.rkt")

(provide
 ;; 生命周期
 buffer-add-view! buffer-close-view!
 view? view-buffer view-selections
 ;; 文本 / face 查询
 view-string view-lines view-line view-char-at view-range-text view-face-at
 ;; 选区 / 导航
 view-nav! view-left! view-right! view-up! view-down! view-home! view-end!
 view-set-selections! view-set-point! view-select-all!
 view-add-selection! view-remove-selection!
 view-copy-text view-selection-text
 ;; 视口操作（意图名）
 view-scroll-to-line! view-scroll-to-column! view-scroll-to-point!
 view-scroll! view-ensure! view-ensure-cursor-position!
 view-set-mode! view-toggle-line-numbers! view-resize!
 ;; 视口 / 选区查询
 view-mode view-line-numbers? view-top-line view-left-column
 view-width view-height view-anchor view-anchor-point view-visible-range
 view-point view-point-line view-point-column
 view-primary view-primary-range view-selection-count
 view-cursor-screen-position view-point->screen-position view-screen-position->point)
