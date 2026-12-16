#lang racket

;;; api/panel.rkt —— panel 公开能力：值 / 几何 / 命中 / 导航 / 同步
;;;
;;; panel 无身份、不可变；宿主用自己的 id ↔ panel 映射管理增删 / 归属。
;;; 尺寸真相在 panel.rect，写回 view 只经 panels-sync!。

(require "../editor/panel-ops.rkt"
         "../editor/query.rkt"
         "../editor/sync.rkt"
         "../view/panel.rkt")

(provide
 ;; panel 值
 panel panel? panel-view panel-rect panel-borders panel-deep panel-face panel-weight
 make-panel empty-panel panel-empty?
 borders-all borders-none panel-content
 ;; 命中 / 导航 / 纯几何
 panel-at panel-at-all panel-move panel-neighbor panel-depth-neighbor
 panel-screen->content panel-content->screen
 ;; panel 值变换
 panel-with-view panel-with-rect panel-shift panel-resize
 panel-with-borders panel-with-deep panel-with-face panel-with-weight
 buffer-add-panel! panel-sync! panels-sync!
 ;; panel ↔ 文档坐标
 panel-screen-position->point panel-point->screen-position
 panel-set-point!)
