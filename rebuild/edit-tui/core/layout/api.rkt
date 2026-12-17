#lang racket

;;; edit-tui/core/layout/api.rkt —— 布局 API
;;;
;;; 聚合实现：config（规则模型）/ tree（结构+查询）/ solve（rect+seam）/
;;; ops（结构编辑+拖动）。

(require "config.rkt"
         "tree.rkt"
         "solve.rkt"
         "ops.rkt")

(provide
 (all-from-out "config.rkt")

 ;; 节点 / layout 状态
 make-leaf leaf? leaf-pane-id
 (struct-out split)
 (struct-out layout)
 layout-empty? layout-node? layout-tree?
 make-layout empty-layout

 ;; 焦点
 layout-set-focus
 layout-solve-key

 ;; pane 资源
 layout-pane-add layout-pane-add-view layout-pane layout-pane-resources layout-pane-ids
 layout-pane-for-view
 layout-visible-pane-ids layout-pane-update
 layout-pane-visible? layout-pane-fixed-size layout-subtree-visible?

 ;; pane 内 view 切换
 layout-pane-view-ids
 layout-pane-active-view
 layout-pane-set-active-view
 layout-pane-cycle-active-view

 ;; 结构
 find-parent-split
 find-split
 update-split
 layout-split
 layout-pane-attach
 layout-pane-remove
 layout-pane-clear-content
 layout-pane-set-fixed
 layout-pane-resize
 layout-split-set-ratio

 ;; 隐藏 / 显示 / 焦点回退
 layout-pane-hide
 layout-pane-show
 layout-focus-fallback

 ;; layout-solve
 layout-solve
 layout-solution? layout-solution-pane-rects
 layout-solution-split-rects layout-solution-seams
 layout-pane-rects layout-split-rects
 layout-seams layout-seam-at layout-pane-id-at

 ;; 接缝 / 拖动
 seam? seam-split-id seam-axis seam-rect
 layout-seam-resize
 (struct-out drag) drag? drag-split-id drag-axis drag-start-row drag-start-col drag-start-ratio
 drag-start-left drag-fixed-side
 layout-seam-drag-start layout-seam-drag-move

 ;; 校验
 layout-validate layout-valid?)
