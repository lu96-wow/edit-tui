#lang racket

;;; api/render.rkt —— 渲染公开能力：屏幕值 / 全量与增量渲染 / 光标定位
;;;
;;; render cache 是值、由宿主持有；core 无全局渲染状态。

(require "../editor/render.rkt"
         "../view/base/screen.rkt"
         "../view/patch.rkt")

(provide
 ;; 屏幕值词汇
 (struct-out run) (struct-out cursor) (struct-out region) (struct-out screen)
 screen-row screen->string
 (struct-out piece)
 ;; 渲染入口
 render-display render-display-patch render-cache-screen
 ;; 焦点光标定位（单焦点模型）
 panel-cursor-position panel-cursor-position/visible screen-primary-cursor)
