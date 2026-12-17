#lang racket

;;; edit-tui/focus/api.rkt —— 焦点导航 API

(require "model.rkt")

(provide layout-pane-focusable?
         layout-focusable-panes
         layout-focus-pane-at
         layout-focus-neighbor)
