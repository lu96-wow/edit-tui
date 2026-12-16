#lang racket

;;; edit-tui/editor/api/state.rkt —— state 读取 + 有限会话更新
;;;
;;; 只给插件 / feature 需要的 state 视图：不导出 constructor、plugin-states
;;; 写入口或 resource 变更入口。helper 同时接受 app-state 和 editor-core。

(require "../state.rkt")

(provide (struct-out select-drag)
         state-with-flash
         state-workspace-root
         state-drag
         state-select-drag
         state-find
         state-with-drag
         state-with-select-drag
         state-with-find
         state-with-layout
         state-with-pending
         state-with-input
         state-input-seed
         state-with-placement
         state-resource-for-doc
         state-doc-mode
         state-opened-paths
         state-resources
         state-layout
         state-layout-config
         state-screen
         state-input
         state-placement
         state-async?)
