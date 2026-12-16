#lang racket

;;; edit-tui/editor/api/plugin.rkt —— 插件 / hook 构造面
;;;
;;; 插件不拿 host 编排、editor 实例、engine、hook registry。
;;; edit-context / change-context 不导出 engine 字段。

(require "../plugin.rkt"
         "../hooks.rkt")

(provide plugin? make-plugin
         (struct-out command-group)
         guarded-command? make-guarded-command
         make-hook
         (except-out (struct-out edit-context) edit-context-engine)
         (except-out (struct-out change-context) change-context-engine))
