#lang racket

;;; edit-tui/editor/api/value.rkt —— 纯值词汇
;;;
;;; point / range / selection / change / rect + 命令键值，以及 core 的
;;; panel / buffer / view 纯值构造器与类型判断。
;;; 不碰 editor 实例、state、engine 或 IO。

(require "../../core/api.rkt"
         (only-in "../../../rebuild/core/api/panel.rkt"
                  panel panel? make-panel empty-panel panel-empty?
                  borders-all borders-none)
         (only-in "../../../rebuild/core/api/buffer.rkt" buffer?)
         (only-in "../../../rebuild/core/api/view.rkt" view?))

(provide (all-from-out "../../core/api.rkt")
         panel panel? make-panel empty-panel panel-empty?
         borders-all borders-none
         buffer? view?)
