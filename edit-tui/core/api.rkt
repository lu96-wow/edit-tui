#lang racket

;;; edit-tui/core/api.rkt —— 纯数据 / 算法面
;;;
;;; 这一层只导出值和纯函数：point / range / selection / change / rect，
;;; 以及命令表 / 键 token。
;;;
;;; 不导出：buffer / view 可变操作、engine、hook、插件、IO、事件循环。
;;; 需要 buffer / view / render panel / render 能力时 require 对应的 core api 子模块。

(require "../../rebuild/core/api/value.rkt"
         "command/api.rkt")

(provide (all-from-out "../../rebuild/core/api/value.rkt"
                       "command/api.rkt"))
