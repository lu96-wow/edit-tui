#lang racket

;;; api/track.rkt —— 持久化行序列（track）公开能力
;;;
;;; 这是 core 为持久化文本快照 / 增量行编辑暴露的低层只读/写值 API；
;;; 宿主只通过本模块使用 track，不直接 require core/text/base/track.rkt。
;;; document / history 的结构仍保持不透明。

(require "../text/base/track.rkt")

(provide (all-from-out "../text/base/track.rkt"))
