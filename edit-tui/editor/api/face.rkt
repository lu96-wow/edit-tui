#lang racket

;;; edit-tui/editor/api/face.rkt —— 后台 face 写入目标
;;;
;;; 目标捕获 document 版本；整轨一次 swap。不是通用状态写入口。

(require "../face-target.rkt"
         "../face-submit.rkt")

(provide (struct-out face-target)
         editor-doc-face-target
         face-target-set-face-lines!
         face-submit!)
