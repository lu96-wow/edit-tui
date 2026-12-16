#lang racket

;;; edit-tui/editor/api/runtime.rkt —— 异步 job / timer / overlay / workspace 只读面
;;;
;;; 插件只提交 job、读结果、调度 timer、声明 overlay；账本与 runtime 写回在 host。

(require "../../core/job/api.rkt"
         "../overlay.rkt"
         "../job.rkt"
         "../timer.rkt"
         "../context.rkt")

(provide
 ;; job 纯值 / service
 (all-from-out "../../core/job/api.rkt")
 ;; job-result-event + 提交入口
 (struct-out job-result-event)
 state-submit-job
 ;; timer
 timer-event? timer-event-id
 editor-schedule-timer! editor-cancel-timer!
 ;; overlay
 (struct-out editor-overlay)
 make-editor-overlay
 ;; host 维护的语言分析快照（只读）
 editor-workspace)
