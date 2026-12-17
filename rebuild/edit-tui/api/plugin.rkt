#lang racket

;;; api/plugin.rkt —— plugin / hook / command 构造面

(require "../model/plugin.rkt"
         "../model/overlay.rkt"
         "../model/program.rkt"
         "../ops/hook.rkt")

(provide plugin-spec? make-plugin
         (struct-out command-group)
         guarded-command? make-guarded-command
         make-hook
         (struct-out edit-plan)
         (struct-out change-context)
         make-caps)
