#lang racket

;;; api/plugin.rkt —— plugin / hook / command 构造面

(require "../core/model/plugin.rkt"
         "../core/model/overlay.rkt"
         "../core/model/program.rkt"
         "../core/model/world.rkt"
         "../core/ops/hook.rkt")

(provide plugin-spec? make-plugin
         (struct-out doc-binding)
         (struct-out command-group)
         guarded-command? make-guarded-command
         make-hook
         (struct-out edit-plan)
         (struct-out change-context)
         make-caps
         plugin-state-ref
         plugin-state-set)

(define (plugin-state-ref w id) (world-plugin-state w id))
(define (plugin-state-set w id v) (world-set-plugin-state w id v))
