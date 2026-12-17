#lang racket

;;; api/workspace.rkt —— world.analysis 纯切片访问（sources / workspace）

(require "../model/world.rkt"
         "../model/query.rkt")

(provide world-workspace-slice
         world-sources-slice
         world-set-workspace-slice
         world-set-sources-slice)

(define (world-workspace-slice w) (q-workspace w))
(define (world-sources-slice w) (q-sources w))

(define (world-set-workspace-slice w ws)
  (world-with-analysis w (hash-set (world-analysis w) 'workspace ws)))

(define (world-set-sources-slice w srcs)
  (world-with-analysis w (hash-set (world-analysis w) 'sources srcs)))
