#lang racket

;;; api/workspace.rkt —— world.derived 纯切片访问（sources / workspace / face-cache）

(require "../model/world.rkt"
         "../model/query.rkt")

(provide world-workspace-slice
         world-sources-slice
         world-set-workspace-slice
         world-set-sources-slice
         world-face-cache-ref
         world-face-cache-set
         world-analysis-ref
         world-analysis-set)

(define (world-workspace-slice w) (q-workspace w))
(define (world-sources-slice w) (q-sources w))

(define (world-set-workspace-slice w ws)
  (world-with-derived w (derived-with-workspace (world-derived w) ws)))

(define (world-set-sources-slice w srcs)
  (world-with-derived w (derived-with-sources (world-derived w) srcs)))

(define (world-face-cache-ref w key)
  (hash-ref (derived-face-cache (world-derived w)) key #f))

(define (world-face-cache-set w key value)
  (define d (world-derived w))
  (define h (derived-face-cache d))
  (if (eq? (hash-ref h key #f) value)
      w
      (world-with-derived w (derived-with-face-cache d (hash-set h key value)))))

;; 兼容旧调用：已知 key 映射到 typed derived 切片；其它 key 归入显式 face-cache。
(define (world-analysis-ref w key)
  (case key
    [(sources) (q-sources w)]
    [(workspace) (q-workspace w)]
    [else (world-face-cache-ref w key)]))

(define (world-analysis-set w key value)
  (case key
    [(sources) (world-set-sources-slice w value)]
    [(workspace) (world-set-workspace-slice w value)]
    [else (world-face-cache-set w key value)]))
