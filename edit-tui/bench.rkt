#lang racket

;;; edit-tui/bench.rkt —— 简单本地基准（不入测试套件）
;;;   racket edit-tui/bench.rkt

(require racket/string
         "app/bootstrap.rkt"
         "app/plugins.rkt"
         "./core/model/world.rkt"
         "./core/model/query.rkt"
         "./core/model/program.rkt"
         "./core/ops/step.rkt"
         "./core/ops/surface.rkt"
         "render/bridge.rkt"
         "plugins/racket-color.rkt"
         "plugins/workspace.rkt"
         "core/api.rkt")

(define (now-ms) (current-inexact-milliseconds))

(define (run-bench label n thunk)
  (thunk)
  (define t0 (now-ms))
  (for ([_ (in-range n)]) (thunk))
  (define ms (/ (- (now-ms) t0) n))
  (printf "~a: ~a 次，平均 ~a ms/次\n" label n (real->decimal-string ms 3)))

(define (big-text n-lines)
  (string-join
   (for/list ([i (in-range n-lines)])
     (format "(define (fn-~a x) (+ x ~a))" i i))
   "\n"))

(define (racket-text n-lines)
  (string-append "#lang racket\n" (big-text n-lines)))

(define (make-room world caps)
  (define-values (w1 _fx1) (step caps world (list 'resize 100 30)))
  (define-values (rs _r _s _scr _cold) (world->render-frame w1 empty-render-state))
  (values w1 rs))

(define (bench-edit-render label w caps rs iterations)
  (run-bench
   label iterations
   (lambda ()
     (define-values (wa _) (surface-set-point! caps w editor-vid 100 0))
     (define-values (wb _fx) (surface-insert! caps wa editor-vid "x"))
     (define-values (rs* _r _s _scr _cold) (world->render-frame wb rs))
     (void rs*))))

(define (bench-no-plugin n-lines iterations)
  (define-values (p w0)
    (bootstrap #:initial-text (big-text n-lines)
               #:initial-name "big.txt"
               #:initial-path "/tmp/bench-big.txt"
               #:screen (rect 0 0 100 30)))
  (define caps (make-caps p))
  (define-values (w rs) (make-room w0 caps))
  (bench-edit-render (format "edit + render 无插件 (~a 行)" n-lines)
                     w caps rs iterations))

(define (bench-color n-lines iterations)
  (define-values (p w0)
    (bootstrap #:initial-text (racket-text n-lines)
               #:initial-name "big.rkt"
               #:initial-path "/tmp/bench-big.rkt"
               #:plugins (list racket-color-plugin)
               #:async? #f
               #:screen (rect 0 0 100 30)))
  (define caps (make-caps p))
  (define-values (w rs) (make-room w0 caps))
  (bench-edit-render (format "racket-color sync + render (~a 行)" n-lines)
                     w caps rs iterations))

(define (bench-workspace n-lines iterations)
  (define-values (p w0)
    (bootstrap #:initial-text (racket-text n-lines)
               #:initial-name "big.rkt"
               #:initial-path "/tmp/bench-ws.rkt"
               #:plugins (list workspace-plugin)
               #:async? #f
               #:screen (rect 0 0 100 30)))
  (define caps (make-caps p))
  (define-values (w rs) (make-room w0 caps))
  (bench-edit-render (format "workspace sync + render (~a 行)" n-lines)
                     w caps rs iterations))

(define (bench-default n-lines iterations)
  (define-values (p w0)
    (bootstrap #:initial-text (racket-text n-lines)
               #:initial-name "big.rkt"
               #:initial-path "/tmp/bench-default.rkt"
               #:plugins (default-plugins "/tmp")
               #:services (default-services)
               #:workspace-root "/tmp"
               #:async? #t
               #:screen (rect 0 0 100 30)))
  (define caps (make-caps p))
  (define-values (w rs) (make-room w0 caps))
  (bench-edit-render (format "默认插件 step + render (~a 行, async)" n-lines)
                     w caps rs iterations))

(bench-no-plugin 10000 100)
(bench-color 3000 30)
(bench-workspace 2000 20)
(bench-default 1000 10)
