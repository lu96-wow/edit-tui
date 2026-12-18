#lang racket

(require rackunit
         racket/file
         racket/path
         racket/string
         "../edit-tui/app/bootstrap.rkt"
         "../edit-tui/app/plugins.rkt"
         "../edit-tui/core/model/world.rkt"
         "../edit-tui/core/model/query.rkt"
         "../edit-tui/core/model/program.rkt"
         "../edit-tui/core/model/pure-data.rkt"
         "../edit-tui/core/ops/step.rkt"
         "../edit-tui/core/ops/surface.rkt"
         "../edit-tui/core/ops/workflow.rkt"
         "../edit-tui/host/effects.rkt"
         "../edit-tui/core/api.rkt"
         "../edit-tui/core/face/api.rkt"
         "../edit-tui/core/job/api.rkt")

;;; ════════════════ 1. 纯边界数据谓词 ════════════════

(check-true (pure-boundary-data? '()))
(check-true (pure-boundary-data? "text"))
(check-true (pure-boundary-data? '(effect 'job/submit 1 'k (("a" . "b")) #f)))
(check-true (pure-boundary-data? (face 'fg 'bg '(bold))))
(check-true (pure-boundary-data? (job-error "boom")))

(check-false (pure-boundary-data? (hash 'a 1)))
(check-false (pure-boundary-data? (vector 1 2)))
(check-false (pure-boundary-data? (box 1)))
(check-false (pure-boundary-data? (lambda () 1)))
(check-false (pure-boundary-data? (string->path "/tmp/x")))

(struct sample (x) #:transparent)
(check-false (pure-boundary-data? (sample 1)))
(check-exn exn:fail?
           (lambda () (assert-pure-boundary! 'test (hash 'a 1))))

;;; ════════════════ 2. q-open-texts 是排序 alist，不是 hash ════════════════

(let ()
  (define-values (p w0)
    (bootstrap #:initial-text "abc"
               #:initial-name "a.txt"
               #:initial-path "/tmp/boundary-open.txt"
               #:screen (rect 0 0 40 10)))
  (define open (q-open-texts w0))
  (check-true (list? open))
  (check-true (pure-boundary-data? open))
  (check-equal? (car open) (cons "/tmp/boundary-open.txt" "abc"))
  ;; 语言层边界转换回 hash。
  (check-equal? (hash-ref (open-texts->hash open) "/tmp/boundary-open.txt") "abc"))

;;; ════════════════ 3. host effect 解释器拒绝不纯 service 结果 ════════════════

(let ()
  (define reg
    (make-service-registry
     (list (service 'bad-result (lambda (_payload) (hash 'a 1))))))
  (define events (run-effects (list (effect 'job/submit 1 'bad-result '() #f)) reg))
  (check-equal? (length events) 1)
  (define ev (car events))
  (check-equal? (car ev) 'job-result)
  (check-true (job-error? (list-ref ev 3))))

;;; ════════════════ 4. 默认插件实际 effect 都通过纯边界检查 ════════════════

(let* ([root (path->string (make-temporary-directory))]
       [main (build-path root "main.rkt")]
       [dep (build-path root "dep.rkt")])
  (display-to-file "#lang racket\n(provide dep-name)\n(define (dep-name x) x)\n"
                   dep #:exists 'truncate)
  (display-to-file "#lang racket\n(require \"dep.rkt\")\n(define (main x) (dep-name x))\n"
                   main #:exists 'truncate)
  (define-values (p w0)
    (bootstrap #:initial-text (file->string main)
               #:initial-name "main.rkt"
               #:initial-path (path->string main)
               #:plugins (default-plugins root)
               #:services (default-services)
               #:workspace-root root
               #:async? #t
               #:screen (rect 0 0 80 24)))
  (define caps (make-caps p))
  ;; step 内部会校验返回的 effects；任何 hash/struct 泄漏都会直接抛错。
  (define-values (w1 _fx1) (step caps w0 (list 'resize 80 24)))
  ;; 光标放到 main 的 "ma" 前缀，再触发 completion job（payload 原本含 open hash）。
  (define-values (wp _fsp) (surface-set-point! caps w1 editor-vid 1 11))
  (define-values (w2 fx2) (step caps wp (list 'key (key 'o 'ctrl))))
  (check-true (and (for/or ([e (in-list fx2)])
                     (and (pair? e) (eq? (car e) 'effect)
                          (eq? (cadr e) 'job/submit)
                          (eq? (list-ref e 3) 'completion)))
                   #t))
  ;; 触发 docs 本地查询/异步 job。
  (define-values (w3 _fx3) (step caps w2 (list 'key (key 'd 'alt))))
  (check-true (and w3 #t))
  ;; 触发双语 mirror 打开。
  (define-values (w4 _fx4) (step caps w3 (list 'key (key 'l 'alt))))
  (check-true (and w4 #t))
  ;; 所有产出的 effect 仍是纯数据。
  (for ([w (in-list (list w1 w2 w3 w4))])
    (define-values (_w fx) (step caps w (list 'resize 80 24)))
    (for ([e (in-list fx)])
      (check-true (pure-boundary-data? e))))
  (delete-directory/files root))

(displayln "edit-tui-test/boundary-purity.rkt: ok")
