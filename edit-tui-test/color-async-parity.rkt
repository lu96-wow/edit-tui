#lang racket

(require rackunit
         racket/string
         racket/async-channel
         "../edit-tui/app/bootstrap.rkt"
         "../edit-tui/core/model/world.rkt"
         "../edit-tui/core/model/query.rkt"
         "../edit-tui/core/model/program.rkt"
         "../edit-tui/core/ops/step.rkt"
         "../edit-tui/core/ops/surface.rkt"
         "../edit-tui/host/runtime.rkt"
         "../edit-tui/host/effects.rkt"
         "../edit-tui/plugins/racket-color.rkt"
         "../edit-tui/plugins/c-color.rkt"
         "../edit-tui/plugins/bracket-color.rkt"
         (prefix-in cc: "../edit-tui/plugins/color-common.rkt")
         "../edit-tui/lang/racket/color/color.rkt"
         "../edit-tui/lang/c/color/color.rkt"
         "../edit-tui/lang/shared/bracket.rkt"
         "../edit-tui/api/workspace.rkt"
         "../edit-tui/core/api.rkt"
         "../edit-tui/core/face/api.rkt")

(define (next-event ch [timeout 5])
  (define deadline (+ (current-inexact-milliseconds) (* 1000 timeout)))
  (let loop ()
    (define v (async-channel-try-get ch))
    (cond
      [v v]
      [(>= (current-inexact-milliseconds) deadline) #f]
      [else (sleep 0.005) (loop)])))

(define (face-fg-at w vid line col)
  (define f (q-view-face-at w vid line col))
  (and (face? f) (face-fg f)))

(define (find-face-effect fx)
  (for/first ([e (in-list fx)]
              #:when (and (pair? e)
                          (eq? (car e) 'effect)
                          (eq? (cadr e) 'face/compute)))
    e))

;;; ════════════════ 1. Racket 同步增量：dirty-line 复用 cache ════════════════

(let ()
  (define text
    (string-append "#lang racket\n"
                   "(define x 1)\n"
                   "(define y 2)\n"
                   "(define z 3)\n"))
  (define-values (p w0)
    (bootstrap #:initial-text text
               #:initial-name "inc.rkt"
               #:initial-path "/tmp/color-inc.rkt"
               #:plugins (list racket-color-plugin)
               #:screen (rect 0 0 80 24)))
  (define caps (make-caps p))
  (define-values (w1 _fx1) (step caps w0 (list 'resize 80 24)))
  (define cache1 (world-face-cache-ref w1 'racket-color-cache))
  (check-true (and (hash? cache1) (hash-has-key? cache1 editor-doc-id)))
  (define e1 (hash-ref cache1 editor-doc-id))
  (check-equal? (color-entry-version e1) (q-doc-version w1 editor-doc-id))
  (define row1 (vector-ref (color-state-syntax-roles (color-entry-cs e1)) 1))
  (define row3 (vector-ref (color-state-syntax-roles (color-entry-cs e1)) 3))
  (check-true (and (vector? row1) (vector? row3)))

  ;; 在 line1 前插入空格：增量重扫只影响 line1（及收敛所需行）。
  (define-values (w2 _u1) (surface-set-point! caps w1 editor-doc-id 1 0))
  (define-values (w3 _fx3) (surface-insert! caps w2 editor-doc-id " "))
  (define cache3 (world-face-cache-ref w3 'racket-color-cache))
  (define e3 (hash-ref cache3 editor-doc-id))
  (define cs3 (color-entry-cs e3))
  (define row1* (vector-ref (color-state-syntax-roles cs3) 1))
  (define row3* (vector-ref (color-state-syntax-roles cs3) 3))
  ;; 未脏的 line3 复用同一 role 向量；line1 重算。
  (check-eq? row3 row3*)
  (check-not-eq? row1 row1*)
  ;; 插件状态记录写回后的 doc version，sync 不会重复全量重算。
  (define ps3 (world-plugin-state w3 'racket-color))
  (check-equal? (car (cc:color-state-ref ps3 editor-doc-id))
                (q-doc-version w3 editor-doc-id))
  (check-equal? (color-entry-version e3) (q-doc-version w3 editor-doc-id))
  (check-equal? (face-fg-at w3 editor-doc-id 1 2) 'syntax-keyword-def)
  (check-equal? (face-fg-at w3 editor-doc-id 3 2) 'syntax-keyword-def))

;;; ════════════════ 2. C 同步增量：语法 + bracket 脏行合并 ════════════════

(let ()
  (define text
    (string-append "#include <stdio.h>\n"
                   "int main() {\n"
                   "  return 0;\n"
                   "}\n"))
  (define-values (p w0)
    (bootstrap #:initial-text text
               #:initial-name "inc.c"
               #:initial-path "/tmp/color-inc.c"
               #:plugins (list c-color-plugin)
               #:screen (rect 0 0 80 24)))
  (define caps (make-caps p))
  (define-values (w1 _fx1) (step caps w0 (list 'resize 80 24)))
  (define cache1 (world-face-cache-ref w1 'c-color-cache))
  (define e1 (hash-ref cache1 editor-doc-id))
  (define row3 (vector-ref (c-color-state-syntax-roles (c-entry-cs e1)) 3))
  (define b3 (vector-ref (generic-bracket-state-bracket-roles (c-entry-bstate e1)) 3))
  (define-values (w2 _u2) (surface-set-point! caps w1 editor-doc-id 2 0))
  (define-values (w3 _fx3) (surface-insert! caps w2 editor-doc-id "x"))
  (define e3 (hash-ref (world-face-cache-ref w3 'c-color-cache) editor-doc-id))
  (check-eq? (vector-ref (c-color-state-syntax-roles (c-entry-cs e3)) 3) row3)
  (check-eq? (vector-ref (generic-bracket-state-bracket-roles (c-entry-bstate e3)) 3) b3)
  (check-equal? (face-fg-at w3 editor-doc-id 1 0) 'syntax-type)
  (check-equal? (face-fg-at w3 editor-doc-id 0 2) 'syntax-preprocessor))

;;; ════════════════ 3. 通用 text bracket 同步增量 ════════════════

(let ()
  (define-values (p w0)
    (bootstrap #:initial-text "(a\nb\nc)\n"
               #:initial-name "inc.txt"
               #:initial-path "/tmp/color-inc.txt"
               #:plugins (list bracket-color-plugin)
               #:screen (rect 0 0 60 20)))
  (define caps (make-caps p))
  (define-values (w1 _fx1) (step caps w0 (list 'resize 60 20)))
  (define e1 (hash-ref (world-face-cache-ref w1 'bracket-color-cache) editor-doc-id))
  (define row1 (vector-ref (generic-bracket-state-bracket-roles
                            (text-bracket-entry-bstate e1)) 1))
  (define-values (w2 _u2) (surface-set-point! caps w1 editor-doc-id 0 1))
  (define-values (w3 _fx3) (surface-insert! caps w2 editor-doc-id "z"))
  (define e3 (hash-ref (world-face-cache-ref w3 'bracket-color-cache) editor-doc-id))
  (check-eq? (vector-ref (generic-bracket-state-bracket-roles
                          (text-bracket-entry-bstate e3)) 1)
             row1)
  (check-equal? (face-fg-at w3 editor-doc-id 0 0) 'bracket-depth-0-bracket))

;;; ════════════════ 4. 异步 face worker：整轨 swap / CAS / coalesce ════════════════

(let ()
  (define text "#lang racket\n(define foo foo) ; note\n")
  (define-values (p w0)
    (bootstrap #:initial-text text
               #:initial-name "async.rkt"
               #:initial-path "/tmp/color-async.rkt"
               #:plugins (list racket-color-plugin)
               #:async? #t
               #:screen (rect 0 0 60 20)))
  (define caps (make-caps p))
  (define rt (start-runtime p #:job-workers 1 #:io-workers 1))
  (define ch (runtime-event-channel rt))

  (define-values (w1 fx1) (step caps w0 (list 'resize 60 20)))
  (define fe (find-face-effect fx1))
  (check-true (and fe #t))
  (dispatch-effects! rt (list fe))
  (define ev1 (next-event ch))
  (check-true (and (pair? ev1) (eq? (car ev1) 'face-result)))
  (check-equal? (cadr ev1) editor-doc-id)
  (check-equal? (list-ref ev1 4) 'full)
  (define-values (w2 _fx2) (step caps w1 ev1))
  (check-true (face? (q-view-face-at w2 editor-doc-id 1 2)))
  (check-equal? (face-fg-at w2 editor-doc-id 1 2) 'syntax-keyword-def)
  ;; face-result 写入后 doc version 变化，但插件请求状态已被 handle-face 更新；
  ;; 再 sync 不应重复提交。
  (define-values (_w3 fx3) (step caps w2 (list 'resize 60 20)))
  (check-false (find-face-effect fx3))

  ;; 光标变化：worker 重算 suppress；第一个 foo 的 word-color 消失。
  (define-values (w4 _u4) (surface-set-point! caps w2 editor-doc-id 1 8))
  (define-values (w5 fx5) (step caps w4 (list 'resize 60 20)))
  (define fe2 (find-face-effect fx5))
  (check-true (and fe2 #t))
  (dispatch-effects! rt (list fe2))
  (define ev2 (next-event ch))
  (check-equal? (list-ref ev2 4) 'delta)
  (define-values (w6 _fx6) (step caps w5 ev2))
  (check-false (face-fg-at w6 editor-doc-id 1 8))
  (define f-other (q-view-face-at w6 editor-doc-id 1 12))
  (check-true (and (face? f-other) (symbol? (face-fg f-other)) #t))

  ;; 过期 face-result：version 不匹配时整轨丢弃。
  (define old-version (q-doc-version w6 editor-doc-id))
  (define bogus (list (list 'bogus)))
  (define-values (w7 _fx7)
    (step caps w6 (list 'face-result editor-doc-id (sub1 old-version)
                        #f 'full bogus)))
  (check-equal? (q-doc-version w7 editor-doc-id) old-version)
  (check-equal? (face-fg-at w7 editor-doc-id 1 2) 'syntax-keyword-def)

  (stop-runtime rt))

;;; ════════════════ 5. 同步 headless face/compute 协议（C） ════════════════

(let ()
  (define-values (p w0)
    (bootstrap #:initial-text "#include <stdio.h>\nint main(void) { return 0; }\n"
               #:initial-name "async.c"
               #:initial-path "/tmp/color-async.c"
               #:plugins (list c-color-plugin)
               #:async? #t
               #:screen (rect 0 0 60 20)))
  (define caps (make-caps p))
  (define registry (program-service-registry p))
  (define-values (w1 fx1) (step caps w0 (list 'resize 60 20)))
  (define fe (find-face-effect fx1))
  (check-true (and fe #t))
  (define events (run-effects (list fe) registry))
  (check-equal? (length events) 1)
  (check-eq? (caar events) 'face-result)
  (define-values (w2 _fx2) (step caps w1 (car events)))
  (check-equal? (face-fg-at w2 editor-doc-id 1 0) 'syntax-type)
  (check-equal? (face-fg-at w2 editor-doc-id 0 2) 'syntax-preprocessor)
  (define-values (_w3 fx3) (step caps w2 (list 'resize 60 20)))
  (check-false (find-face-effect fx3)))

(displayln "edit-tui-test/color-async-parity.rkt: ok")
