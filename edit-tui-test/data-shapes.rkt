#lang racket

(require rackunit
         racket/list
         racket/string
         "../edit-tui/app/bootstrap.rkt"
         "../edit-tui/app/plugins.rkt"
         "../edit-tui/api/state-codec.rkt"
         "../edit-tui/core/model/doc.rkt"
         "../edit-tui/core/model/world.rkt"
         "../edit-tui/core/model/query.rkt"
         "../edit-tui/core/model/resource.rkt"
         "../edit-tui/core/model/program.rkt"
         "../edit-tui/core/ops/step.rkt"
         "../edit-tui/core/ops/surface.rkt"
         "../edit-tui/core/ops/projection.rkt"
         "../edit-tui/render/bridge.rkt"
         (prefix-in cc: "../edit-tui/plugins/color-common.rkt")
         (only-in "../core/api/value.rkt" rect)
         (only-in "../core/text/base/track.rkt" track-chunks))

;;; ════════════════ 1. 默认插件装配下 world->sexpr 严格纯 S-expr ════════════════

(define (s-expr-only? x)
  (cond
    [(or (number? x) (string? x) (symbol? x) (boolean? x)
         (char? x) (bytes? x) (null? x) (void? x)) #t]
    [(pair? x) (and (s-expr-only? (car x)) (s-expr-only? (cdr x)))]
    [else #f]))

(let ()
  (define-values (p w0)
    (bootstrap #:initial-text "#lang racket\n(define (main x) x)\n"
               #:initial-name "main.rkt"
               #:initial-path "/tmp/data-shapes-main.rkt"
               #:plugins (default-plugins "/tmp")
               #:services (default-services)
               #:workspace-root "/tmp"
               #:async? #t
               #:screen (rect 0 0 80 24)))
  (define caps (make-caps p))
  (define-values (w1 fx1) (step caps w0 (list 'resize 80 24)))
  (define-values (w2 _fx2) (surface-insert! caps w1 editor-vid "x"))
  (define-values (w3 _fx3) (step caps w2 (list (quote resize) 80 24)))
  (for ([w (in-list (list w1 w2 w3))])
    (define sx (world->sexpr w))
    (check-true (s-expr-only? sx))
    (define w* (sexpr->world sx))
    (check-equal? (world->sexpr w*) sx))
  ;; 插件状态采用命名记录（completion / filetree / workspace / colors）。
  (check-true (record? (world-plugin-state w1 'completion) 'completion-state))
  (check-true (record? (world-plugin-state w1 'filetree) 'filetree-state))
  (check-true (record? (world-plugin-state w1 'workspace) 'workspace-state))
  (check-true (record? (world-plugin-state w1 'racket-color) 'color-requests))
  (check-true (record? (world-plugin-state w1 'c-color) 'color-requests))
  (check-true (record? (world-plugin-state w1 'bracket-color) 'color-requests)))


;;; 同步模式（#:async? #f）会填充 derived.face-cache；codec 仍必须纯。
(let ()
  (define-values (p w0)
    (bootstrap #:initial-text "#lang racket\n(define (main x) x)\n"
               #:initial-name "sync.rkt"
               #:initial-path "/tmp/data-shapes-sync.rkt"
               #:plugins (default-plugins "/tmp")
               #:services (default-services)
               #:workspace-root "/tmp"
               #:async? #f
               #:screen (rect 0 0 80 24)))
  (define caps (make-caps p))
  (define-values (w1 _fx1) (step caps w0 (list 'resize 80 24)))
  (define-values (w2 _fx2) (surface-insert! caps w1 editor-vid "x"))
  (define-values (w3 _fx3) (step caps w2 (list 'resize 80 24)))
  (for ([w (in-list (list w1 w2 w3))])
    (define sx (world->sexpr w))
    (check-true (s-expr-only? sx))
    (check-equal? (world->sexpr (sexpr->world sx)) sx)))

;;; ════════════════ 2. doc revision 语义 ════════════════

(let ()
  (define-values (p w0)
    (bootstrap #:initial-text "ab\ncd"
               #:initial-name "rev.txt"
               #:initial-path "/tmp/data-shapes-rev.txt"
               #:screen (rect 0 0 40 10)))
  (define caps (make-caps p))
  (define d0 (q-doc w0 editor-doc-id))
  (define rev0 (doc-version d0))
  (define trev0 (doc-content-version d0))
  (define frev0 (doc-face-version d0))
  ;; 文本编辑：rev + text-rev 前进，face-rev 不变（旧 faces 是 #f，仍为 #f）。
  (define-values (w1 _fx1) (surface-set-point! caps w0 editor-vid 0 1))
  (define-values (w2 _fx2) (surface-insert! caps w1 editor-vid "X"))
  (define d2 (q-doc w2 editor-doc-id))
  (check-true (> (doc-version d2) rev0))
  (check-equal? (doc-content-version d2) (doc-version d2))
  (check-equal? (doc-face-version d2) frev0)
  ;; face 写入：修改 face-rev 与 rev，不改 text-rev。
  (define old-text-rev (doc-content-version d2))
  (define-values (w3 accepted?)
    (world-set-view-face-track! w2 editor-vid (list (list 'face-x) (list 'face-y))))
  (check-true accepted?)
  (define d3 (q-doc w3 editor-doc-id))
  (check-equal? (doc-content-version d3) old-text-rev)
  (check-true (> (doc-face-version d3) (doc-face-version d2)))
  (check-true (> (doc-version d3) (doc-version d2)))
  ;; resource dirty 看内容版本：纯 face 更新不应把文件标脏。
  (define-values (_p2 wf0)
    (bootstrap #:initial-text "ab\ncd"
               #:initial-name "rev.txt"
               #:initial-path "/tmp/data-shapes-rev.txt"
               #:screen (rect 0 0 40 10)))
  (define-values (wf1 _accf)
    (world-set-view-face-track! wf0 editor-vid (list (list 'face-x) (list 'face-y))))
  (define rf (q-resource-for-doc wf1 editor-doc-id))
  (check-false (resource-dirty? rf (q-doc-content-version wf1 editor-doc-id))))

;;; ════════════════ 3. 文本 track 结构共享 ════════════════

(let ()
  (define lines (for/list ([i (in-range 1200)]) (format "line-~a" i)))
  (define-values (p w0)
    (bootstrap #:initial-text (string-join lines "\n")
               #:initial-name "big.txt"
               #:initial-path "/tmp/data-shapes-big.txt"
               #:screen (rect 0 0 80 24)))
  (define caps (make-caps p))
  (define old-track (doc-text-track (q-doc w0 editor-doc-id)))
  (define-values (w1 _u1) (surface-set-point! caps w0 editor-vid 0 0))
  (define-values (w2 _fx2) (surface-insert! caps w1 editor-vid "PREFIX-"))
  (define new-track (doc-text-track (q-doc w2 editor-doc-id)))
  (define shared?
    (for/or ([c (in-vector (track-chunks old-track))])
      (for/or ([c* (in-vector (track-chunks new-track))])
        (eq? c c*))))
  (check-true shared?))

;;; ════════════════ 4. world slice / revs 幂等更新 ════════════════

(let ()
  (define-values (p w0)
    (bootstrap #:initial-text "hello" #:initial-name "w.txt"
               #:initial-path "/tmp/data-shapes-w.txt"
               #:screen (rect 0 0 40 10)))
  (check-true (eq? (world-with-store w0 (world-store w0)) w0))
  (check-true (eq? (world-with-resources w0 (world-resources w0)) w0))
  (check-true (eq? (world-with-frame w0 (world-frame w0)) w0))
  (check-true (eq? (world-with-session w0 (world-session w0)) w0))
  (check-true (eq? (world-with-derived w0 (world-derived w0)) w0))
  (define r0 (world-slice-revs w0))
  ;; store 变化只 bump store rev。
  (define-values (w1 _u1) (surface-insert! (make-caps p) w0 editor-vid "x"))
  (define r1 (world-slice-revs w1))
  (check-true (> (slice-revs-store r1) (slice-revs-store r0)))
  (check-equal? (slice-revs-frame r1) (slice-revs-frame r0))
  (check-equal? (slice-revs-session r1) (slice-revs-session r0))
  (check-equal? (slice-revs-derived r1) (slice-revs-derived r0)))

;;; ════════════════ 5. history snapshot 共享 track ════════════════

(let ()
  (define-values (p w0)
    (bootstrap #:initial-text "one\ntwo\nthree" #:initial-name "h.txt"
               #:initial-path "/tmp/data-shapes-h.txt"
               #:screen (rect 0 0 40 10)))
  (define caps (make-caps p))
  (define-values (w1 _u1) (surface-set-point! caps w0 editor-vid 1 0))
  (define-values (w2 _fx2) (surface-insert! caps w1 editor-vid "X"))
  (define-values (w3 _u3) (surface-undo! caps w2 editor-vid))
  (check-equal? (q-doc-text w3 editor-doc-id) "one\ntwo\nthree")
  (define-values (w4 _u4) (surface-redo! caps w3 editor-vid))
  (check-equal? (q-doc-text w4 editor-doc-id) "one\nXtwo\nthree"))

(displayln "edit-tui-test/data-shapes.rkt: ok")
