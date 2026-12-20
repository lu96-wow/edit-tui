#lang racket

(require rackunit
         racket/file
         racket/string
         "../edit-tui/app/bootstrap.rkt"
         "../edit-tui/core/model/world.rkt"
         "../edit-tui/core/model/query.rkt"
         "../edit-tui/core/model/doc.rkt"
         "../edit-tui/core/model/view.rkt"
         "../edit-tui/core/model/resource.rkt"
         "../edit-tui/core/model/program.rkt"
         "../edit-tui/core/ops/step.rkt"
         "../edit-tui/api/layout.rkt"
         "../edit-tui/core/layout/api.rkt"
         "../edit-tui/core/model/frame.rkt"
         "../edit-tui/core/ops/surface.rkt"
         "../edit-tui/core/ops/session.rkt"
         "../edit-tui/persist/snapshot.rkt"
         "../edit-tui/core/api.rkt")

(define root (make-temporary-directory))
(define file (path->string (build-path root "a.txt")))

(define-values (program w0)
  (bootstrap #:initial-text "abc"
             #:initial-name "a.txt"
             #:initial-path file
             #:workspace-root root
             #:initial-resource? #t
             #:screen (rect 0 0 80 24)))
(define caps (make-caps program))
(define-values (w1 _u1) (step caps w0 (list 'key (key 'x))))
(define-values (w2 _u2) (step caps w1 (list 'resize 60 20)))
(define-values (w3 _u3) (surface-set-point! caps w2 editor-vid 0 2))
;; 打开输入栏 / 半截键序列：这些瞬时状态不应被恢复。
(define-values (w4 _u4) (find-open-prompt w3 caps))
(check-equal? (q-modal w4) 'input)
(check-true (doc-can-undo? (q-doc w4 editor-doc-id)))

(define snap (snapshot-world w4))
(check-equal? (cadr snap) snapshot-schema)
(check-equal? (car (caddr snap)) 'durable)

;; resource 路径在 workspace 内时编码为相对路径。
(define durable (cddr (caddr snap)))
(define res-sec (let ([p (assq 'resources durable)]) (and p (cdr p))))
(check-equal? (length res-sec) 1)
(define path-sec (let ([p (assq 'path (cdr (car res-sec)))]) (and p (cdr p))))
(check-equal? (car path-sec) 'workspace)
(check-equal? (cdr path-sec) "a.txt")

;; 新 base world 恢复：保留 base 的投影/系统文档，恢复 user doc / resource /
;; layout / view 状态；不恢复 undo 历史与 modal。
(define-values (program2 base)
  (bootstrap #:initial-text "base"
             #:initial-name "b.txt"
             #:initial-path (path->string (build-path root "b.txt"))
             #:workspace-root root
             #:initial-resource? #t
             #:screen (rect 0 0 100 30)))
(define-values (restored ok?) (restore-world base snap))
(check-true ok?)
(check-equal? (q-doc-text restored editor-doc-id) "xabc")
(check-false (doc-can-undo? (q-doc restored editor-doc-id)))
(check-false (q-modal restored))
(check-equal? (q-view-point restored editor-vid) (point 0 2))
(check-equal? (rect-w (q-screen restored)) 100)
;; base 的 UI/系统文档仍在。
(check-true (and (q-doc restored (q-display-doc-id-for restored 'core 'status)) #t))
(check-true (and (q-doc restored (q-display-doc-id-for restored 'core 'help)) #t))
;; resource 恢复：path 按当前 root 解析，dirty 标记保留。
(define r (q-resource-for-doc restored editor-doc-id))
(check-true (and r #t))
(check-equal? (resource-path r) (resource-normalize-path file))
(check-true (resource-dirty? r (q-doc-version restored editor-doc-id)))
;; 恢复后的 world 仍可 S-expr roundtrip。
(define w5 (sexpr->world (world->sexpr restored)))
(check-true (equal? (world->sexpr restored) (world->sexpr w5)))

;; 损坏数据 / 未知 schema 不修改 base world。
(define-values (wbad okbad?) (restore-world base '(edit-tui-session 0 (world))))
(check-false okbad?)
(check-true (eq? wbad base))
(define-values (wbad2 okbad2?) (restore-world base '(bogus)))
(check-false okbad2?)
(check-true (eq? wbad2 base))
(define-values (wbad3 okbad3?)
  (restore-world base (list 'edit-tui-session snapshot-schema '(durable (documents (1))))))
(check-true okbad3?) ; 损坏记录跳过，不崩溃

;; 旧 schema 不再兼容：直接拒绝。
(define-values (wlegacy oklegacy?)
  (restore-world base (list 'edit-tui-session 1 (world->sexpr w2))))
(check-false oklegacy?)
(check-true (eq? wlegacy base))

;; 空 editor pane 在恢复时被裁剪；focus 落到可见/可聚焦 pane。
(let ()
  (define-values (p2 wb0)
    (bootstrap #:initial-text "abc" #:initial-name "a.txt"
               #:initial-path file #:workspace-root root
               #:initial-resource? #t #:screen (rect 0 0 80 24)))
  (define c2 (make-caps p2))
  (define-values (wb1 _f1) (step c2 wb0 (list 'resize 80 24)))
  (define-values (wb2 _f2) (world-split! c2 wb1 'right))
  (check-equal? (length (q-visible-editor-panes wb2)) 2)
  (define-values (wb3 ok3?) (restore-world base (snapshot-world wb2)))
  (check-true ok3?)
  (check-equal? (length (q-visible-editor-panes wb3)) 1)
  (check-equal? (q-focus-pane-kind wb3) 'editor)
  (check-equal? (q-focus-view-id wb3) editor-vid))

;; 保存的 focus 指向不可见 pane 时恢复 fallback 到 editor。
(let ()
  (define-values (p3 wf0)
    (bootstrap #:initial-text "abc" #:initial-name "a.txt"
               #:initial-path file #:workspace-root root
               #:initial-resource? #t #:screen (rect 0 0 80 24)))
  (define c3 (make-caps p3))
  (define-values (wf1 _f1) (step c3 wf0 (list 'resize 80 24)))
  ;; errors pane 默认 hidden；把保存 layout focus 指到它。
  (define fr (world-frame wf1))
  (define l-hidden (layout-set-focus (q-layout wf1) 'errors))
  (define wf2 (world-with-frame wf1 (frame-set-layout fr l-hidden)))
  (define-values (wf3 ok3?) (restore-world base (snapshot-world wf2)))
  (check-true ok3?)
  (check-eq? (q-focus-pane-kind wf3) 'editor)
  (check-equal? (q-focus-view-id wf3) editor-vid))

(delete-directory/files root)
