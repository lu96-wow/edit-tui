#lang racket

(require rackunit
         racket/string
         "../edit-tui/app/bootstrap.rkt"
         "../edit-tui/core/model/world.rkt"
         "../edit-tui/core/model/query.rkt"
         "../edit-tui/core/model/program.rkt"
         "../edit-tui/core/model/overlay.rkt"
         "../edit-tui/core/ops/step.rkt"
         "../edit-tui/core/ops/projection.rkt"
         "../edit-tui/core/ops/surface.rkt"
         "../edit-tui/render/bridge.rkt"
         "../edit-tui/render/paint.rkt"
         "../edit-tui/core/api.rkt"
         (only-in "../core/api/render.rkt" screen-height screen->string))

(define-values (program w0)
  (bootstrap #:initial-text "hello\nworld"
             #:initial-name "a.txt"
             #:screen (rect 0 0 40 12)))
(define caps (make-caps program))
(define-values (w1 _unused1) (step caps w0 (list 'key (key 'x))))

;; 冷启动：全量。
(define-values (rs1 _r1 _s1 scr1 cold1)
  (world->render-frame w1 empty-render-state))
(check-true cold1)
(check-equal? (screen-height scr1) 12)

;; 无变化：空 patch。
(define-values (rs2 r2 s2 scr2 cold2)
  (world->render-frame w1 rs1))
(check-false cold2)
(check-true (null? r2))
(check-true (null? s2))

;; 一次编辑只产生局部 patch（明显少于整屏格数）。
(define-values (w2 _unused2) (step caps w1 (list 'key (key 'y))))
(define-values (rs3 r3 s3 scr3 cold3)
  (world->render-frame w2 rs2))
(check-false cold3)
(check-true (and (pair? r3) (< (length r3) 20)))
(check-true (and (pair? s3) (< (length s3) 10)))

;; 缓存后的 screen 与从零物化完全一致。
(define-values (_rs4 _r4 _s4 scr4 _cold4)
  (world->render-frame w2 empty-render-state))
(check-equal? (screen->string scr3) (screen->string scr4))

;; overlay 通过额外 panel 叠到屏幕上。
(define overlay-vid (q-display-view-id-for w0 'completion 'main))
(define-values (w3 _unused3) (world-set-view-content! w2 overlay-vid '("HELLO") '(completion-item)))
(define ov (make-editor-overlay overlay-vid (rect 1 1 5 1)
                                #:borders '() #:deep 100 #:weight 100))
(define-values (_rs5 _r5 _s5 scr5 _cold5)
  (world->render-frame w3 empty-render-state (list ov)))
(define row1 (list-ref (string-split (screen->string scr5) "\n" #:trim? #f) 1))
(check-true (string-contains? row1 "HELLO"))

;; paint ops：冷启动带 clear；无变化时只有 cursor op；resize 触发 cold + clear。
(define ops1 (frame->paint-ops _r1 _s1 scr1 #:clear? cold1))
(check-equal? (car ops1) '(clear))
(define ops2 (frame->paint-ops r2 s2 scr2 #:clear? cold2))
(check-false (equal? (car ops2) '(clear)))
(define-values (w4 _unused4) (step caps w2 (list 'resize 50 10)))
(define-values (_rs6 _r6 _s6 scr6 cold6)
  (world->render-frame w4 rs3))
(check-true cold6)
(define ops3 (frame->paint-ops _r6 _s6 scr6 #:clear? cold6))
(check-equal? (car ops3) '(clear))

;; 空文档带 face 轨时在末尾插入换行：core buffer 的行数必须同步增长，
;; 后续 face 行同步不能拿新行号去访问旧的 1 行 buffer。
(define-values (p-empty w-empty)
  (bootstrap #:initial-text ""
             #:initial-name "empty.c"
             #:initial-path "/tmp/empty.c"
             #:screen (rect 0 0 40 12)))
(define caps-empty (make-caps p-empty))
(define-values (w-empty-face _face-ok)
  (world-set-view-face-track! w-empty editor-vid (list (vector))
                              #:base-version (q-doc-version w-empty editor-doc-id)))
(define-values (rs-empty _re _se _scre _ce)
  (world->render-frame w-empty-face empty-render-state))
(define-values (w-empty2 _fxe)
  (surface-insert! caps-empty w-empty-face editor-vid "\n"))
(check-equal? (length (q-doc-lines w-empty2 editor-doc-id)) 2)
;; 模拟颜色插件给新增的空行写 face：旧代码会用行号 1 访问仍只有 1 行的 core buffer。
(define-values (w-empty-face2 _face-ok2)
  (world-set-view-face-lines! w-empty2 editor-vid (list (cons 1 (vector)))
                              #:base-version (q-doc-version w-empty2 editor-doc-id)))
(define-values (_rs-empty2 _re2 _se2 _scre2 _ce2)
  (world->render-frame w-empty-face2 rs-empty))
