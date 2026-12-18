#lang racket

;;; plugin-migration.rkt —— 自定义插件不依赖默认装配 / 固定 view id，自己 ensure 显示资源

(require rackunit
         "../edit-tui/app/bootstrap.rkt"
         "../edit-tui/api/value.rkt"
         "../edit-tui/api/plugin.rkt"
         "../edit-tui/api/query.rkt"
         "../edit-tui/api/display.rkt"
         "../edit-tui/api/layout.rkt"
         "../edit-tui/core/ops/step.rkt"
         "../edit-tui/core/model/program.rkt"
         "../edit-tui/core/model/world.rkt")

(define (custom-sync caps world ps)
  (define-values (w1 disp)
    (display-ensure! world 'my-plugin 'panel #:name "*my-panel*"))
  (define-values (w2 _ok-write?)
    (display-write! w1 disp
                    '("plugin line 1" "plugin line 2")
                    (list 'my-face 'my-face)))
  (define-values (w3 _ok-cursor?)
    (display-set-cursor! w2 disp 1 #:column 3))
  (define vid (q-display-view-id-for w3 'my-plugin 'panel))
  (define anchor (q-focus-view-id w3))
  (cond
    [(or (not vid) (not anchor)) (values w3 ps '())]
    [(q-view-location w3 vid) (values w3 ps '())]
    [else
     (define-values (w4 ok?)
       (world-attach-view-as-tab! w3 anchor vid))
     (values w4 ps '())]))

(define custom-plugin
  (make-plugin
   #:id 'my-plugin
   #:state '()
   #:display-scopes (list (list 'panel 'my-plugin))
   #:sync custom-sync))

(define-values (program w0)
  (bootstrap #:initial-text "editor"
             #:initial-name "a.txt"
             #:plugins (list custom-plugin)
             #:screen (rect 0 0 60 20)))
(define caps (make-caps program))
(define-values (w1 _fx1) (step caps w0 (list 'resize 60 20)))

(define disp (q-display-find w1 'my-plugin 'panel))
(check-true (and disp #t))
(check-equal? (display-resource-name disp) "*my-panel*")
(check-equal? (display-resource-role disp) 'projection)

(define did (q-display-doc-id-for w1 'my-plugin 'panel))
(define vid (q-display-view-id-for w1 'my-plugin 'panel))
(check-true (and did vid #t))
(check-equal? (q-doc-lines w1 did) '("plugin line 1" "plugin line 2"))
(check-equal? (q-view-point w1 vid) (point 1 3))
(check-true (and (q-view-location w1 vid) #t))
(check-equal? (hash-ref (q-view-scopes w1) vid #f) 'my-plugin)

;; 不使用默认面板身份：新显示资源独立分配。
(check-not-equal? did (q-display-doc-id-for w1 'core 'status))
(check-not-equal? vid (q-display-view-id-for w1 'core 'status))

(displayln "edit-tui-test/plugin-migration.rkt: ok")
