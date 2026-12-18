#lang racket

(require rackunit
         "../edit-tui/app/bootstrap.rkt"
         "../edit-tui/api/display.rkt"
         "../edit-tui/api/query.rkt"
         "../edit-tui/core/model/world.rkt"
         "../edit-tui/core/api.rkt")

(define-values (_program w0)
  (bootstrap #:initial-text "hello"
             #:initial-name "a.txt"
             #:initial-path "/tmp/display-resources.txt"
             #:screen (rect 0 0 60 20)))

;; 默认显示资源由装配层以 owner + key 创建，core 不解析具体名字。
(define status (q-display-find w0 'core 'status))
(define docs (q-display-find w0 'docs 'main))
(define completion (q-display-find w0 'completion 'main))
(check-true (and status docs completion #t))
(check-equal? (display-resource-role status) 'projection)
(check-equal? (display-resource-doc-id docs) (q-display-doc-id-for w0 'docs 'main))
(check-equal? (display-resource-view-id completion) (q-display-view-id-for w0 'completion 'main))

;; ensure 幂等：同 owner/key 返回同一 display-id，不重复建 doc/view。
(define docs-id (display-resource-id docs))
(define dids-before (q-doc-ids w0))
(define-values (w1 docs-id2)
  (display-ensure! w0 'docs 'main #:name "*docs*"))
(check-equal? docs-id2 docs-id)
(check-equal? (q-doc-ids w1) dids-before)
(check-true (eq? w0 w1))

;; open 创建新的显示资源；内容按 display 写入；close 级联清理 doc/view。
(define-values (w2 new-id)
  (display-open! w0 'my-plugin 'main #:name "*my-panel*" #:text ""))
(define new-doc (q-display-doc-id w2 new-id))
(define new-view (q-display-view-id w2 new-id))
(check-true (and (q-doc w2 new-doc) (q-view w2 new-view) #t))
(check-equal? (q-doc-role w2 new-doc) 'projection)

(define-values (w3 ok-write?)
  (display-write! w2 new-id '("alpha" "beta") (list 'p1 'p2)))
(check-true ok-write?)
(check-equal? (q-doc-lines w3 new-doc) '("alpha" "beta"))
(check-equal? (q-view-face-at w3 new-view 0 0) 'p1)

(define-values (w4 ok-cursor?)
  (display-set-cursor! w3 new-id 1 #:column 2))
(check-true ok-cursor?)
(check-equal? (q-view-point w4 new-view) (point 1 2))

(define w5 (display-close! w4 new-id))
(check-false (q-display-find w5 'my-plugin 'main))
(check-false (q-doc w5 new-doc))
(check-false (q-view w5 new-view))

;; world codec 必须保留 displays slice。
(define sexpr (world->sexpr w4))
(define w-round (sexpr->world sexpr))
(check-equal? (world->sexpr w-round) sexpr)
(check-equal? (display-resource-id (q-display-find w-round 'my-plugin 'main)) new-id)
(check-equal? (q-doc-lines w-round new-doc) '("alpha" "beta"))

;; system 显示资源默认只读；display-write! 拒绝写入。
(define help (q-display-find w4 'core 'help))
(check-equal? (display-resource-role help) 'system)
(define-values (_wh ok-help-write?)
  (display-write! w4 (display-resource-id help) '("changed") '(#f)))
(check-false ok-help-write?)

(displayln "edit-tui-test/display-resources.rkt: ok")
