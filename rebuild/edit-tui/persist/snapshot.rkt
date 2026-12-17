#lang racket

;;; rebuild/edit-tui/persist/snapshot.rkt —— 纯会话快照 / 恢复

(require "../model/world.rkt")

(provide snapshot-world
         restore-world
         snapshot-schema)

(define snapshot-schema 1)

;; world 本身就是 S-expr；快照带 schema 与可恢复子集。
;; 当前保存完整 world（插件状态也必须是纯 S-expr），恢复时结构校验失败返回原 world。
(define (snapshot-world w)
  (list 'edit-tui-session snapshot-schema (world->sexpr w)))

(define (restore-world w data)
  (cond
    [(not (and (list? data) (>= (length data) 3)
               (eq? (car data) 'edit-tui-session)))
     (values w #f)]
    [(not (equal? (cadr data) snapshot-schema))
     (values w #f)]
    [else
     (with-handlers ([exn:fail? (lambda (_) (values w #f))])
       (define w* (sexpr->world (caddr data)))
       (values w* #t))]))
