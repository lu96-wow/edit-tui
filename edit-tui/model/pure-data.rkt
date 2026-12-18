#lang racket

;;; edit-tui/model/pure-data.rkt —— 跨线程边界纯数据检查
;;;
;;; 允许通过 effect / event / job payload 边界的数据形状：
;;;   · 原子：number / string / symbol / boolean / char / bytes / '()
;;;   · pair / proper list（递归）
;;;   · prefab struct（例如 face；字段递归检查）
;;;   · track：不可变持久化行序列，作为只读版本快照跨线程共享引用
;;;
;;; 不允许：hash、vector、透明 struct、procedure、box、port、thread、channel、
;;; path 等运行时句柄。需要跨边界时先显式转成 alist / list / S-expr。

(require "../../core/text/base/track.rkt")

(provide pure-boundary-data?
         pure-effect-boundary?
         assert-pure-boundary!
         assert-effect-boundary!
         describe-boundary-data)

(define (pure-boundary-data? x)
  (cond
    [(or (number? x) (string? x) (symbol? x) (boolean? x)
         (char? x) (bytes? x) (null? x) (void? x))
     #t]
    ;; track 是不可变持久化行序列（读取快照）：跨线程共享引用即可，不复制数据。
    [(track? x) #t]
    [(hash? x) #f]
    [(vector? x) #f]
    [(struct? x)
     (cond
       [(prefab-struct-key x)
        (define v (struct->vector x))
        (for/and ([i (in-range 1 (vector-length v))])
          (pure-boundary-data? (vector-ref v i)))]
       [else #f])]
    [(pair? x)
     (and (pure-boundary-data? (car x))
          (pure-boundary-data? (cdr x)))]
    [else #f]))

(define (describe-boundary-data x)
  (cond
    [(hash? x) "hash"]
    [(vector? x) "vector"]
    [(struct? x)
     (if (prefab-struct-key x)
         (format "prefab-struct ~a (含非法字段)" (prefab-struct-key x))
         (format "struct ~a" (object-name x)))]
    [(path? x) "path"]
    [(procedure? x) "procedure"]
    [(box? x) "box"]
    [else (format "~a" (object-name x))]))

(define (assert-pure-boundary! who x)
  (unless (pure-boundary-data? x)
    (error who "跨线程边界数据必须是纯数据（发现 ~a）" (describe-boundary-data x)))
  x)

;; effect 的命令/写回部分必须是纯数据；job/submit 与 face/compute 的最后一个
;; read-snapshot 字段是只读不可变引用，允许直接共享给 worker。
(define (pure-effect-boundary? e)
  (define (len= n) (and (list? e) (= (length e) n)))
  (cond
    [(not (and (pair? e) (eq? (car e) 'effect))) #f]
    [(and (list? e) (>= (length e) 2) (eq? (cadr e) 'job/submit))
     (cond
       [(len= 6) (pure-boundary-data? e)]
       [(len= 7) (pure-boundary-data? (take e 6))]
       [else #f])]
    [(and (list? e) (>= (length e) 2) (eq? (cadr e) 'face/compute))
     (cond
       [(len= 7) (pure-boundary-data? e)]
       [(len= 8) (pure-boundary-data? (take e 7))]
       [else #f])]
    [else (pure-boundary-data? e)]))

(define (assert-effect-boundary! who e)
  (unless (pure-effect-boundary? e)
    (error who "effect 写回部分必须是纯数据（发现 ~a）" (describe-boundary-data e)))
  e)
