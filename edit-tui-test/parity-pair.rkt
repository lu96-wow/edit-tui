#lang racket

(require rackunit
         "../edit-tui/app/bootstrap.rkt"
         "../edit-tui/core/model/world.rkt"
         "../edit-tui/core/model/query.rkt"
         "../edit-tui/core/model/program.rkt"
         "../edit-tui/core/ops/surface.rkt"
         "../edit-tui/plugins/pair.rkt"
         "../edit-tui/core/api.rkt")

(define (fresh #:name name #:text [text ""] #:path [path #f] #:plugins [plugins (list pair-plugin)])
  (define-values (p w)
    (bootstrap #:initial-text text
               #:initial-name name
               #:initial-path path
               #:plugins plugins
               #:screen (rect 0 0 60 20)))
  (values (make-caps p) w editor-vid))

(define (text w) (q-doc-text w editor-doc-id))
(define (col w) (q-view-point-column w editor-vid))

;; C：五种开符号都自动配对，光标停在中间。
(for ([pair (in-list '((#\( . #\))
                       (#\[ . #\])
                       (#\{ . #\})
                       (#\" . #\")
                       (#\' . #\')))])
  (define-values (caps w vid) (fresh #:name "pair.c" #:path "/tmp/pair.c"))
  (define-values (w1 _u1) (surface-insert! caps w vid (string (car pair))))
  (check-equal? (text w1) (string (car pair) (cdr pair)))
  (check-equal? (col w1) 1))

;; 输入已有闭符号跳过；引号同样跳过。
(let ()
  (define-values (caps w vid) (fresh #:name "skip.c" #:path "/tmp/skip.c"))
  (define-values (w1 _u1) (surface-insert! caps w vid "("))
  (define-values (w2 _u2) (surface-insert! caps w1 vid ")"))
  (check-equal? (text w2) "()")
  (check-equal? (col w2) 2)
  (define-values (w3 _u3) (surface-insert! caps w vid "\""))
  (define-values (w4 _u4) (surface-insert! caps w3 vid "\""))
  (check-equal? (text w4) "\"\"")
  (check-equal? (col w4) 2))

;; #include <>：只在 include 上下文配对、跳过、成对删除。
(let ()
  (define-values (caps w vid) (fresh #:name "inc.c" #:path "/tmp/inc.c"))
  (define-values (w1 _u5) (surface-insert! caps w vid "#include "))
  (define-values (w2 _u6) (surface-insert! caps w1 vid "<"))
  (check-equal? (text w2) "#include <>")
  (check-equal? (col w2) (string-length "#include <"))
  (define-values (w3 _u7) (surface-insert! caps w2 vid ">"))
  (check-equal? (text w3) "#include <>")
  (check-equal? (col w3) (string-length "#include <>"))
  (define-values (w4 _u8) (surface-set-point! caps w3 vid 0 (string-length "#include <"))) 
  (define-values (w5 _u9) (surface-delete! caps w4 vid 'backspace))
  (check-equal? (text w5) "#include "))

(let ()
  (define-values (caps w vid) (fresh #:name "inc-d.c" #:path "/tmp/inc-d.c" #:text "#include <>"))
  (define-values (w1 _u10) (surface-set-point! caps w vid 0 (string-length "#include ")))
  (define-values (w2 _u11) (surface-delete! caps w1 vid 'delete))
  (check-equal? (text w2) "#include "))

;; 普通 C 表达式里 < > 不配对。
(let ()
  (define-values (caps w vid) (fresh #:name "lt.c" #:path "/tmp/lt.c"))
  (define-values (w1 _u12) (surface-insert! caps w vid "a "))
  (define-values (w2 _u13) (surface-insert! caps w1 vid "<"))
  (check-equal? (text w2) "a <"))

;; 右侧孤儿闭符号复用：")" 前输入 "(" -> "()"。
(let ()
  (define-values (caps w vid) (fresh #:name "orphan.c" #:path "/tmp/orphan.c" #:text ")"))
  (define-values (w1 _u14) (surface-insert! caps w vid "("))
  (check-equal? (text w1) "()")
  (check-equal? (col w1) 1))

;; 外层已有未闭合括号：右侧 ) 有主人，输入 ( 要补嵌套对。
(let ()
  (define-values (caps w vid) (fresh #:name "nest.c" #:path "/tmp/nest.c"))
  (define-values (w1 _u15) (surface-insert! caps w vid "("))
  (define-values (w2 _u16) (surface-insert! caps w1 vid "define "))
  (define-values (w3 _u17) (surface-insert! caps w2 vid "("))
  (check-equal? (text w3) "(define ())")
  (check-equal? (col w3) 9)
  (define-values (w4 _u18) (surface-insert! caps w3 vid ")"))
  (check-equal? (text w4) "(define ())")
  (check-equal? (col w4) 10)
  (define-values (w5 _u19) (surface-insert! caps w4 vid ")"))
  (check-equal? (text w5) "(define ())")
  (check-equal? (col w5) 11))

;; 空配对 Backspace / Delete 一次删一对。
(let ()
  (define-values (caps w vid) (fresh #:name "del.c" #:path "/tmp/del.c"))
  (define-values (w1 _u20) (surface-insert! caps w vid "("))
  (define-values (w2 _u21) (surface-delete! caps w1 vid 'backspace))
  (check-equal? (text w2) ""))

(let ()
  (define-values (caps w vid) (fresh #:name "del2.c" #:path "/tmp/del2.c"))
  (define-values (w1 _u22) (surface-insert! caps w vid "("))
  (define-values (w2 _u23) (surface-set-point! caps w1 vid 0 0))
  (define-values (w3 _u24) (surface-delete! caps w2 vid 'delete))
  (check-equal? (text w3) ""))

;; Racket 的 ' 不自动配对；通用 text mode 正常配对。
(let ()
  (define-values (caps w vid) (fresh #:name "q.rkt" #:path "/tmp/q.rkt"))
  (define-values (w1 _u25) (surface-insert! caps w vid "'"))
  (check-equal? (text w1) "'"))

(let ()
  (define-values (caps w vid) (fresh #:name "p.txt" #:path "/tmp/p.txt"))
  (define-values (w1 _u26) (surface-insert! caps w vid "("))
  (define-values (w2 _u27) (surface-insert! caps w1 vid "["))
  (check-equal? (text w2) "([])")
  (define-values (w3 _u28) (surface-delete! caps w2 vid 'backspace))
  (check-equal? (text w3) "()"))
