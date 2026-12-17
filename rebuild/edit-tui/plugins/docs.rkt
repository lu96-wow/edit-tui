#lang racket

;;; rebuild/edit-tui/plugins/docs.rkt —— docs 面板（纯本地预览 + action/command）
;;;
;;; 真实库文档查询属于 host/外部 service；这里演示插件 UI 投影、命令与 action owner。

(require (except-in racket/list range)
         racket/string
         "../api/value.rkt"
         "../api/plugin.rkt"
         "../api/query.rkt"
         "../api/doc.rkt"
         "../api/layout.rkt"
         "../api/session.rkt"
         (only-in "../lang/racket/parse/local-docs.rkt" local-def)
         (only-in "../lang/c/docs/docs.rkt" c-local-def)
         (only-in "../lang/c/data/lib.rkt" c-lib-entry-for
                  c-lib-entry-header c-lib-entry-signature c-lib-entry-summary))

(provide make-docs-plugin)

(define (docs-state vid pane-id) (list 'docs-state vid pane-id))
(define (docs-state? x) (and (list? x) (= (length x) 3) (eq? (car x) 'docs-state)))
(define (docs-vid ps) (cadr ps))
(define (docs-pane-id ps) (caddr ps))

(define (ident-char? c)
  (or (char-alphabetic? c) (char-numeric? c)
      (char=? c #\_) (char=? c #\-) (char=? c #\?) (char=? c #\!)))

(define (identifier-at text line col)
  (define lines (string-split text "\n" #:trim? #f))
  (define l (and (< line (length lines)) (list-ref lines line)))
  (cond
    [(not l) #f]
    [else
     (define n (string-length l))
     (define c (min col n))
     (define i
       (cond
         [(and (< c n) (ident-char? (string-ref l c))) c]
         [(and (> c 0) (ident-char? (string-ref l (sub1 c)))) (sub1 c)]
         [else #f]))
     (cond
       [(not i) #f]
       [else
        (define a (let loop ([i i]) (if (and (> i 0) (ident-char? (string-ref l (sub1 i)))) (loop (sub1 i)) i)))
        (define b (let loop ([i (add1 i)]) (if (and (< i n) (ident-char? (string-ref l i))) (loop (add1 i)) i)))
        (substring l a b)])]))

(define (local-def-lines world did name)
  (define doc (and did (q-doc world did)))
  (cond
    [(or (not doc) (not name) (string=? name "")) (list "(no definition)")]
    [else
     (define text (doc-text doc))
     (define mode (or (q-doc-mode world did) 'text))
     (case mode
       [(c)
        (define local (c-local-def text name))
        (define e (c-lib-entry-for name))
        (append
         (list name)
         (if local
             (cons "── 本地定义 ──" (string-split local "\n" #:trim? #f))
             '())
         (if e
             (append
              (list "── 声明 ──")
              (if (c-lib-entry-header e)
                  (list (format "#include <~a>" (c-lib-entry-header e)))
                  '())
              (if (c-lib-entry-signature e)
                  (list (c-lib-entry-signature e))
                  '())
              (if (c-lib-entry-summary e)
                  (list (c-lib-entry-summary e))
                  '()))
             '())
         (if (and (not local) (not e))
             (list "── 文档 ──" "(not found)")
             '()))]
       [else
        (define snip
          (or (local-def text name)
              ;; 没有 #lang 的片段无法做模块分析：退回简单行匹配
              (let ([ls (string-split text "\n" #:trim? #f)])
                (define hit
                  (for/first ([l (in-list ls)]
                              #:when (or (string-contains? l (string-append "(define " name))
                                         (string-contains? l (string-append " " name " "))))
                    l))
                hit)))
        (if snip
            (append (list name "── 本地定义 ──")
                    (string-split snip "\n" #:trim? #f))
            (list name "── 本地定义 ──" "(not found)"))])])) 

(define (docs-faces lines)
  (for/list ([line (in-list lines)] [i (in-naturals)])
    (cond
      [(zero? i) 'docs-title]
      [(or (string-prefix? line "──") (string=? line "No docs yet")) 'docs-dim]
      [else 'docs-body])))

(define (show-name caps world ps name)
  (cond
    [(not (docs-state? ps)) (values world ps '())]
    [else
     (define did (let ([vid (q-focus-view-id world)])
                   (and vid (q-view-doc-id world vid))))
     (define lines (local-def-lines world did name))
     (define-values (w1 fx)
       (world-set-view-content! world (docs-vid ps) lines (docs-faces lines)))
     (values w1 ps fx)]))

(define (docs-owner-action caps world ps payload)
  (show-name caps world ps payload))

(define (lookup-current-command caps world ps)
  (define vid (q-focus-view-id world))
  (define did (and vid (q-view-doc-id world vid)))
  (define text (and did (q-doc-text world did)))
  (define line (and vid (q-view-point-line world vid)))
  (define col (and vid (q-view-point-column world vid)))
  (define name (and text line col (identifier-at text line col)))
  (if name
      (show-name caps world ps name)
      (values (flash-world world "docs: no identifier") ps '())))

(define (toggle-pane-command caps world ps)
  (define pane-id (docs-pane-id ps))
  (define-values (w fx) (world-toggle-pane! caps world pane-id))
  (values w ps fx))

(define (make-docs-plugin #:view vid #:pane-id [pane-id 'docs])
  (make-plugin
   #:id 'docs
   #:state (docs-state vid pane-id)
   #:command-scope 'editor
   #:commands
   (keys
    [(key 'd 'alt)
     (make-guarded-command
      #:when (lambda (caps world ps) (eq? (q-focus-pane-kind world) 'editor))
      #:run lookup-current-command)]
    [(key 'x 'ctrl) (key 'd) toggle-pane-command])
   #:actions (list (cons 'docs/show docs-owner-action))))
