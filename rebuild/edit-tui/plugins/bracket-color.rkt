#lang racket

;;; rebuild/edit-tui/plugins/bracket-color.rkt —— 纯括号着色（演示 face/纯插件）
;;;
;;; state: hash doc-id -> 已着色 version（纯值）。
;;; face 计算是纯函数；写入通过 world-set-view-face-track!（带 base-version CAS）。

(require (except-in racket/list range)
         racket/string
         "../api/value.rkt"
         "../api/plugin.rkt"
         "../api/query.rkt"
         "../api/doc.rkt")

(provide bracket-color-plugin)

(define (depth->face d)
  (string->symbol (format "bracket-depth-~a" (modulo d 8))))

(define (line-faces line depth)
  (define n (string-length line))
  (define v (make-vector n #f))
  (let loop ([i 0] [d depth])
    (cond
      [(>= i n) (values v d)]
      [else
       (define c (string-ref line i))
       (define d*
         (cond
           [(or (char=? c #\() (char=? c #\[) (char=? c #\{)) (add1 d)]
           [(or (char=? c #\)) (char=? c #\]) (char=? c #\})) (max 0 (sub1 d))]
           [else d]))
       (define f
         (if (or (char=? c #\() (char=? c #\[) (char=? c #\{)
                 (char=? c #\)) (char=? c #\]) (char=? c #\})
                 (positive? d))
             (depth->face d)
             #f))
       (vector-set! v i f)
       (loop (add1 i) d*)])))

(define (lines->face-track lines)
  (let loop ([ls lines] [depth 0] [acc '()])
    (cond
      [(null? ls) (reverse acc)]
      [else
       (define-values (row d*) (line-faces (car ls) depth))
       (loop (cdr ls) d* (cons row acc))])))

(define (color-doc world did)
  ;; -> (values world' colored?)
  (define lines (q-doc-lines world did))
  (cond
    [(not lines) (values world #f)]
    [else
     (define version (q-doc-version world did))
     (define track (lines->face-track lines))
     (define vids (or (q-view-ids-for-doc world did) '()))
     (define-values (w* accepted?)
       (for/fold ([w world] [ok? #t])
                 ([vid (in-list vids)])
         (define-values (w1 a?) (world-set-view-face-track! w vid track
                                                           #:base-version version
                                                           #:key (list 'bracket version)))
         (values w1 (and ok? a?))))
     (values w* accepted?)]))

(define (apply-color world ps did)
  (define doc (q-doc world did))
  (define ver (and doc (doc-version doc)))
  (cond
    [(or (not doc) (not (eq? (doc-role doc) 'user))) (values world ps '())]
    [(equal? (hash-ref ps did #f) ver) (values world ps '())]
    [else
     (define-values (w* ok?) (color-doc world did))
     (values w* (hash-set ps did ver) '())]))

(define (sync-color caps world ps)
  (define vid (q-focus-view-id world))
  (define did (and vid (q-view-doc-id world vid)))
  (if did
      (apply-color world (if (hash? ps) ps (hash)) did)
      (values world (if (hash? ps) ps (hash)) '())))

(define (changes-color caps world ctx ps)
  (define did (change-context-doc-id ctx))
  (apply-color world (if (hash? ps) ps (hash)) did))

(define bracket-color-plugin
  (make-plugin
   #:id 'bracket-color
   #:state (hash)
   #:hooks
   (list (make-hook #:owner 'bracket-color #:id 'incremental-bracket-color
                    #:operation 'changes #:phase 'derive #:priority 10
                    #:fn changes-color))
   #:sync sync-color))
