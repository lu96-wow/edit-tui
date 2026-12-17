#lang racket

;;; rebuild/edit-tui/model/doc.rkt —— 不可变 document
;;;
;;; role:
;;;   user       : 用户文件（可编辑、有历史、有 resource）
;;;   derived    : 插件拥有的派生文本（按 meta policy 编辑；无 resource / history）
;;;   projection : 宿主/插件 UI 投影（只经投影写入口改；无历史）
;;;   system     : 只读静态文档（例如 help）
;;;
;;; text  : (listof string)
;;; faces : (listof (or/c #f vector)) 与 text 行对齐；#f 表示该行全默认。
;;; version : 纯整数/值，由 store 每次修改分配（持久化里表现为递增整数）。
;;; history : (history past future limit enabled?)；past/future 是 snapshot 列表。

(require (except-in racket/list range)
         "../core/api.rkt"
         "text.rkt")

(provide (struct-out snapshot)
         (struct-out history)
         (struct-out doc)
         make-doc
         make-history
         doc-text
         doc-line
         doc-line-length
         face-at
         faces-clear
         faces-set-line
         faces-set-range
         faces-set-all
         snapshot-of
         doc-edit-content
         doc-set-projection-content
         doc-set-faces
         doc-with-version
         doc-set-readonly
         doc-meta-ref
         doc-history-enabled?
         doc-can-undo?
         doc-can-redo?
         doc-undo
         doc-redo
         doc-history-clear
         doc-history-set-enabled)

(struct snapshot (lines faces) #:transparent)
(struct history (past future limit enabled?) #:transparent)
(struct doc
  (id role name lines faces version history readonly? meta)
  #:transparent)

(define (make-history [limit 1000] [enabled? #t])
  (history '() '() limit (and enabled? #t)))

(define (make-doc id role name text
                  #:faces [faces #f]
                  #:version [version 0]
                  #:history [history (make-history 1000 (eq? role 'user))]
                  #:readonly? [readonly? (eq? role 'system)]
                  #:meta [meta '()])
  (define lines (if (list? text) text (lines-of text)))
  (define lines* (if (null? lines) '("") lines))
  (doc id role name lines*
       (or faces (make-list (length lines*) #f))
       version history (and readonly? #t) meta))

(define (doc-text d)
  (string-of (doc-lines d)))

(define (doc-line d n)
  (line-ref (doc-lines d) n))

(define (doc-line-length d n)
  (line-length (doc-lines d) n))

(define (face-at d line col)
  (define rows (doc-faces d))
  (define row (and (< line (length rows)) (list-ref rows line)))
  (and (vector? row)
       (< col (vector-length row))
       (vector-ref row col)))

(define (faces-clear d)
  (struct-copy doc d [faces (make-list (length (doc-lines d)) #f)]))

(define (faces-set-line d line row)
  (define lines (doc-lines d))
  (cond
    [(or (not (exact-nonnegative-integer? line))
         (>= line (length lines)))
     d]
    [else
     (define n (string-length (list-ref lines line)))
     (define r (cond
                 [(not row) #f]
                 [(vector? row)
                  (if (= (vector-length row) n)
                      row
                      (let ([v (make-vector n #f)])
                        (for ([i (in-range (min n (vector-length row)))])
                          (vector-set! v i (vector-ref row i)))
                        v))]
                 [(list? row)
                  (list->vector
                   (for/list ([i (in-range n)])
                     (and (< i (length row)) (list-ref row i))))]
                 [else #f]))
     (struct-copy doc d
                  [faces
                   (for/list ([old (in-list (doc-faces d))]
                              [i (in-naturals)])
                     (if (= i line) r old))])]))

(define (faces-set-range d r val)
  (define lines (doc-lines d))
  (define r* (range-normalize r))
  (define l0 (point-line (range-start r*)))
  (define c0 (point-column (range-start r*)))
  (define l1 (point-line (range-end r*)))
  (define c1 (point-column (range-end r*)))
  (define faces
    (for/list ([old (in-list (doc-faces d))]
               [line (in-list lines)]
               [i (in-naturals)])
      (cond
        [(< i l0) old]
        [(> i l1) old]
        [else
         (define n (string-length line))
         (define a (if (= i l0) (min c0 n) 0))
         (define b (if (= i l1) (min c1 n) n))
         (define v (let ([v (make-vector n #f)])
                     (when (vector? old)
                       (for ([j (in-range (min n (vector-length old)))])
                         (vector-set! v j (vector-ref old j))))
                     v))
         (for ([j (in-range a b)])
           (vector-set! v j val))
         v])))
  (struct-copy doc d [faces faces]))

(define (faces-set-all d rows)
  (define lines (doc-lines d))
  (define faces
    (for/list ([line (in-list lines)] [row (in-list rows)])
      (cond
        [(not row) #f]
        [(vector? row)
         (if (= (vector-length row) (string-length line))
             row
             (let ([v (make-vector (string-length line) #f)])
               (for ([i (in-range (min (vector-length row)
                                       (string-length line)))])
                 (vector-set! v i (vector-ref row i)))
               v))]
        [(list? row) (list->vector row)]
        [else #f])))
  ;; 行数不一致时补齐默认行
  (define n (length lines))
  (define faces* (append faces (make-list (max 0 (- n (length faces))) #f)))
  (struct-copy doc d [faces (take faces* n)]))

(define (snapshot-of d) (snapshot (doc-lines d) (doc-faces d)))

;; 文本编辑后：保留公共前缀行的 face，其余行清默认。
(define (faces-after-text-change old-faces old-lines new-lines)
  (define ol (length old-lines))
  (define nl (length new-lines))
  (define maxn (min ol nl))
  (define p
    (let loop ([i 0])
      (cond
        [(>= i maxn) i]
        [(equal? (list-ref old-lines i) (list-ref new-lines i)) (loop (add1 i))]
        [else i])))
  (define maxs (- maxn p))
  (define s
    (let loop ([i 0])
      (cond
        [(>= i maxs) i]
        [(equal? (list-ref old-lines (- ol 1 i))
                 (list-ref new-lines (- nl 1 i)))
         (loop (add1 i))]
        [else i])))
  (define (face-row-at faces i)
    (if (< i (length faces)) (list-ref faces i) #f))
  (define prefix
    (for/list ([i (in-range p)])
      (face-row-at old-faces i)))
  (define middle
    (make-list (max 0 (- nl p s)) #f))
  (define suffix
    (for/list ([i (in-range (- ol s) ol)])
      (face-row-at old-faces i)))
  (append prefix middle suffix))

;; 用户文本编辑：提交新的 lines；按 history 记一步。
(define (doc-edit-content d new-lines)
  (define old-lines (doc-lines d))
  (define new-lines* (if (null? new-lines) '("") new-lines))
  (cond
    [(equal? old-lines new-lines*) d]
    [else
  (define new-faces (faces-after-text-change (doc-faces d) old-lines new-lines*))
  (define h (doc-history d))
  (define h*
    (cond
      [(not (doc-history-enabled? d)) h]
      [(and (history-enabled? h)
            (eq? (doc-role d) 'user))
       (history (cons (snapshot-of d) (history-past h))
                '()
                (history-limit h)
                (history-enabled? h))]
      [else h]))
  (struct-copy doc d [lines new-lines*] [faces new-faces] [history h*])]))

;; 投影/派生内容写：不记用户历史。
(define (doc-set-projection-content d lines faces)
  (define lines* (if (null? lines) '("") lines))
  (struct-copy doc d
               [lines lines*]
               [faces (or faces (make-list (length lines*) #f))]))

(define (doc-set-faces d faces)
  (faces-set-all d faces))

(define (doc-with-version d v)
  (struct-copy doc d [version v]))

(define (doc-set-readonly d flag)
  (struct-copy doc d [readonly? (and flag #t)]))

(define (doc-meta-ref d key [default #f])
  (cond
    [(assq key (doc-meta d)) => cdr]
    [else default]))

(define (doc-history-enabled? d)
  (and (history-enabled? (doc-history d)) #t))

(define (doc-can-undo? d)
  (define h (doc-history d))
  (and (history-enabled? h) (pair? (history-past h))))

(define (doc-can-redo? d)
  (define h (doc-history d))
  (and (history-enabled? h) (pair? (history-future h))))

(define (snapshot->doc d snap)
  (struct-copy doc d
               [lines (snapshot-lines snap)]
               [faces (snapshot-faces snap)]))

(define (doc-undo d)
  (define h (doc-history d))
  (cond
    [(not (doc-can-undo? d)) (values d #f)]
    [else
     (define past (history-past h))
     (define cur (snapshot-of d))
     (define d* (snapshot->doc d (car past)))
     (define h* (history (cdr past) (cons cur (history-future h))
                         (history-limit h) (history-enabled? h)))
     (values (struct-copy doc d* [history h*]) #t)]))

(define (doc-redo d)
  (define h (doc-history d))
  (cond
    [(not (doc-can-redo? d)) (values d #f)]
    [else
     (define future (history-future h))
     (define cur (snapshot-of d))
     (define d* (snapshot->doc d (car future)))
     (define h* (history (cons cur (history-past h)) (cdr future)
                         (history-limit h) (history-enabled? h)))
     (values (struct-copy doc d* [history h*]) #t)]))

(define (doc-history-clear d)
  (struct-copy doc d [history (history '() '() (history-limit (doc-history d))
                                          (history-enabled? (doc-history d)))]))

(define (doc-history-set-enabled d on?)
  (struct-copy doc d
               [history (struct-copy history (doc-history d)
                                     [enabled? (and on? #t)])]))
