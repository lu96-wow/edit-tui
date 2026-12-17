#lang racket

;;; rebuild/edit-tui/lang/racket/bilingual/model.rkt —— 双语插件纯值模型 + codec
;;;
;;; translator : 纯行翻译器（1:1 行映射；函数值只在运行时构造，不进 world）
;;; pair       : source user doc 与 mirror derived doc 的关联（全部字段可序列化）
;;; state      : pairs + 动态词典；插件状态以 S-expr 存入 world

(require racket/string
         "lexicon.rkt")

(provide (struct-out translator)
         (struct-out pair)
         (struct-out bilingual-state)
         make-bilingual-state
         pair-for-source
         pair-for-mirror
         state-pairs
         state-lexicon
         state-set-lexicon
         state-set-pair
         state-remove-pair
         split-lines
         line-diff
         bilingual-state->sexpr
         sexpr->bilingual-state
         lexicon->sexpr
         sexpr->lexicon)

(struct translator
  (id version forward inverse translate-line translate-line+faces inverse-line)
  #:transparent)

(struct pair
  (source-doc-id
   mirror-doc-id
   mirror-view-id
   translator-id
   translator-version
   source-version
   mirror-version
   pending-version
   pending-job-id
   timer-id
   source-lines
   mirror-lines
   mirror-faces
   source-anchor
   mirror-anchor
   force-full?)
  #:transparent)

(struct bilingual-state
  (pairs
   lexicon)
  #:transparent)

(define (make-bilingual-state [lexicon empty-lexicon])
  (bilingual-state '() lexicon))

(define (state-pairs ps)
  (if (bilingual-state? ps) (bilingual-state-pairs ps) '()))

(define (pair-for-source ps did)
  (for/first ([p (in-list (state-pairs ps))]
              #:when (equal? (pair-source-doc-id p) did))
    p))

(define (pair-for-mirror ps did)
  (for/first ([p (in-list (state-pairs ps))]
              #:when (equal? (pair-mirror-doc-id p) did))
    p))

(define (state-lexicon ps)
  (if (bilingual-state? ps) (bilingual-state-lexicon ps) empty-lexicon))

(define (state-set-lexicon ps lex)
  (if (bilingual-state? ps)
      (struct-copy bilingual-state ps [lexicon lex])
      (bilingual-state '() lex)))

(define (state-set-pair ps p)
  (define did (pair-source-doc-id p))
  (define pairs
    (cons p (for/list ([x (in-list (state-pairs ps))]
                       #:unless (equal? (pair-source-doc-id x) did))
              x)))
  (struct-copy bilingual-state ps [pairs pairs]))

(define (state-remove-pair ps source-did)
  (struct-copy bilingual-state ps
               [pairs (for/list ([x (in-list (state-pairs ps))]
                                 #:unless (equal? (pair-source-doc-id x) source-did))
                        x)]))

(define (split-lines text)
  (if text (string-split text "\n" #:trim? #f) '()))

(define (line-diff old new)
  (define ov (list->vector old))
  (define nv (list->vector new))
  (define on (vector-length ov))
  (define nn (vector-length nv))
  (define max-prefix (min on nn))
  (define p
    (let loop ([i 0])
      (cond
        [(>= i max-prefix) i]
        [(equal? (vector-ref ov i) (vector-ref nv i)) (loop (add1 i))]
        [else i])))
  (define max-suffix (- (min on nn) p))
  (define s
    (let loop ([i 0])
      (cond
        [(>= i max-suffix) i]
        [(equal? (vector-ref ov (- on 1 i))
                 (vector-ref nv (- nn 1 i)))
         (loop (add1 i))]
        [else i])))
  (values p (- on s) p (- nn s)))

;;; ════════════════ S-expr codec ════════════════

(define (pos-codec p) (and p (cons (car p) (cdr p))))
(define (sexpr->pos x) (and (pair? x) x))

(define (lexicon->sexpr lex)
  (define sorted-forward
    (sort (for/list ([(en v) (in-hash (lexicon-forward lex))])
            (list en (car v) (cdr v)))
          string<? #:key car))
  (define sorted-inverse
    (sort (for/list ([(cn en) (in-hash (lexicon-inverse lex))])
            (list cn en))
          string<? #:key car))
  (define sorted-pending
    (sort (hash-keys (lexicon-pending lex)) string<?))
  (list 'lexicon
        sorted-forward
        sorted-inverse
        sorted-pending
        (lexicon-generation lex)
        (lexicon-job-id lex)))

(define (sexpr->lexicon x)
  (if (and (list? x) (= (length x) 6) (eq? (car x) 'lexicon))
      (lexicon
       (for/hash ([e (in-list (list-ref x 1))] #:when (and (list? e) (>= (length e) 3)))
         (values (car e) (cons (cadr e) (caddr e))))
       (for/hash ([e (in-list (list-ref x 2))] #:when (and (list? e) (>= (length e) 2)))
         (values (car e) (cadr e)))
       (for/hash ([w (in-list (list-ref x 3))]) (values w #t))
       (let ([v (list-ref x 4)]) (if (exact-nonnegative-integer? v) v 0))
       (list-ref x 5))
      empty-lexicon))

(define (pair->sexpr p)
  (list 'pair
        (pair-source-doc-id p)
        (pair-mirror-doc-id p)
        (pair-mirror-view-id p)
        (pair-translator-id p)
        (pair-translator-version p)
        (pair-source-version p)
        (pair-mirror-version p)
        (pair-pending-version p)
        (pair-pending-job-id p)
        (pair-timer-id p)
        (pair-source-lines p)
        (pair-mirror-lines p)
        (pair-mirror-faces p)
        (pos-codec (pair-source-anchor p))
        (pos-codec (pair-mirror-anchor p))
        (and (pair-force-full? p) #t)))

(define (sexpr->pair x)
  (if (and (list? x) (= (length x) 17) (eq? (car x) 'pair))
      (pair (list-ref x 1) (list-ref x 2) (list-ref x 3)
            (list-ref x 4) (list-ref x 5)
            (list-ref x 6) (list-ref x 7)
            (list-ref x 8) (list-ref x 9) (list-ref x 10)
            (let ([v (list-ref x 11)]) (if (list? v) v '()))
            (let ([v (list-ref x 12)]) (if (list? v) v '()))
            (let ([v (list-ref x 13)]) (if (list? v) v '()))
            (sexpr->pos (list-ref x 14))
            (sexpr->pos (list-ref x 15))
            (and (list-ref x 16) #t))
      #f))

(define (bilingual-state->sexpr ps)
  (define sorted-pairs
    (sort (map pair->sexpr (state-pairs ps))
          string<? #:key (lambda (x) (format "~a" (list-ref x 1)))))
  (list 'bilingual-state sorted-pairs
        (lexicon->sexpr (state-lexicon ps))))

(define (sexpr->bilingual-state x)
  (cond
    [(not (and (list? x) (= (length x) 3) (eq? (car x) 'bilingual-state)))
     #f]
    [else
     (define ps (filter values (map sexpr->pair (list-ref x 1))))
     (bilingual-state ps (sexpr->lexicon (list-ref x 2)))]))
