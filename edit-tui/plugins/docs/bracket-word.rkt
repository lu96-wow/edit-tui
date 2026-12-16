#lang racket

;;; edit-tui/plugins/docs/bracket-word.rkt —— 当前括号范围 + 括号内第一个词（纯）
;;;
;;; 语义：
;;;   · 找到包含光标位置的最内层严格配对括号对 (open . close)；
;;;   · 在开括号之后、闭括号之前的代码里找第一个“词”：
;;;       Racket -> 第一个 symbol token
;;;       C      -> 第一个 identifier / keyword / type / constant token
;;;       其它   -> 通用标识符扫描（跳过字符串 / 注释）
;;;   · 括号内没有可识别的词 -> #f。
;;;
;;; 括号配对表与颜色高亮使用同一语言规则：Racket 用 Racket lexer，
;;; 其它 mode 用通用括号扫描器（C 风格注释 / 字符串）。

(require racket/string
         "../../lang/shared/edit.rkt"
         (only-in "../../lang/shared/bracket.rkt" generic-bracket-pair-map)
         (only-in "../../lang/racket/api.rkt"
                  bracket-pair-map tokenize token-kind token-start token-end)
         (only-in "../../lang/c/api.rkt"
                  c-tokenize c-token-kind c-token-start c-token-end))

(provide (struct-out bracket-word)
         bracket-word-at)

(struct bracket-word (word open close) #:transparent)

(define (pos<? a b)
  (or (< (car a) (car b))
      (and (= (car a) (car b)) (< (cdr a) (cdr b)))))

(define (pos<=? a b)
  (or (pos<? a b) (equal? a b)))

;; 行/列 -> 全文 offset（越界返回 #f）。
(define (pos->offset lines line col)
  (let loop ([ls lines] [ln 0] [off 0])
    (cond
      [(null? ls) #f]
      [(= ln line)
       (define s (car ls))
       (+ off (min (max 0 col) (string-length s)))]
      [else
       (loop (cdr ls) (add1 ln) (+ off (string-length (car ls)) 1))])))

(define (racket-first-word inner)
  (define lines (split-lines inner))
  (define tok-lines (tokenize inner))
  (for*/first ([line (in-list lines)]
                [tokens (in-list tok-lines)]
                [t (in-list tokens)]
                #:when (eq? (token-kind t) 'symbol))
    (substring line
               (max 0 (min (token-start t) (string-length line)))
               (max 0 (min (token-end t) (string-length line))))))

(define (c-first-word inner)
  (define lines (split-lines inner))
  (define tok-lines (c-tokenize inner))
  (for*/first ([line (in-list lines)]
                [tokens (in-list tok-lines)]
                [t (in-list tokens)]
                #:when (memq (c-token-kind t)
                             '(identifier keyword type constant)))
    (substring line
               (max 0 (min (c-token-start t) (string-length line)))
               (max 0 (min (c-token-end t) (string-length line))))))

;; 通用文本：跳过空白、// 与 /* */ 注释、双/单/反引号字符串，找第一个标识符。
(define (generic-first-word inner)
  (define n (string-length inner))
  (define (ident-start? c) (or (char-alphabetic? c) (char=? c #\_)))
  (define (ident-char? c)
    (or (char-alphabetic? c) (char-numeric? c) (char=? c #\_)))
  (let loop ([i 0] [block? #f] [quote #f])
    (cond
      [(>= i n) #f]
      [block?
       (cond
         [(and (< (add1 i) n)
               (char=? (string-ref inner i) #\*)
               (char=? (string-ref inner (add1 i)) #\/))
          (loop (+ i 2) #f #f)]
         [else (loop (add1 i) #t #f)])]
      [quote
       (define c (string-ref inner i))
       (cond
         [(and (char=? c #\\) (< (add1 i) n)) (loop (+ i 2) #f quote)]
         [(char=? c quote) (loop (add1 i) #f #f)]
         [else (loop (add1 i) #f quote)])]
      [else
       (define c (string-ref inner i))
       (cond
         [(and (char=? c #\/) (< (add1 i) n)
               (char=? (string-ref inner (add1 i)) #\/))
          (let skip ([k (+ i 2)])
            (cond
              [(>= k n) #f]
              [(char=? (string-ref inner k) #\newline) (loop (add1 k) #f #f)]
              [else (skip (add1 k))]))]
         [(and (char=? c #\/) (< (add1 i) n)
               (char=? (string-ref inner (add1 i)) #\*))
          (loop (+ i 2) #t #f)]
         [(memv c (list #\" #\' #\u0060)) (loop (add1 i) #f c)]
         [(ident-start? c)
          (let next ([k (add1 i)])
            (if (and (< k n) (ident-char? (string-ref inner k)))
                (next (add1 k))
                (substring inner i k)))]
         [else (loop (add1 i) #f #f)])])))

(define (first-word inner mode)
  (cond
    [(not (and inner (positive? (string-length inner)))) #f]
    [(eq? mode 'racket) (racket-first-word inner)]
    [(eq? mode 'c) (c-first-word inner)]
    [else (generic-first-word inner)]))

(define (pairs-for-text text mode)
  (if (eq? mode 'racket)
      (bracket-pair-map text)
      (generic-bracket-pair-map text)))

;; → bracket-word | #f
(define (bracket-word-at text mode line col)
  (cond
    [(or (not (string? text))
         (not (exact-nonnegative-integer? line))
         (not (exact-nonnegative-integer? col)))
     #f]
    [else
     (define target (cons line col))
     (define pairs (pairs-for-text text mode))
     ;; 收集包含目标位置的最内层括号对（开括号位置最靠右）。
     (define best
       (for/fold ([best #f]) ([(k v) (in-hash pairs)])
         (if (and (pos<? k v)
                  (pos<=? k target)
                  (pos<=? target v))
             (if (or (not best) (pos<? (car best) k))
                 (list k v)
                 best)
             best)))
     (cond
       [(not best) #f]
       [else
        (define open-pos (car best))
        (define close-pos (cadr best))
        (define lines (split-lines text))
        ;; 取开括号后一个字符到闭括号前的内容。
        (define start-off (pos->offset lines (car open-pos) (cdr open-pos)))
        (define end-off (pos->offset lines (car close-pos) (cdr close-pos)))
        (define inner
          (and start-off end-off
               (< (add1 start-off) end-off)
               (substring text (add1 start-off) end-off)))
        (define word (first-word inner mode))
        (and word (bracket-word word open-pos close-pos))])]))
