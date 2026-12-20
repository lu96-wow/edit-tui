#lang racket

;;; edit-tui/lang/shared/word-color.rkt —— 通用文档同词着色（纯）
;;;
;;; 不依赖任何语言 lexer：任意文本按“连续字母 / 数字 / 下划线”切词，
;;; 每个词的颜色 = djb2(词名) % generic-word-color-count。
;;; 与 Racket 同词着色共用同一 role 命名（word-color-N）和散列算法。
;;;
;;; 纯按行计算，无跨行状态；增量更新只需重算脏行。

(provide generic-word-color-count
         generic-word-hash
         generic-word-color-index
         generic-word-color-role
         generic-word-color-line
         generic-word-color-lines)

(define generic-word-color-count 12)

(define word-color-roles
  (for/vector ([i (in-range generic-word-color-count)])
    (string->symbol (format "word-color-~a" i))))

;; djb2：稳定散列（不依赖 equal-hash-code 的随机性，跨会话一致）。
(define (generic-word-hash w)
  (for/fold ([h 5381]) ([c (in-string w)])
    (bitwise-and (+ (* h 33) (char->integer c)) #xFFFFFFFF)))

(define (generic-word-color-index word)
  (modulo (generic-word-hash word) (max 1 generic-word-color-count)))

(define (generic-word-color-role word)
  (vector-ref word-color-roles (generic-word-color-index word)))

(define (word-char? c)
  (or (char-alphabetic? c)
      (char-numeric? c)
      (char=? c #\_)))

;; 一行文本 -> (vector role|#f)，每个字符对应其所在词的 role。
(define (generic-word-color-line line)
  (define n (string-length line))
  (define roles (make-vector n #f))
  (let loop ([i 0])
    (cond
      [(>= i n) roles]
      [(word-char? (string-ref line i))
       (define j
         (let next ([j (add1 i)])
           (if (and (< j n) (word-char? (string-ref line j)))
               (next (add1 j))
               j)))
       (define role (generic-word-color-role (substring line i j)))
       (for ([k (in-range i j)])
         (vector-set! roles k role))
       (loop j)]
      [else (loop (add1 i))])))

(define (generic-word-color-lines lines)
  (for/list ([line (in-list lines)])
    (generic-word-color-line line)))
