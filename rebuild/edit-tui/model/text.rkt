#lang racket

;;; rebuild/edit-tui/model/text.rkt —— 纯文本工具（行表表示）
;;;
;;; 行表：(listof string)，空文档为 '("")。
;;; 这里只做坐标/切片/行替换，不涉及选区策略和 face 轨。

(require (except-in racket/list range)
         racket/string
         "../core/api.rkt")

(provide lines-of
         string-of
         line-ref
         line-length
         clamp-point
         point->offset
         offset->point
         range->offsets
         range-text
         lines-replace-offsets
         lines-replace-range
         clamp-selections)

(define (lines-of s)
  (define ls (string-split (or s "") "\n" #:trim? #f))
  (if (null? ls) '("") ls))

(define (string-of lines)
  (string-join (if (null? lines) '("") lines) "\n"))

(define (line-ref lines n)
  (and (exact-nonnegative-integer? n) (< n (length lines))
       (list-ref lines n)))

(define (line-length lines n)
  (define l (line-ref lines n))
  (if l (string-length l) 0))

(define (clamp-point lines p)
  (define n (max 1 (length lines)))
  (define l (max 0 (min (point-line p) (sub1 n))))
  (define len (line-length lines l))
  (point l (max 0 (min (point-column p) len))))

(define (point->offset lines p)
  (define p* (clamp-point lines p))
  (define l (point-line p*))
  (define c (point-column p*))
  (let loop ([i 0] [off 0])
    (cond
      [(>= i l) (+ off c)]
      [else (loop (add1 i) (+ off (string-length (list-ref lines i)) 1))])))

(define (offset->point lines off)
  (define total (string-length (string-of lines)))
  (define n (max 0 (min off total)))
  (let loop ([i 0] [left n])
    (cond
      [(>= i (length lines))
       (if (null? lines)
           (point 0 0)
           (let ([last (sub1 (length lines))])
             (point last (string-length (list-ref lines last)))))]
      [else
       (define len (string-length (list-ref lines i)))
       (cond
         [(<= left len) (point i left)]
         [else (loop (add1 i) (- left len 1))])])))

(define (range->offsets lines r)
  (define r* (range-normalize r))
  (values (point->offset lines (range-start r*))
          (point->offset lines (range-end r*))))

(define (range-text lines r)
  (define-values (a b) (range->offsets lines r))
  (define s (string-of lines))
  (substring s a (min b (string-length s))))

;; 在文本 offset 区间 [a,b) 替换为 text。
(define (lines-replace-offsets lines a b text)
  (define s (string-of lines))
  (define n (string-length s))
  (define a* (max 0 (min a n)))
  (define b* (max a* (min b n)))
  (lines-of (string-append (substring s 0 a*) text (substring s b*))))

(define (lines-replace-range lines r text)
  (define-values (a b) (range->offsets lines r))
  (lines-replace-offsets lines a b text))

;; 选区夹回合法范围。
(define (clamp-selections lines sels)
  (define (clamp-s s)
    (selection (clamp-point lines (selection-anchor s))
               (clamp-point lines (selection-head s))))
  (define items (selections-items sels))
  (define idx (selections-primary-index sels))
  (selections (for/list ([s (in-list items)]) (clamp-s s)) idx))
