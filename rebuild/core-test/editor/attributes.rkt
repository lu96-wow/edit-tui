#lang racket

;;; core/editor/attributes.rkt —— face 写回：就地改盒、惰性释放、边界 no-op。
(require rackunit
         "../../core/api/buffer.rkt"
         "../../core/api/value.rkt"
         "../../core/text/document.rkt"
         (only-in "../../core/editor/state.rkt" buffer-document))

(define b (make-buffer "abc\ndef"))

;; ---------- face：区间 / 行 ----------
(buffer-face-range! b (range (point 0 1) (point 0 3)) 'kw)
(check-equal? (buffer-face-at b 0 1) 'kw)
(check-false (buffer-face-at b 0 0))
(buffer-face-line! b 1 'line)
(check-equal? (buffer-face-row b 1) (vector 'line 'line 'line))

;; 边界：空区间 no-op
(buffer-face-range! b (range (point 0 1) (point 0 1)) 'x)
(check-false (buffer-face-at b 0 0))

;; range-batch
(buffer-face-range-batch! b (list (list (range (point 1 0) (point 1 2)) 'r)))
(check-equal? (buffer-face-row b 1) (vector 'r 'r 'line))

;; ---------- 惰性：整篇设默认 → O(1) 释放回 #f ----------
(buffer-face-all! b 'all)
(check-equal? (buffer-face-at b 0 0) 'all)
(buffer-face-all! b #f)
(check-false (document-face (buffer-document b)))
(check-false (buffer-face-at b 0 0))

(displayln "editor/attributes.rkt: ok")
