#lang racket

;;; editor/attributes.rkt —— face 属性写回（按 buffer）
;;;
;;; face 写回就地改当前 document 的 face box：不换 document、不记步、不动 history。
;;; 整 buffer 只读是 buffer 标志位（state.rkt 的 buffer-readonly-flag），不在这里。

(require "state.rkt"
         "../text/document.rkt"
         "../text/base/range.rkt" "../text/base/point.rkt"
         "../text/base/track.rkt" "../text/base/line.rkt")

(provide
 buffer-face-range!               ; buffer range face → void
 buffer-face-all!                 ; buffer face → void（整篇设；face=#f → 回惰性全默认）
 buffer-face-line!                ; buffer line face → void
 buffer-face-range-batch!)        ; buffer runs → void

(define (doc b) (buffer-document b))

;;; ---------- 区间 / 行 → 写回 ----------

(define (doc-range! b r val)
  (define r* (range-normalize r))
  (document-face-fill (doc b)
                      (point-line (range-start r*)) (point-column (range-start r*))
                      (point-line (range-end r*))   (point-column (range-end r*))
                      val)
  (void))

(define (doc-line! b line val)
  (define len (track-line-length (document-text (doc b)) line))
  (doc-range! b (range-of (point line 0) (point line len)) val))

;; 整篇设同一 face。值为默认（#f）时直接写回惰性 #f：O(1)、释放整条 face 轨；
;; 否则物化整轨填同一值。
(define (whole-range b)
  (define t (document-text (doc b)))
  (define n (track-length t))
  (if (zero? n)
      (range-of (point 0 0) (point 0 0))
      (let ([last (sub1 n)])
        (range-of (point 0 0) (point last (track-line-length t last))))))

;;; ---------- 对外 ----------

(define (buffer-face-range! b r face) (doc-range! b r face))
(define (buffer-face-line! b line face) (doc-line! b line face))
(define (buffer-face-range-batch! b runs)
  (document-face-fill-range-batch (doc b) runs)
  (void))

(define (buffer-face-all! b face)
  (if face
      (buffer-face-range! b (whole-range b) face)
      (begin
        (document-set-face! (doc b) #f)
        (void))))
