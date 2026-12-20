#lang racket

(require rackunit
         racket/string
         "../edit-tui/core/api.rkt"
         "../edit-tui/plugins/completion-display.rkt")

;;; 纯显示逻辑：可视窗口滚动跟随选中项。

;; 锚点不可见（cursor-pos = #f）时 popup-geometry/layout-popup 必须返回单个 #f，
;; 不能因多值解构报错。
(define-values (gr gw gh) (popup-geometry (list "a" "b") (rect 0 0 20 5) #f))
(check-false gr)
(check-false gw)
(check-false gh)
(check-false (layout-popup (list "a" "b") 0 (rect 0 0 20 5) #f))

(define (check-window count index height start expect-start expect-end)
  (define-values (s e) (visible-window count index height start))
  (check-equal? (list s e) (list expect-start expect-end)))

;; 选中项还在窗口内：scroll-start 不变。
(check-window 10 0 3 0 0 3)
(check-window 10 2 3 0 0 3)
;; 选中窗口底部下一个值：窗口下移一行。
(check-window 10 3 3 0 1 4)
(check-window 10 4 3 1 2 5)
;; 从窗口顶部继续上移：窗口跟随上移。
(check-window 10 2 3 3 2 5)
(check-window 10 1 3 3 1 4)
;; 末尾 / 候选不足一屏。
(check-window 10 9 3 0 7 10)
(check-window 4 3 10 0 0 4)

;; 组合结果显示的是窗口内候选，选中行是相对窗口行号。
(define cands (for/list ([i (in-range 10)]) (format "cand-~a" i)))
(define content (rect 0 0 40 8))
(define layout (layout-popup cands 4 content (cons 3 2) 0))
(check-true (and layout #t))
(define lines (popup-layout-lines layout))
(check-true (<= (length lines) (popup-layout-inner-height layout)))
(define cursor-row (popup-layout-cursor-row layout))
(check-true (and (>= cursor-row 0) (< cursor-row (length lines))))
(check-equal? (string-trim (list-ref lines cursor-row)) "cand-4")
(check-equal? (popup-layout-faces layout)
              (for/list ([i (in-range (length lines))])
                (if (= i cursor-row) 'completion-selected 'completion)))

(displayln "edit-tui-test/completion-display.rkt: ok")
