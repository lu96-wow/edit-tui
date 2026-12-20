#lang racket

(require rackunit
         "../edit-tui/host/render.rkt"
         "../edit-tui/render/paint.rkt"
         "../edit-tui/core/api.rkt"
         "../edit-tui/core/face/api.rkt"
         "../edit-tui/config/theme/chrome.rkt"
         (prefix-in br: "../core/api/render.rkt"))

;; 状态栏输出只保留前景色，不铺背景色。
(check-false (style-bg (cadr (assoc 'status-bar chrome-theme))))

(install-default-theme!)

;; attr 翻译安全：普通 face / overlay+face / 未知 symbol / 默认。
(check-true (bytes? (attr->tui-bytes 'syntax-keyword)))
(check-true (> (bytes-length (attr->tui-bytes 'syntax-keyword)) 0))
(check-true (> (bytes-length (attr->tui-bytes '(selection . syntax-keyword))) 0))
(check-true (bytes? (attr->tui-bytes 'no-such-face)))
(check-false (attr->tui-bytes #f))

;; paint ops 是纯数据：排序 + clear + cursor。
(define scr
  (br:screen 5 1
             (vector (list (br:run 0 "hi" 'syntax-keyword)))
             (list (br:cursor 0 1 #t))
             '()))
(define p1 (br:piece 0 2 "b" 'syntax-keyword))
(define p2 (br:piece 0 0 "a" '(selection . syntax-keyword)))
(define ops (frame->paint-ops (list p1) (list p2) scr #:clear? #t))
(check-true (andmap paint-op? ops))
(check-equal? (car ops) '(clear))
(check-equal? (cadr ops) '(draw 0 0 "a" (selection . syntax-keyword)))
(check-equal? (caddr ops) '(draw 0 2 "b" syntax-keyword))
;; 软件光标模式：先把终端光标移到虚拟光标位置，再隐藏。
(check-equal? (list-ref ops 3) '(cursor-move 0 1))
(check-equal? (list-ref ops 4) '(cursor-hide))

(define bytes (paint-ops->tui-bytes ops))
(check-true (bytes? bytes))
(check-true (> (bytes-length bytes) 0))
(check-true (regexp-match? #rx"a" bytes))
(check-true (regexp-match? #rx"b" bytes))
;; 默认纯软件光标：不出现硬件光标 show；hardware 模式才出现 cursor op。
(check-false (regexp-match? #rx"\u001b\\[\\?25h" bytes))
(check-equal? (car (frame->paint-ops '() '() scr #:hardware-cursor? #t))
              '(cursor 0 1))
