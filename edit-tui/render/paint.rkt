#lang racket

;;; edit-tui/render/paint.rkt —— 纯：pieces + screen -> paint ops
;;;
;;; paint op 是普通列表（纯数据，可测试）：
;;;   (clear)
;;;   (draw row col text attr)     ; attr = #f | symbol | face | (overlay . face)
;;;   (cursor-move row col)        ; 把终端光标移到虚拟光标位置（不改变可见性）
;;;   (cursor row col)             ; 可选：仅 hardware-cursor? 模式（移动 + 显示）
;;;   (cursor-hide)
;;;
;;; 默认使用**软件光标**：光标由 selection pieces 中 attr = (cursor . face) 的
;;; draw op 以 reverse 样式绘制，硬件光标保持隐藏；但每帧仍把硬件光标位置
;;; 移到虚拟光标处，保证终端输入法（IME）候选/预编辑定位不跑偏。
;;; hardware-cursor? 只作为可选的调试/兼容模式。
;;;
;;; 本模块不 require tui / host / IO。颜色 / 属性翻译在 host/render.rkt。

(require (except-in racket/list range)
         (prefix-in br: "../../core/api/render.rkt"))

(provide frame->paint-ops
         pieces->paint-ops
         piece-before?
         paint-op?)

(define (piece-before? a b)
  (define ra (br:piece-row a)) (define rb (br:piece-row b))
  (cond [(< ra rb) #t]
        [(> ra rb) #f]
        [else (< (br:piece-column a) (br:piece-column b))]))

(define (cursor-op screen)
  (define cur (br:screen-primary-cursor screen))
  (if cur
      (list 'cursor (br:cursor-row cur) (br:cursor-column cur))
      (list 'cursor-hide)))

(define (software-cursor-ops screen)
  (define cur (br:screen-primary-cursor screen))
  (append
   (if cur
       (list (list 'cursor-move (br:cursor-row cur) (br:cursor-column cur)))
       '())
   (list (list 'cursor-hide))))

(define (pieces->paint-ops render selection screen
                           #:clear? [clear? #f]
                           #:hardware-cursor? [hardware-cursor? #f])
  (define all (sort (append render selection) piece-before?))
  (append
   (if clear? (list (list 'clear)) '())
   (for/list ([p (in-list all)])
     (list 'draw
           (br:piece-row p)
           (br:piece-column p)
           (br:piece-text p)
           (br:piece-attr p)))
   (if hardware-cursor?
       (list (cursor-op screen))
       (software-cursor-ops screen))))

(define (frame->paint-ops render selection screen
                         #:clear? [clear? #f]
                         #:hardware-cursor? [hardware-cursor? #f])
  (pieces->paint-ops render selection screen
                     #:clear? clear?
                     #:hardware-cursor? hardware-cursor?))

(define (paint-op? x)
  (and (pair? x)
       (memq (car x) '(clear draw cursor-move cursor cursor-hide))
       #t))
