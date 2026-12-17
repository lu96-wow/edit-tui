#lang racket

;;; rebuild/edit-tui/model/view.rkt —— 不可变 view

(require "../core/api.rkt"
         "text.rkt")

(provide (struct-out viewport)
         (struct-out view)
         make-viewport
         make-view
         view-point
         view-point-line
         view-point-column
         view-primary-range
         view-clamp
         view-ensure)

(struct viewport
  (top-line left-column width height mode line-numbers?)
  #:transparent)

(struct view
  (id doc selections viewport)
  #:transparent)

(define (make-viewport #:top-line [top-line 0]
                       #:left-column [left-column 0]
                       #:width [width 1]
                       #:height [height 1]
                       #:mode [mode 'clip]
                       #:line-numbers? [line-numbers? #f])
  (viewport (max 0 top-line) (max 0 left-column)
            (max 1 width) (max 1 height) mode (and line-numbers? #t)))

(define (make-view id doc
                   #:selections [selections (selections-one (caret (point 0 0)))]
                   #:viewport [viewport (make-viewport)])
  (view id doc selections viewport))

(define (view-point v)
  (selection-head (selections-primary (view-selections v))))

(define (view-point-line v) (point-line (view-point v)))
(define (view-point-column v) (point-column (view-point v)))

(define (view-primary-range v)
  (call-with-values (lambda () (selection-range (selections-primary (view-selections v))))
    range))

(define (view-clamp lines v)
  (struct-copy view v
               [selections (clamp-selections lines (view-selections v))]))

;; 视口确保包含光标（行号为主；列在横向滚动时也夹一下）。
(define (view-ensure lines v)
  (define vp (view-viewport v))
  (define p (clamp-point lines (view-point v)))
  (define line (point-line p))
  (define col (point-column p))
  (define h (max 1 (viewport-height vp)))
  (define w (max 1 (viewport-width vp)))
  (define top0 (min (viewport-top-line vp) line))
  (define top1 (max (max 0 (- (length lines) h)) (min top0 line)))
  ;; 若 line 在视口外，夹到可见范围。
  (define top
    (cond
      [(< line top0) line]
      [(>= line (+ top0 h)) (max 0 (- line (sub1 h)))]
      [else top0]))
  (define left
    (cond
      [(< col (viewport-left-column vp)) col]
      [(>= col (+ (viewport-left-column vp) w))
       (max 0 (- col (sub1 w)))]
      [else (viewport-left-column vp)]))
  (struct-copy view v
               [viewport (struct-copy viewport vp
                                      [top-line top]
                                      [left-column left])]))
