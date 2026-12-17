#lang racket

;;; rebuild/edit-tui/model/coords.rkt —— 通过 core view/buffer 做屏幕坐标 <-> 文档 point
;;;
;;; 语义仍是纯 world；这里临时物化 core buffer/view 仅用于调用 core view 的
;;; viewport 坐标换算，保证 clip/wrap/宽字符/行号 gutter 与渲染完全一致。

(require (except-in racket/list range)
         "../core/api.rkt"
         "../core/layout/api.rkt"
         "../core/pane/api.rkt"
         "../core/projection/api.rkt"
         "query.rkt"
         "world.rkt"
         "doc.rkt"
         "view.rkt"
         "frame.rkt"
         (prefix-in bc: "../../core/api/buffer.rkt")
         (prefix-in bv: "../../core/api/view.rkt")
         (prefix-in bval: "../../core/api/value.rkt"))

(provide world-view-screen->point
         world-view-screen->point/nearest
         world-view-point->screen)

(define (build-view world vid)
  (define did (q-view-doc-id world vid))
  (define doc (and did (q-doc world did)))
  (define pv (q-view world vid))
  (cond
    [(or (not doc) (not pv)) #f]
    [else
     (define vp (view-viewport pv))
     (define b (bc:make-buffer (doc-text doc) (doc-name doc)))
     (define cv
       (bv:buffer-add-view! b
                            (max 1 (viewport-width vp))
                            (max 1 (viewport-height vp))
                            #:mode (viewport-mode vp)
                            #:line-numbers? (viewport-line-numbers? vp)
                            #:selections (view-selections pv)))
     (define l (q-layout world))
     (define scr (q-screen world))
     (define pid (and l vid (layout-pane-for-view l vid)))
     (define rect (and l scr pid (layout-content-rect l scr pid)))
     (when rect
       (bv:view-resize! cv (max 1 (rect-w rect)) (max 1 (rect-h rect))))
     (bv:view-set-mode! cv (viewport-mode vp))
     (unless (equal? (and (bv:view-line-numbers? cv) #t)
                     (and (viewport-line-numbers? vp) #t))
       (bv:view-toggle-line-numbers! cv))
     (case (viewport-mode vp)
       [(wrap)
        (bv:view-scroll-to-point! cv (bval:point (viewport-top-line vp)
                                                 (viewport-left-column vp)))]
       [else
        (bv:view-scroll-to-line! cv (viewport-top-line vp))
        (bv:view-scroll-to-column! cv (viewport-left-column vp))])
     (bv:view-set-selections! cv (view-selections pv) #:ensure? #f)
     cv]))

(define (world-view-screen->point world vid row col)
  (define cv (build-view world vid))
  (if (not cv)
      (values #f #f)
      (bv:view-screen-position->point cv row col)))

(define (world-view-screen->point/nearest world vid row col)
  (define cv (build-view world vid))
  (cond
    [(not cv) (values 0 0)]
    [else
     (define-values (line c) (bv:view-screen-position->point cv row col))
     (cond
       [line (values line c)]
       [else
        (define vis (bv:view-visible-range cv))
        (define target-line
          (if (< row 0)
              (bval:point-line (bval:range-start vis))
              (bval:point-line (bval:range-end vis))))
        (define-values (sr _sc)
          (bv:view-point->screen-position cv (bval:point target-line 0)))
        (cond
          [(not sr) (values target-line 0)]
          [else
           (define-values (l2 c2)
             (bv:view-screen-position->point cv sr col))
           (if l2 (values l2 c2) (values target-line 0))])])]))

(define (world-view-point->screen world vid line col)
  (define cv (build-view world vid))
  (cond
    [(not cv) #f]
    [else
     (define-values (r c)
       (bv:view-point->screen-position cv (bval:point line col)))
     (and r (cons r c))]))
