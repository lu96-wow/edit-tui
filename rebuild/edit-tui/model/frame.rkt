#lang racket

;;; rebuild/edit-tui/model/frame.rkt —— 布局 / 多编辑区 frame（纯值）

(require "../core/api.rkt"
         "../core/layout/api.rkt"
         "../core/focus/api.rkt"
         "../core/pane/api.rkt"
         "../core/projection/api.rkt")

(provide (struct-out area-slot)
         (struct-out editor-area)
         (struct-out view-location)
         (struct-out frame)
         make-frame
         frame-pane
         frame-focus-pane
         frame-focus-pane-id
         frame-focus-pane-kind
         frame-focus-view-id
         frame-visible-editor-panes
         frame-set-layout
         frame-set-screen
         frame-set-view-scopes
         frame-set-next-pane-id
         frame-set-current-area
         frame-set-areas
         frame-set-area-slot
         frame-pane-for-view
         frame-view-location
         frame-view-in-current-area?
         frame-pane-visible?
         frame-focus-content-rect
         frame-apply-layout-op
         frame-cycle-active-view
         frame-toggle-pane)

(struct area-slot (parent-id side) #:transparent)
(struct editor-area (layout focus) #:transparent)
(struct view-location (area-id pane-id) #:transparent)

(struct frame
  (layout areas current-area area-slot layout-config
          view-scopes screen next-pane-id)
  #:transparent)

(define (make-frame #:layout layout
                    #:areas [areas (hash)]
                    #:current-area [current-area 1]
                    #:area-slot [area-slot #f]
                    #:layout-config layout-config
                    #:view-scopes [view-scopes (hash)]
                    #:screen [screen (rect 0 0 80 24)]
                    #:next-pane-id [next-pane-id 100])
  (frame layout areas current-area area-slot layout-config
         view-scopes screen next-pane-id))

(define (frame-pane f pid)
  (and (frame-layout f) (layout-pane (frame-layout f) pid)))

(define (frame-focus-pane-id f)
  (and (frame-layout f) (layout-focus (frame-layout f))))

(define (frame-focus-pane f)
  (define pid (frame-focus-pane-id f))
  (and pid (frame-pane f pid)))

(define (frame-focus-pane-kind f)
  (define p (frame-focus-pane f))
  (and p (pane-kind p)))

(define (frame-focus-view-id f)
  (define p (frame-focus-pane f))
  (and p (pane-active p)))

(define (frame-visible-editor-panes f)
  (define l (frame-layout f))
  (and l
       (for/list ([pid (in-list (layout-visible-pane-ids l))]
                  #:when (eq? (pane-kind (layout-pane l pid)) 'editor))
         pid)))

(define (frame-set-layout f l) (struct-copy frame f [layout l]))
(define (frame-set-screen f r) (struct-copy frame f [screen r]))
(define (frame-set-view-scopes f h) (struct-copy frame f [view-scopes h]))
(define (frame-set-next-pane-id f n) (struct-copy frame f [next-pane-id n]))
(define (frame-set-current-area f a) (struct-copy frame f [current-area a]))
(define (frame-set-areas f a) (struct-copy frame f [areas a]))
(define (frame-set-area-slot f s) (struct-copy frame f [area-slot s]))

(define (frame-pane-for-view f vid)
  (define l (frame-layout f))
  (and l vid (layout-pane-for-view l vid)))

(define (frame-view-in-current-area? f vid)
  (and (frame-pane-for-view f vid) #t))

(define (frame-view-location f vid)
  (define current (frame-current-area f))
  (define pid (frame-pane-for-view f vid))
  (cond
    [pid (view-location current pid)]
    [else
     (for/or ([(aid area) (in-hash (frame-areas f))])
       (define apid (layout-pane-for-view (editor-area-layout area) vid))
       (and apid (view-location aid apid)))]))

(define (frame-pane-visible? f pid)
  (define l (frame-layout f))
  (and l pid (layout-pane-visible? l pid)))

(define (frame-focus-content-rect f)
  (define l (frame-layout f))
  (define area (frame-screen f))
  (define pid (frame-focus-pane-id f))
  (and l area pid (layout-content-rect l area pid)))

;; 在当前 frame 上执行纯 layout 变换；f : layout -> (values layout' ok?)
(define (frame-apply-layout-op f op)
  (define l (frame-layout f))
  (cond
    [(not l) (values f #f)]
    [else
     (define-values (l* ok?) (op l))
     (if ok? (values (frame-set-layout f l*) #t) (values f #f))]))

(define (frame-cycle-active-view f step)
  (define pid (frame-focus-pane-id f))
  (cond
    [(not pid) (values f #f)]
    [else
     (frame-apply-layout-op
      f (lambda (l)
          (define-values (l* ok?) (layout-pane-cycle-active-view l pid step))
          (values l* ok?)))]))

(define (frame-toggle-pane f pid)
  (define l (frame-layout f))
  (define area (frame-screen f))
  (cond
    [(or (not l) (not area) (not pid)) (values f #f)]
    [else
     (define visible? (layout-pane-visible? l pid))
     (define-values (l* ok?)
       (if visible?
           (layout-pane-hide l area pid #:config (frame-layout-config f))
           (layout-pane-show l area pid #:config (frame-layout-config f))))
     (if ok? (values (frame-set-layout f l*) #t) (values f #f))]))
