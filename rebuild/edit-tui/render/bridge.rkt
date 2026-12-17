#lang racket

;;; rebuild/edit-tui/render/bridge.rkt —— 纯 world -> core buffer/view/panel/screen 桥
;;;
;;; 语义状态仍是纯 world；渲染 / 输入坐标通过 core buffer/view/panel API 走真实
;;; viewport / view-buffer 路径。这里的 core 对象只是壳内临时物化，不回写 world。

(require (except-in racket/list range)
         "../core/api.rkt"
         "../core/layout/api.rkt"
         "../core/pane/api.rkt"
         "../core/projection/api.rkt"
         "../model/query.rkt"
         "../model/world.rkt"
         "../model/doc.rkt"
         "../model/view.rkt"
         "../model/frame.rkt"
         (prefix-in bc: "../../core/api/buffer.rkt")
         (prefix-in bv: "../../core/api/view.rkt")
         (prefix-in bp: "../../core/api/panel.rkt")
         (prefix-in br: "../../core/api/render.rkt")
         (prefix-in bval: "../../core/api/value.rkt"))

(provide world->core-screen
         world-view->core-view
         world-view-screen->point
         world-view-screen->point/nearest)

(define (row->face-runs line row ln)
  (cond
    [(not (vector? row)) '()]
    [else
     (define n (min (string-length line) (vector-length row)))
     (let loop ([i 0] [acc '()])
       (cond
         [(>= i n) (reverse acc)]
         [(not (vector-ref row i)) (loop (add1 i) acc)]
         [else
          (define f (vector-ref row i))
          (define j
            (let next ([j (add1 i)])
              (if (and (< j n) (equal? (vector-ref row j) f))
                  (next (add1 j))
                  j)))
          (define r (bval:range (bval:point ln i) (bval:point ln j)))
          (loop j (cons (list r f) acc))]))]))

(define (apply-doc-faces! b doc)
  (define lines (doc-lines doc))
  (define rows (doc-faces doc))
  (define runs
    (append*
     (for/list ([line (in-list lines)] [row (in-list rows)] [ln (in-naturals)])
       (row->face-runs line row ln))))
  (when (pair? runs)
    (bc:buffer-face-range-batch! b runs)))

(define (make-core-buffer world did)
  (define doc (q-doc world did))
  (define b (bc:make-buffer (doc-text doc) (doc-name doc)))
  (apply-doc-faces! b doc)
  (when (doc-readonly? doc)
    (bc:buffer-set-readonly-flag! b #t))
  b)

(define (add-core-view buffer pure-view)
  (define vp (view-viewport pure-view))
  (bv:buffer-add-view! buffer
                       (max 1 (viewport-width vp))
                       (max 1 (viewport-height vp))
                       #:mode (viewport-mode vp)
                       #:line-numbers? (viewport-line-numbers? vp)
                       #:selections (view-selections pure-view)))

(define (configure-core-view! cv pure-view)
  (define vp (view-viewport pure-view))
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
  (bv:view-set-selections! cv (view-selections pure-view) #:ensure? #f))

(define (build-core-views world)
  ;; -> (values buffers views)
  (define buffers (hash))
  (define views (hash))
  (for ([pid (in-list (or (q-visible-editor-panes world) '()))])
    (void pid))
  ;; 所有可见 pane（不只 editor）
  (define l (q-layout world))
  (for ([pid (in-list (if l (layout-visible-pane-ids l) '()))])
    (define pane (q-layout-pane world pid))
    (define vid (and pane (pane-active pane)))
    (when (and vid (q-view world vid))
      (define did (q-view-doc-id world vid))
      (when (and did (q-doc world did))
        (define b
          (hash-ref buffers did
                    (lambda ()
                      (define nb (make-core-buffer world did))
                      (set! buffers (hash-set buffers did nb))
                      nb)))
        (define pv (q-view world vid))
        (define cv (add-core-view b pv))
        (set! views (hash-set views vid cv)))))
  (values buffers views))

(define (world->core-screen world)
  (define fr (world-frame world))
  (define l (and fr (frame-layout fr)))
  (define scr (and fr (frame-screen fr)))
  (cond
    [(or (not l) (not scr))
     (br:render-display '() #f 80 24)]
    [else
     (define-values (buffers views) (build-core-views world))
     (define panels
       (layout->render-panels
        l scr
        #:view-object (lambda (vid) (and vid (hash-ref views vid #f)))
        #:focus-pane (frame-focus-pane-id fr)))
     (bp:panels-sync! panels)
     (for ([(vid cv) (in-hash views)])
       (configure-core-view! cv (q-view world vid)))
     (define fvid (q-focus-view-id world))
     (define focus-view (and fvid (hash-ref views fvid #f)))
     (br:render-display panels focus-view (rect-w scr) (rect-h scr))]))

;; 物化单个 view 供输入坐标换算（走 core view viewport / wrap / wide char / gutter）
(define (world-view->core-view world vid)
  (define did (q-view-doc-id world vid))
  (define doc (and did (q-doc world did)))
  (define pv (q-view world vid))
  (cond
    [(or (not doc) (not pv)) #f]
    [else
     (define b (make-core-buffer world did))
     (define cv (add-core-view b pv))
     (define l (q-layout world))
     (define scr (q-screen world))
     (define pid (and l vid (layout-pane-for-view l vid)))
     (define rect (and l scr pid (layout-content-rect l scr pid)))
     (when rect
       (bv:view-resize! cv (max 1 (rect-w rect)) (max 1 (rect-h rect))))
     (configure-core-view! cv pv)
     cv]))

(define (world-view-screen->point world vid row col)
  (define cv (world-view->core-view world vid))
  (if (not cv)
      (values #f #f)
      (bv:view-screen-position->point cv row col)))

(define (world-view-screen->point/nearest world vid row col)
  (define cv (world-view->core-view world vid))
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
