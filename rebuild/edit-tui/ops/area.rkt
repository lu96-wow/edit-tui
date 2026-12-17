#lang racket

;;; rebuild/edit-tui/ops/area.rkt —— 多编辑区 frame / area checkout / switch（纯）

(require (except-in racket/list range)
         "../core/api.rkt"
         "../core/layout/api.rkt"
         "../core/pane/api.rkt"
         "../core/focus/api.rkt"
         "../model/frame.rkt"
         "../model/session.rkt"
         "../model/world.rkt"
         "../model/query.rkt")

(provide area-slot-for-editor
         area-editor-pane-id
         make-empty-editor-area
         frame-area-pane-count
         area-world-switch)

(define (node-pane-ids n)
  (cond
    [(not n) '()]
    [(leaf? n) (list (leaf-pane-id n))]
    [else (append (node-pane-ids (split-left n))
                  (node-pane-ids (split-right n)))]))

(define (node-pane-count n)
  (cond
    [(not n) 0]
    [(leaf? n) 1]
    [else (+ (node-pane-count (split-left n))
             (node-pane-count (split-right n)))]))

(define (first-leaf-pane-id n)
  (cond
    [(not n) #f]
    [(leaf? n) (leaf-pane-id n)]
    [else (or (first-leaf-pane-id (split-left n))
              (first-leaf-pane-id (split-right n)))]))

(define (area-slot-for-editor layout editor-pid)
  (define root (and layout (layout-root layout)))
  (cond
    [(not root) #f]
    [(and (leaf? root) (equal? (leaf-pane-id root) editor-pid))
     (area-slot #f 'root)]
    [else
     (define-values (parent side) (find-parent-split root editor-pid))
     (and parent (area-slot (split-id parent) side))]))

(define (area-slot-child layout slot)
  (define root (and layout (layout-root layout)))
  (cond
    [(or (not root) (not slot)) #f]
    [(not (area-slot-parent-id slot)) root]
    [else
     (define parent (find-split root (area-slot-parent-id slot)))
     (cond
       [(not parent) #f]
       [(eq? (area-slot-side slot) 'left) (split-left parent)]
       [(eq? (area-slot-side slot) 'right) (split-right parent)]
       [else #f])]))

(define (area-slot-replace-child frame slot child)
  (define root (and frame (layout-root frame)))
  (cond
    [(or (not root) (not slot)) (values #f #f)]
    [(not (area-slot-parent-id slot)) (values child #t)]
    [else
     (define parent-id (area-slot-parent-id slot))
     (define side (area-slot-side slot))
     (define-values (root* changed?)
       (update-split root parent-id
                     (lambda (s)
                       (case side
                         [(left) (struct-copy split s [left child])]
                         [(right) (struct-copy split s [right child])]
                         [else (error 'area-slot-replace-child "bad side")]))))
     (values root* changed?)]))

(define (area-editor-pane-id area-id)
  (if (equal? area-id 1)
      'editor
      (string->symbol (format "area-~a-editor" area-id))))

(define (make-empty-editor-area area-id next-split-id)
  (define pid (area-editor-pane-id area-id))
  (define pane (make-empty-editor-pane pid #:borders '(up down left right)))
  (editor-area (make-layout #:root (make-leaf pid)
                            #:panes (hash pid pane)
                            #:focus pid
                            #:next-split-id next-split-id)
               pid))

(define (editor-area-from-frame frame slot focus)
  (define root (area-slot-child (frame-layout frame) slot))
  (cond
    [(not root) #f]
    [else
     (define pids (node-pane-ids root))
     (define panes
       (for/hash ([pid (in-list pids)])
         (values pid (layout-pane (frame-layout frame) pid))))
     (define efocus (if (and focus (memv focus pids)) focus (car pids)))
     (editor-area
      (make-layout #:root root #:panes panes #:focus efocus
                   #:next-split-id (layout-next-split-id (frame-layout frame)))
      efocus)]))

(define (frame-area-pane-count w area-id)
  (define fr (world-frame w))
  (cond
    [(equal? area-id (frame-current-area fr))
     (define slot (frame-area-slot fr))
     (define frame-layout* (frame-layout fr))
     (cond
       [(not frame-layout*) 0]
       [slot (node-pane-count (area-slot-child frame-layout* slot))]
       [else (length (layout-pane-ids frame-layout*))])]
    [else
     (define a (hash-ref (frame-areas fr) area-id #f))
     (if a (node-pane-count (layout-root (editor-area-layout a))) 0)]))

(define (focus-valid? config layout id)
  (define p (and layout id (layout-pane layout id)))
  (and p
       (pane-visible? p)
       (config-pane-focusable? config (pane-kind p))))

(define (restore-focus config layout saved-focus area)
  (cond
    [(focus-valid? config layout saved-focus) saved-focus]
    [else
     (or (and area (first-leaf-pane-id (layout-root (editor-area-layout area))))
         (and layout (first-leaf-pane-id (layout-root layout))))]))

(define (clear-area-transients w)
  (define s (world-session w))
  (define s* (session-with-pointer (session-clear-pending s) #f))
  (world-with-session w s*))

(define (area-world-switch w target-id)
  ;; -> (values world effects)
  (define fr (world-frame w))
  (cond
    [(not fr) (values w '())]
    [(equal? target-id (frame-current-area fr)) (values w '())]
    [else
     (define current-id (frame-current-area fr))
     (define slot (frame-area-slot fr))
     (define frame-layout* (frame-layout fr))
     (cond
       [(or (not current-id) (not slot) (not frame-layout*))
        (values w '())]
       [else
        (define current-area (editor-area-from-frame fr slot (layout-focus frame-layout*)))
        (define current-pids (node-pane-ids (layout-root (editor-area-layout current-area))))
        (define old-areas (frame-areas fr))
        (define target-area
          (or (hash-ref old-areas target-id #f)
              (make-empty-editor-area target-id (layout-next-split-id frame-layout*))))
        (define target-layout (editor-area-layout target-area))
        (define target-root (layout-root target-layout))
        (cond
          [(not current-area) (values w '())]
          [(not target-root) (values w '())]
          [else
           (define-values (new-root ok?)
             (area-slot-replace-child frame-layout* slot target-root))
           (cond
             [(not ok?) (values w '())]
             [else
              (define chrome-panes
                (for/hash ([pid (in-list (layout-pane-ids frame-layout*))]
                           #:unless (memv pid current-pids))
                  (values pid (layout-pane frame-layout* pid))))
              (define new-panes
                (for/fold ([h chrome-panes])
                          ([pid (in-list (layout-pane-ids target-layout))])
                  (hash-set h pid (layout-pane target-layout pid))))
              (define frame-new
                (make-layout #:root new-root
                             #:panes new-panes
                             #:focus (layout-focus frame-layout*)
                             #:next-split-id (layout-next-split-id target-layout)))
              (define new-focus
                (restore-focus (frame-layout-config fr) frame-new
                               (editor-area-focus target-area) target-area))
              (define frame-final (layout-set-focus frame-new new-focus))
              (define new-areas
                (hash-set (if (hash-has-key? old-areas target-id)
                              (hash-remove old-areas target-id)
                              old-areas)
                          current-id current-area))
              (define fr* (frame-set-layout
                           (frame-set-areas
                            (frame-set-current-area fr target-id)
                            new-areas)
                           frame-final))
              (values (clear-area-transients (world-with-frame w fr*)) '())])])])]))
