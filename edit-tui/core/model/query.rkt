#lang racket

;;; edit-tui/model/query.rkt —— world 只读查询（纯）

(require (except-in racket/list range)
         "../api.rkt"
         "../layout/api.rkt"
         "../pane/api.rkt"
         "./text.rkt"
         "./doc.rkt"
         "./view.rkt"
         "./store.rkt"
         "./resource.rkt"
         "./display.rkt"
         "./frame.rkt"
         "./session.rkt"
         "./world.rkt")

(provide q-doc q-view q-store
         q-view-doc-id q-view-role q-view-kind
         q-doc-lines q-doc-line q-doc-text q-doc-version q-doc-content-version q-doc-face-version q-doc-face-key q-doc-role q-doc-kind q-doc-readonly?
         q-doc-owner q-doc-source q-doc-edit-policy q-doc-meta
         q-view-text q-view-lines
         q-view-point q-view-point-line q-view-point-column
         q-view-primary-range q-view-range-text q-view-selections
         q-view-width q-view-height q-view-line-numbers?
         q-view-face-at
         q-view-ids-for-doc q-doc-ids q-user-doc-ids q-projection-doc-ids
         q-derived-doc-ids q-view-ids q-user-view-ids q-projection-view-ids
         q-resource-for-doc q-resource-for-view q-doc-mode
         q-displays q-display q-display-id q-display-find q-display-find-by-id
         q-display-by-doc q-display-doc-id q-display-view-id
         q-display-id-for q-display-doc-id-for q-display-view-id-for
         q-display-role
         q-display-policy q-display-owner q-display-key q-display-name
         q-layout-pane q-focus-pane q-focus-pane-id q-focus-pane-kind q-focus-view-id
         q-focus-view q-visible-editor-panes q-content-rect
         q-resources q-workspace-root q-layout q-screen q-layout-config q-view-scopes
         q-current-area q-areas q-area-slot
         q-view-location q-view-in-current-area?
         q-pending q-flash q-modal q-input q-input-seed q-pointer
         q-find q-jobs q-errors q-async? q-quit? q-save-session? q-plugin-state
         q-open-texts open-texts->hash q-workspace q-sources)

(define (q-store w) (world-store w))
(define (q-doc w did) (store-doc (world-store w) did))
(define (q-view w vid) (store-view (world-store w) vid))

(define (q-view-doc-id w vid)
  (define v (q-view w vid))
  (and v (view-doc v)))
(define (q-view-role w vid)
  (define did (q-view-doc-id w vid))
  (and did (let ([d (q-doc w did)]) (and d (doc-role d)))))
(define q-view-kind q-view-role)

(define (q-doc-lines w did)
  (define d (q-doc w did))
  (and d (doc-lines d)))
(define (q-doc-line w did n)
  (define d (q-doc w did))
  (and d (doc-line d n)))
(define (q-doc-text w did)
  (define d (q-doc w did))
  (and d (doc-text d)))
(define (q-doc-version w did)
  (define d (q-doc w did))
  (and d (doc-version d)))
(define (q-doc-content-version w did)
  (define d (q-doc w did))
  (and d (doc-content-version d)))
(define (q-doc-face-version w did)
  (define d (q-doc w did))
  (and d (doc-face-version d)))

(define (q-doc-face-key w did)
  (define d (q-doc w did))
  (and d (doc-face-key d)))
(define (q-doc-role w did)
  (define d (q-doc w did))
  (and d (doc-role d)))
(define q-doc-kind q-doc-role)
(define (q-doc-readonly? w did)
  (define d (q-doc w did))
  (and d (doc-readonly? d)))
(define (q-doc-owner w did)
  (define d (q-doc w did))
  (and d (doc-meta-ref d 'owner)))
(define (q-doc-source w did)
  (define d (q-doc w did))
  (and d (doc-meta-ref d 'source)))
(define (q-doc-edit-policy w did)
  (define d (q-doc w did))
  (and d (doc-meta-ref d 'policy 'intent)))
(define (q-doc-meta w did key [default #f])
  (define d (q-doc w did))
  (if d (doc-meta-ref d key default) default))

(define (q-view-text w vid)
  (q-doc-text w (q-view-doc-id w vid)))
(define (q-view-lines w vid)
  (q-doc-lines w (q-view-doc-id w vid)))
(define (q-view-point w vid)
  (define v (q-view w vid))
  (and v (view-point v)))
(define (q-view-point-line w vid)
  (define p (q-view-point w vid))
  (and p (point-line p)))
(define (q-view-point-column w vid)
  (define p (q-view-point w vid))
  (and p (point-column p)))
(define (q-view-primary-range w vid)
  (define v (q-view w vid))
  (and v (view-primary-range v)))
(define (q-view-range-text w vid r)
  (define t (q-view-text w vid))
  (and t (range-text (lines-of t) r)))
(define (q-view-selections w vid)
  (define v (q-view w vid))
  (and v (view-selections v)))
(define (q-view-width w vid)
  (define v (q-view w vid))
  (and v (viewport-width (view-viewport v))))
(define (q-view-height w vid)
  (define v (q-view w vid))
  (and v (viewport-height (view-viewport v))))
(define (q-view-line-numbers? w vid)
  (define v (q-view w vid))
  (and v (viewport-line-numbers? (view-viewport v)) #t))
(define (q-view-face-at w vid line col)
  (define did (q-view-doc-id w vid))
  (and did (face-at (q-doc w did) line col)))

(define (q-view-ids-for-doc w did)
  (store-view-ids-for-doc (world-store w) did))
(define (q-doc-ids w)
  (store-doc-ids (world-store w)))
(define (q-docs-by-role w role)
  (for/list ([did (in-list (q-doc-ids w))]
             #:when (eq? (q-doc-role w did) role))
    did))
(define (q-user-doc-ids w) (q-docs-by-role w 'user))
(define (q-projection-doc-ids w) (q-docs-by-role w 'projection))
(define (q-derived-doc-ids w) (q-docs-by-role w 'derived))
(define (q-view-ids w) (store-view-ids (world-store w)))
(define (q-views-by-role w role)
  (for/list ([vid (in-list (q-view-ids w))]
             #:when (eq? (q-view-role w vid) role))
    vid))
(define (q-user-view-ids w) (q-views-by-role w 'user))
(define (q-projection-view-ids w) (q-views-by-role w 'projection))

(define (q-displays w) (world-displays w))
(define (q-display-id w id)
  (displays-find-by-id (world-displays w) id))
(define q-display q-display-id)
(define (q-display-find w owner key)
  (displays-find (world-displays w) owner key))
(define (q-display-find-by-id w id)
  (displays-find-by-id (world-displays w) id))
(define (q-display-by-doc w did)
  (displays-find-by-doc (world-displays w) did))
(define (q-display-doc-id w id)
  (define d (q-display-id w id))
  (and d (display-resource-doc-id d)))
(define (q-display-id-for w owner key)
  (define d (q-display-find w owner key))
  (and d (display-resource-id d)))
(define (q-display-doc-id-for w owner key)
  (define d (q-display-find w owner key))
  (and d (display-resource-doc-id d)))
(define (q-display-view-id-for w owner key)
  (define d (q-display-find w owner key))
  (and d (display-resource-view-id d)))
(define (q-display-view-id w id)
  (define d (q-display-id w id))
  (and d (display-resource-view-id d)))
(define (q-display-role w id)
  (define d (q-display-id w id))
  (and d (display-resource-role d)))
(define (q-display-policy w id)
  (define d (q-display-id w id))
  (and d (display-resource-policy d)))
(define (q-display-owner w id)
  (define d (q-display-id w id))
  (and d (display-resource-owner d)))
(define (q-display-key w id)
  (define d (q-display-id w id))
  (and d (display-resource-key d)))
(define (q-display-name w id)
  (define d (q-display-id w id))
  (and d (display-resource-name d)))

(define (q-resource-for-doc w did)
  (and did (resources-find-doc (world-resources w) did)))
(define (q-resource-for-view w vid)
  (q-resource-for-doc w (q-view-doc-id w vid)))
(define (q-doc-mode w did)
  (define r (q-resource-for-doc w did))
  (and r (resource-mode r)))

;; frame 查询
(define (q-resources w) (world-resources w))
(define (q-workspace-root w) (world-workspace-root w))
(define (q-current-area w) (and (world-frame w) (frame-current-area (world-frame w))))
(define (q-areas w) (and (world-frame w) (frame-areas (world-frame w))))
(define (q-area-slot w) (and (world-frame w) (frame-area-slot (world-frame w))))
(define (q-view-location w vid)
  (and vid (world-frame w) (frame-view-location (world-frame w) vid)))
(define (q-view-in-current-area? w vid)
  (and vid (world-frame w)
       (frame-view-in-current-area? (world-frame w) vid) #t))
(define (q-layout w) (and (world-frame w) (frame-layout (world-frame w))))
(define (q-screen w) (and (world-frame w) (frame-screen (world-frame w))))
(define (q-layout-config w) (and (world-frame w) (frame-layout-config (world-frame w))))
(define (q-view-scopes w) (and (world-frame w) (frame-view-scopes (world-frame w))))
(define (q-layout-pane w pid)
  (define l (q-layout w))
  (and l pid (layout-pane l pid)))
(define (q-focus-pane-id w) (and (world-frame w) (frame-focus-pane-id (world-frame w))))
(define (q-focus-pane w) (and (world-frame w) (frame-focus-pane (world-frame w))))
(define (q-focus-pane-kind w) (and (q-focus-pane w) (pane-kind (q-focus-pane w))))
(define (q-focus-view-id w) (and (q-focus-pane w) (pane-active (q-focus-pane w))))
(define (q-focus-view w)
  (define vid (q-focus-view-id w))
  (and vid (q-view w vid)))
(define (q-visible-editor-panes w)
  (and (world-frame w) (frame-visible-editor-panes (world-frame w))))
(define (q-content-rect w)
  (and (world-frame w) (frame-focus-content-rect (world-frame w))))

;; session 查询
(define (q-pending w) (session-pending (world-session w)))
(define (q-flash w) (session-flash (world-session w)))
(define (q-modal w) (session-modal (world-session w)))
(define (q-input w) (session-active-input (world-session w)))
(define (q-input-seed w) (session-input-seed (world-session w)))
(define (q-pointer w) (session-pointer (world-session w)))
(define (q-find w) (session-find (world-session w)))
(define (q-jobs w) (session-jobs (world-session w)))
(define (q-errors w) (world-errors w))
(define (q-async? w) (session-async? (world-session w)))
(define (q-quit? w) (session-quit? (world-session w)))
(define (q-save-session? w) (session-save-session? (world-session w)))

(define (q-plugin-state w id)
  (world-plugin-state w id))

;; 排序 alist：((path . text) ...)，纯 S-expr，可直接进 job payload。
(define (q-open-texts w)
  (sort
   (for/list ([r (in-list (resources-list (world-resources w)))]
              #:do [(define p (resource-path r))
                    (define text (and p (q-doc-text w (resource-doc-id r))))]
              #:when (and p text))
     (cons (resource-normalize-path p) text))
   string<?
   #:key car))

;; 语言层 API 仍接受 hash；边界把 alist / hash 统一成 hash 再传入纯计算。
(define (open-texts->hash x)
  (cond
    [(hash? x) x]
    [(list? x)
     (for/hash ([kv (in-list x)] #:when (and (pair? kv) (string? (car kv)) (string? (cdr kv))))
       (values (car kv) (cdr kv)))]
    [else (hash)]))

(define (q-workspace w)
  (derived-workspace (world-derived w)))
(define (q-sources w)
  (derived-sources (world-derived w)))
