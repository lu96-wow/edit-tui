#lang racket

;;; rebuild/edit-tui/ops/projection.rkt —— UI / derived 投影写、face、doc/view 生命周期（纯）

(require (except-in racket/list range)
         racket/date
         racket/string
         "../core/api.rkt"
         "../core/layout/api.rkt"
         "../core/pane/api.rkt"
         "../core/projection/api.rkt"
         "../model/text.rkt"
         "../model/doc.rkt"
         "../model/view.rkt"
         "../model/store.rkt"
         "../model/frame.rkt"
         "../model/resource.rkt"
         "../model/session.rkt"
         "../model/world.rkt"
         "../model/query.rkt"
         "../plugins/docs-model.rkt")

(provide world-set-view-content!
         world-set-view-cursor!
         world-set-view-lines!
         world-set-view-face-track!
         world-set-view-face-lines!
         world-set-view-anchor-point!
         world-toggle-line-numbers!
         world-set-derived-view-content!
         world-set-derived-view-projection!
         world-set-derived-view-cursor!
         world-create-derived-doc!
         world-create-view-for-doc!
         world-remove-doc!
         world-remove-view!
         world-set-doc-readonly!
         world-sync-status!
         world-sync-errors!
         world-sync-input!
         world-sync-view-sizes!
         world-sync-projections!)

(define (find-doc-by-name w name role)
  (for/first ([did (in-list (q-doc-ids w))]
              #:when (and (eq? (q-doc-role w did) role)
                          (equal? (doc-name (q-doc w did)) name)))
    did))

(define (update-doc w did f)
  (let-values ([(st* doc*) (store-update-doc (world-store w) did f)])
    (values (world-with-store w st*) doc*)))

(define (clamp-views-for-doc w did)
  (define doc (q-doc w did))
  (if (not doc)
      w
      (let ([st*
             (for/fold ([s (world-store w)])
                       ([vid (in-list (store-view-ids-for-doc (world-store w) did))])
               (let-values ([(s* _)
                             (store-update-view s vid (lambda (v) (view-clamp (doc-lines doc) v)))])
                 s*))])
        (world-with-store w st*))))

(define (set-view-selection w vid sels)
  (let-values ([(st* _) (store-update-view (world-store w) vid
                                           (lambda (v) (struct-copy view v [selections sels])))])
    (world-with-store w st*)))

(define (normalize-content-face-row line f)
  (cond
    [(not f) #f]
    [(vector? f) f]
    [(list? f) (list->vector f)]
    [else
     (define n (string-length line))
     (if (zero? n)
         #f
         (make-vector n f))]))

(define (normalize-content-faces lines faces)
  (for/list ([line (in-list lines)] [f (in-list faces)])
    (normalize-content-face-row line f)))

(define (world-set-view-content! w vid lines faces)
  (define did (q-view-doc-id w vid))
  (cond
    [(not did) (values w '())]
    [(not (eq? (q-doc-role w did) 'projection)) (values w '())]
    [else
     (define lines* (if (null? lines) '("") lines))
     (define faces0 (if (> (length faces) (length lines*))
                        (take faces (length lines*))
                        (append faces (make-list (- (length lines*) (length faces)) #f))))
     (define faces* (normalize-content-faces lines* faces0))
     (define-values (w1 ignored-1)
       (update-doc w did (lambda (d) (doc-set-projection-content d lines* faces*))))
     (define w2 (clamp-views-for-doc w1 did))
     (values w2 '())]))

(define (world-set-view-cursor! w vid line #:column [column 0])
  (define did (q-view-doc-id w vid))
  (define doc (and did (q-doc w did)))
  (cond
    [(not doc) (values w '())]
    [else
     (define lines (doc-lines doc))
     (define p (clamp-point lines (point line column)))
     (values (set-view-selection w vid (selections-one (caret p))) '())]))

(define (world-set-view-lines! w vid lines faces line #:column [column 0])
  (define-values (w1 ignored-2) (world-set-view-content! w vid lines faces))
  (world-set-view-cursor! w1 vid line #:column column))

;; face-track : (listof (or/c #f vector/list)) 与 doc 行对齐
(define (normalize-face-rows lines track)
  (for/list ([line (in-list lines)] [r (in-list track)])
    (cond
      [(not r) #f]
      [(vector? r) r]
      [(list? r) (list->vector r)]
      [else #f])))

(define (world-set-view-face-track! w vid face-track
                                    #:key [key #f]
                                    #:base-version [base-version #f])
  (define did (q-view-doc-id w vid))
  (define doc (and did (q-doc w did)))
  (cond
    [(not doc) (values w #f)]
    [(and base-version (not (equal? base-version (doc-version doc)))) (values w #f)]
    [(not (memq (doc-role doc) '(user derived))) (values w #f)]
    [else
     (define rows (normalize-face-rows (doc-lines doc) face-track))
     (define-values (w1 ignored-3)
       (update-doc w did (lambda (d) (faces-set-all d rows))))
     (values w1 #t)]))

(define (world-set-view-face-lines! w vid face-lines
                                     #:key [key #f]
                                     #:base-version [base-version #f])
  (define did (q-view-doc-id w vid))
  (define doc (and did (q-doc w did)))
  (cond
    [(not doc) (values w #f)]
    [(and base-version (not (equal? base-version (doc-version doc)))) (values w #f)]
    [(not (memq (doc-role doc) '(user derived))) (values w #f)]
    [else
     (define doc*
       (for/fold ([d doc]) ([entry (in-list face-lines)])
         (define ln (car entry)) (define row (cdr entry))
         (if (vector? row)
             (faces-set-line d ln row)
             (faces-set-line d ln row))))
     (define-values (w1 ignored-4) (update-doc w did (lambda (_) doc*)))
     (values w1 #t)]))

(define (world-set-view-anchor-point! w vid p)
  (let-values ([(st* _) (store-update-view
                         (world-store w) vid
                         (lambda (v)
                           (define vp (view-viewport v))
                           (struct-copy view v
                                        [viewport (struct-copy viewport vp
                                                               [top-line (point-line p)]
                                                               [left-column (point-column p)])])))])
    (values (world-with-store w st*) '())))

(define (world-toggle-line-numbers! w vid)
  (define did (q-view-doc-id w vid))
  (define doc (and did (q-doc w did)))
  (cond
    [(not doc) (values w #f)]
    [else
     (define on? (not (q-view-line-numbers? w vid)))
     (define (set-ln v)
       (define vp (view-viewport v))
       (struct-copy view v
                    [viewport (struct-copy viewport vp [line-numbers? on?])]))
     (define st* (for/fold ([s (world-store w)])
                           ([x (in-list (store-view-ids-for-doc (world-store w) did))])
                   (let-values ([(s* _) (store-update-view s x set-ln)])
                     s*)))
     (values (world-with-store w st*) on?)]))

(define (world-set-derived-view-content! w vid lines faces
                                         #:base-version [base-version #f])
  (define did (q-view-doc-id w vid))
  (define doc (and did (q-doc w did)))
  (cond
    [(or (not doc) (not (eq? (doc-role doc) 'derived))) (values w #f)]
    [(and base-version (not (equal? base-version (doc-version doc)))) (values w #f)]
    [else
     (define lines* (if (null? lines) '("") lines))
     (define rows (normalize-face-rows lines* faces))
     (define-values (w1 ignored-5)
       (update-doc w did (lambda (d) (doc-set-projection-content d lines* rows))))
     (define w2 (clamp-views-for-doc w1 did))
     (values w2 #t)]))

(define (world-set-derived-view-projection! w vid lines faces
                                             #:base-version [base-version #f])
  (world-set-derived-view-content! w vid lines faces #:base-version base-version))

(define (world-set-derived-view-cursor! w vid line #:column [column 0])
  (define did (q-view-doc-id w vid))
  (define doc (and did (q-doc w did)))
  (cond
    [(or (not doc) (not (eq? (doc-role doc) 'derived))) (values w #f)]
    [else
     (define-values (w1 ignored-6) (world-set-view-cursor! w vid line #:column column))
     (values w1 #t)]))

;;; ════════════════ doc / view 生命周期 ════════════════

(define (world-create-derived-doc! w owner source-doc-id policy name text)
  ;; -> (values world did vid)
  (define st0 (world-store w))
  (define-values (did st1) (store-alloc-doc-id st0))
  (define d0 (make-doc did 'derived name text
                       #:history (make-history 0 #f)
                       #:meta (list (cons 'owner owner)
                                    (cons 'source source-doc-id)
                                    (cons 'policy policy))))
  (define-values (st2 d1) (store-add-doc st1 did d0))
  (define-values (vid st3) (store-alloc-view-id st2))
  (define v0 (make-view vid did))
  (define-values (st4 ignored-7) (store-add-view st3 vid v0))
  (values (world-with-store w st4) did vid))

(define (world-create-view-for-doc! w did)
  (define-values (vid st1) (store-alloc-view-id (world-store w)))
  (define v0 (make-view vid did))
  (define-values (st2 ignored-8) (store-add-view st1 vid v0))
  (values (world-with-store w st2) vid))

(define (world-remove-view! w vid)
  (define st* (store-remove-view (world-store w) vid))
  (world-with-store w st*))

(define (world-remove-doc! w did)
  (define st* (store-remove-doc (world-store w) did))
  (world-with-store w st*))

(define (world-set-doc-readonly! w did flag)
  (define doc (q-doc w did))
  (cond
    [(not doc) (values w #f)]
    [else
     (define-values (w1 ignored-9)
       (update-doc w did (lambda (d) (doc-set-readonly d flag))))
     (values w1 #t)]))

;;; ════════════════ 基础 UI 投影同步 ════════════════

(define (status-line w)
  (define vid (q-focus-view-id w))
  (define line (and vid (q-view-point-line w vid)))
  (define col (and vid (q-view-point-column w vid)))
  (define panes (length (or (q-visible-editor-panes w) '())))
  (define did (and vid (q-view-doc-id w vid)))
  (define r (and did (q-resource-for-doc w did)))
  (define name
    (cond
      [(not r) "[no file]"]
      [else
       (define path (resource-path r))
       (if path
           (resource-display-path (q-workspace-root w) path)
           (resource-name r))]))
  (define dirty?
    (and r (resource-dirty? r (q-doc-version w (resource-doc-id r)))))
  (define pending (q-pending w))
  (define pending-text
    (and (pair? pending)
         (format " [~a]" (string-join (map key->string pending) " "))))
  (define m (q-modal w))
  (define placement (and (pair? m) (eq? (car m) 'placement) "placement"))
  (define flash (q-flash w))
  (define doc-lock?
    (let ([raw (world-plugin-state w 'docs)])
      (define st (and raw (docs-sexpr->state raw)))
      (and st
           (docs-state-effective-locked? st
                                        (eq? (q-focus-pane-kind w) 'editor)
                                        vid did line col))))
  (string-join
   (filter values
           (list name
                 (and dirty? "*")
                 (format "~a:~a" (and line (add1 line)) (and col (add1 col)))
                 (format "panes:~a" panes)
                 (and (q-current-area w) (format "area:~a" (q-current-area w)))
                 placement
                 (and doc-lock? "doc-lock")
                 pending-text
                 (and (positive? (string-length flash)) flash)))
   "  "))

(define (world-sync-status! w)
  (define status-doc (find-doc-by-name w "*status*" 'projection))
  (define status-view (or (and status-doc (for/first ([v (in-list (q-view-ids-for-doc w status-doc))]) v))
                          (and status-doc (car (q-view-ids-for-doc w status-doc)))))
  (cond
    [(not status-view) w]
    [else
     (define-values (w1 ignored-10) (world-set-view-content! w status-view (list (status-line w)) (list 'status-bar)))
     (define-values (w2 ignored-11) (world-set-view-cursor! w1 status-view 0 #:column 0))
     w2]))

(define (severity-tag sev)
  (case sev
    [(error) "ERROR"]
    [(warning) "WARN"]
    [else (string-upcase (symbol->string sev))]))

(define (error-time-string seconds)
  (cond
    [(and (integer? seconds) (>= seconds 0))
     (date->string (seconds->date seconds #f) "~H:~M:~S")]
    [else "00:00:00"]))

(define (context->string ctx)
  (cond
    [(not ctx) #f]
    [(list? ctx) (string-join (map (lambda (x) (format "~a" x)) ctx) " ")]
    [else (format "~a" ctx)]))

(define (errors->lines+faces errors)
  (cond
    [(null? errors)
     (values (list "(no errors)") (list 'error-empty))]
    [else
     (define rows
       (append*
        (for/list ([e (in-list (reverse errors))])
          (define tm (list-ref e 1))
          (define sev (list-ref e 2))
          (define src (list-ref e 3))
          (define owner (list-ref e 4))
          (define ctx (list-ref e 5))
          (define msg (list-ref e 6))
          (define ctxs (context->string ctx))
          (define prefix
            (string-join
             (filter values
                     (list (error-time-string tm)
                           (format "[~a]" (severity-tag sev))
                           (format "~a" src)
                           (and owner (format "~a" owner))
                           (and ctxs
                                (not (string=? ctxs ""))
                                ctxs)))
             " "))
          (define face (if (eq? sev 'warning) 'error-warning 'error-error))
          (define msg-lines (string-split msg "\n" #:trim? #f))
          (cond
            [(null? msg-lines)
             (list (cons (format "~a: (no message)" prefix) face))]
            [else
             (cons (cons (format "~a: ~a" prefix (car msg-lines)) face)
                   (for/list ([line (in-list (cdr msg-lines))])
                     (cons (string-append "    " line) face)))]))))
     (values (map car rows) (map cdr rows))]))

(define (world-sync-errors! w)
  (define did (find-doc-by-name w "*errors*" 'projection))
  (define vid (or (and did (for/first ([v (in-list (q-view-ids-for-doc w did))]) v))
                  (and did (car (q-view-ids-for-doc w did)))))
  (cond
    [(not vid) w]
    [else
     (define-values (lines faces) (errors->lines+faces (q-errors w)))
     (define-values (w1 ignored-12) (world-set-view-content! w vid lines faces))
     (define-values (w2 ignored-13) (world-set-view-cursor! w1 vid 0 #:column 0))
     w2]))

(define (world-sync-input! w)
  (define in (q-input w))
  (define seed (q-input-seed w))
  (define did (find-doc-by-name w "*input*" 'projection))
  (define vid (or (and did (for/first ([v (in-list (q-view-ids-for-doc w did))]) v))
                  (and did (car (q-view-ids-for-doc w did)))))
  (cond
    [(not vid) w]
    [(not (and seed (input-state-active? seed))) w]
    [else
     (define prefix (input-state-prompt seed))
     (define text (string-append prefix (input-state-text seed)))
     (define cursor (+ (string-length prefix) (input-state-cursor seed)))
     (define n (string-length text))
     (define plen (string-length prefix))
     ;; prompt prefix 使用 input-prompt face；可编辑文本使用 input face。
     (define faces
       (list (for/vector ([i (in-range n)])
               (if (< i plen) 'input-prompt 'input))))
     (define-values (w1 ignored-14) (world-set-view-content! w vid (list text) faces))
     (define-values (w2 ignored-15) (world-set-view-cursor! w1 vid 0 #:column cursor))
     w2]))

(define (world-sync-view-sizes! w)
  (define l (q-layout w))
  (define scr (q-screen w))
  (cond
    [(or (not l) (not scr)) w]
    [else
     (define st0 (world-store w))
     (define st*
       (for/fold ([st st0])
                 ([pid (in-list (layout-visible-pane-ids l))])
         (define pane (layout-pane l pid))
         (define vid (and pane (pane-active pane)))
         (define rect (and vid (layout-content-rect l scr pid)))
         (cond
           [(not rect) st]
           [else
            (define w* (max 1 (rect-w rect)))
            (define h* (max 1 (rect-h rect)))
            (define-values (st1 _)
              (store-update-view
               st vid
               (lambda (v)
                 (define vp (view-viewport v))
                 (if (and (= w* (viewport-width vp))
                          (= h* (viewport-height vp)))
                     v
                     (struct-copy view v
                                  [viewport (struct-copy viewport vp
                                                         [width w*] [height h*])])))))
            st1])))
     (world-with-store w st*)]))

(define (world-sync-projections! w)
  (world-sync-view-sizes!
   (world-sync-input! (world-sync-errors! (world-sync-status! w)))))
