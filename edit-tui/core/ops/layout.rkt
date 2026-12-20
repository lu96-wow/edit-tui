#lang racket

;;; edit-tui/ops/layout.rkt —— 纯布局 / pane / view 挂载操作

(require (except-in racket/list range)
         "../api.rkt"
         "../layout/api.rkt"
         "../pane/api.rkt"
         "../focus/api.rkt"
         "../projection/api.rkt"
         "../model/frame.rkt"
         "../model/view.rkt"
         "../model/store.rkt"
         "../model/resource.rkt"
         "../model/session.rkt"
         "../model/world.rkt"
         "../model/query.rkt"
         "./area.rkt"
         "./hook.rkt"
         "../../rebuild/messages/plugin.rkt")

(provide (struct-out layout-context)
         world-split!
         world-close!
         world-focus!
         world-resize!
         world-cycle-editor-view!
         world-toggle-pane!
         world-pane-visible?
         world-detach-view!
         world-attach-view-as-tab!
         world-attach-view-in-new-split!
         world-focus-view-if-attached!
         world-create-view-for-resource!
         world-delete-view!
         world-cycle-sidebar-view!
         world-toggle-sidebar!
         world-switch-area
         world-set-frame-layout
         world-cleanup-empty-panes!)

(define (flash w text)
  (values (world-with-session w (session-with-flash (world-session w) text)) '()))

(struct layout-context (action from-pane to-pane dir result) #:transparent)

(define (set-layout w l)
  (define fr (world-frame w))
  (world-with-frame w (frame-set-layout fr l)))

(define (world-set-frame-layout w l) (set-layout w l))

(define (pane-layout l pid)
  (and l pid (layout-pane l pid)))

(define (world-split! caps w dir)
  (define l0 (q-layout w))
  (define from (and l0 (layout-focus l0)))
  (define p (and from (pane-layout l0 from)))
  (cond
    [(not l0) (flash w (tr caps 'core.flash.split-no-layout))]
    [(not p) (flash w (tr caps 'core.flash.split-no-focused-pane))]
    [(not (eq? (pane-kind p) 'editor)) (flash w (tr caps 'core.flash.split-not-editor))]
    [else
     (define ctx0 (layout-context 'split from #f dir #f))
     (define-values (w1 ctx1 fx1 allow?)
       (run-before-hooks caps w 'layout-split ctx0))
     (cond
       [(not allow?) (values w1 fx1)]
       [else
        (define l (q-layout w1))
        (define fr (world-frame w1))
        (define new-pid (frame-next-pane-id fr))
        (define-values (l* ok?)
          (layout-split l from dir new-pid #:config (frame-layout-config fr)))
        (cond
          [(not ok?)
           (define-values (wf fxf) (flash w1 (tr caps 'core.flash.split-failed)))
           (values wf (append fx1 fxf))]
          [else
           (define l** (layout-set-focus l* new-pid))
           (define fr* (frame-set-next-pane-id (frame-set-layout fr l**) (add1 new-pid)))
           (define w2 (world-with-frame w1 fr*))
           (define ctx2
             (struct-copy layout-context ctx1
                          [to-pane new-pid] [result l**]))
           (define-values (w3 fx3)
             (run-after-hooks caps w2 'layout-split ctx2))
           (values w3 (append fx1 fx3))])])]))

(define (world-close! caps w)
  (define l0 (q-layout w))
  (define from (and l0 (layout-focus l0)))
  (define p (and from (pane-layout l0 from)))
  (define editors0 (or (q-visible-editor-panes w) '()))
  (cond
    [(not l0) (flash w (tr caps 'core.flash.close-no-layout))]
    [(not p) (flash w (tr caps 'core.flash.close-no-focused-pane))]
    [(not (eq? (pane-kind p) 'editor)) (flash w (tr caps 'core.flash.close-not-editor))]
    [else
     (define ctx0 (layout-context 'close from #f #f #f))
     (define-values (w1 ctx1 fx1 allow?)
       (run-before-hooks caps w 'layout-close ctx0))
     (cond
       [(not allow?) (values w1 fx1)]
       [else
        (define l (q-layout w1))
        (define fr (world-frame w1))
        (define editors (or (q-visible-editor-panes w1) editors0))
        (define last? (<= (length editors) 1))
        (define-values (l* ok?)
          (if last?
              (layout-pane-clear-content l from)
              (layout-pane-remove l from #:config (frame-layout-config fr))))
        (cond
          [(not ok?)
           (define-values (wf fxf) (flash w1 (tr caps 'core.flash.close-failed)))
           (values wf (append fx1 fxf))]
          [else
           (define w2 (world-with-frame w1 (frame-set-layout fr l*)))
           (define ctx2 (struct-copy layout-context ctx1 [result l*]))
           (define-values (w3 fx3)
             (run-after-hooks caps w2 'layout-close ctx2))
           (values w3 (append fx1 fx3))])])]))

(define (world-focus! caps w dir)
  (define l0 (q-layout w))
  (define area (q-screen w))
  (define fr (world-frame w))
  (define from (and l0 (layout-focus l0)))
  (cond
    [(or (not l0) (not area)) (flash w (tr caps 'core.flash.focus-no-layout))]
    [else
     (define to (layout-focus-neighbor l0 area (frame-layout-config fr) from dir))
     (cond
       [(not to) (flash w (tr caps 'core.flash.no-focus-neighbor))]
       [else
        (define ctx0 (layout-context 'focus from to dir #f))
        (define-values (w1 ctx1 fx1 allow?)
          (run-before-hooks caps w 'layout-focus ctx0))
        (cond
          [(not allow?) (values w1 fx1)]
          [else
           (define l1 (q-layout w1))
           (define fr1 (world-frame w1))
           (define l* (layout-set-focus l1 (or (and ctx1 (layout-context-to-pane ctx1)) to)))
           (define w2 (world-with-frame w1 (frame-set-layout fr1 l*)))
           (define ctx2 (struct-copy layout-context ctx1 [result l*]))
           (define-values (w3 fx3)
             (run-after-hooks caps w2 'layout-focus ctx2))
           (values w3 (append fx1 fx3))])])]))

(define (world-resize! caps w dir)
  (define l (q-layout w))
  (define area (q-screen w))
  (define fr (world-frame w))
  (define pid (and l (layout-focus l)))
  (cond
    [(or (not l) (not area) (not pid)) (flash w (tr caps 'core.flash.resize-no-pane))]
    [else
     (define-values (l* ok?)
       (layout-pane-resize l area pid dir #:config (frame-layout-config fr)))
     (if ok?
         (values (world-with-frame w (frame-set-layout fr l*)) '())
         (flash w (tr caps 'core.flash.resize-no-split)))]))

(define (world-cycle-editor-view! caps w [step 1])
  (define fr (world-frame w))
  (cond
    [(not (eq? (frame-focus-pane-kind fr) 'editor)) (flash w (tr caps 'core.flash.tab-not-editor))]
    [else
     (define-values (fr* ok?) (frame-cycle-active-view fr step))
     (if ok?
         (values (world-with-frame w fr*) '())
         (flash w (tr caps 'core.flash.tab-no-views)))]))

(define (world-pane-visible? w pid)
  (frame-pane-visible? (world-frame w) pid))

(define (world-toggle-pane! caps w pid)
  (define-values (fr* ok?) (frame-toggle-pane (world-frame w) pid))
  (if ok?
      (values (world-with-frame w fr*) '())
      (flash w (tr caps 'core.flash.pane-toggle-failed))))

;;; ════════════════ view 挂载 ════════════════

(define (pane-without-view p vid)
  (define views (for/list ([v (in-list (pane-views p))]
                           #:unless (equal? v vid))
                  v))
  (define active
    (cond
      [(not (equal? (pane-active p) vid)) (pane-active p)]
      [(pair? views) (car views)]
      [else #f]))
  (pane-set-views p views active))

(define (layout-without-view l vid)
  (for/fold ([l l]) ([pid (in-list (layout-pane-ids l))])
    (define p (layout-pane l pid))
    (if (and p (memv vid (pane-views p)))
        (let-values ([(l* _) (layout-pane-update l pid
                                                   (lambda (p*) (pane-without-view p* vid)))])
          l*)
        l)))

(define (world-detach-view! w vid)
  (define fr (world-frame w))
  (define l (frame-layout fr))
  (define l* (if (and l (frame-view-in-current-area? fr vid))
                 (layout-without-view l vid)
                 l))
  (define areas*
    (for/fold ([h (frame-areas fr)]) ([(aid a) (in-hash (frame-areas fr))])
      (define al (editor-area-layout a))
      (define al* (if (and al (layout-pane-for-view al vid))
                      (layout-without-view al vid)
                      al))
      (hash-set h aid (if (eq? al al*) a
                          (struct-copy editor-area a [layout al*])))))
  (world-with-frame w (frame-set-layout (frame-set-areas fr areas*) l*)))

;; locations 来自 frame-view-location；清理其中已经变空的 editor pane。
;; 当前 area 最后一个 editor pane 受 area-slot 保护，inactive area 至少保留一个 pane。
(define (world-cleanup-empty-panes! w locations)
  (for/fold ([w w])
            ([loc (in-list (remove-duplicates (filter values locations)))])
    (define aid (view-location-area-id loc))
    (define pid (view-location-pane-id loc))
    (define fr (world-frame w))
    (define config (frame-layout-config fr))
    (define pane-count (frame-area-pane-count w aid))
    (cond
      [(equal? aid (frame-current-area fr))
       (define l (frame-layout fr))
       (define pane (and l pid (layout-pane l pid)))
       (cond
         [(or (not pane) (not (null? (pane-views pane))) (<= pane-count 1)) w]
         [else
          (define-values (l* ok?) (layout-pane-remove l pid #:config config))
          (if ok? (world-with-frame w (frame-set-layout fr l*)) w)])]
      [else
       (define area (hash-ref (frame-areas fr) aid #f))
       (define al (and area (editor-area-layout area)))
       (define pane (and al pid (layout-pane al pid)))
       (cond
         [(or (not area) (not pane) (not (null? (pane-views pane))) (<= pane-count 1)) w]
         [else
          (define-values (al* ok?) (layout-pane-remove al pid #:config config))
          (if ok?
              (world-with-frame
               w (frame-set-areas fr
                                  (hash-set (frame-areas fr) aid
                                            (struct-copy editor-area area [layout al*]))))
              w)])])))

;; attach 公共前置：切到 anchor 所在 area，并把 new-vid 从所有 area 摘掉。
;; -> (values world anchor-pane-id)
(define (prepare-attach-target w anchor-vid new-vid)
  (define fr (world-frame w))
  (define anchor-loc (and fr (frame-view-location fr anchor-vid)))
  (cond
    [(or (not anchor-loc) (equal? anchor-vid new-vid))
     (values w #f)]
    [else
     (define anchor-area (view-location-area-id anchor-loc))
     (define-values (w0 _fx)
       (if (equal? anchor-area (frame-current-area fr))
           (values w '())
           (area-world-switch w anchor-area)))
     (define w1 (world-detach-view! w0 new-vid))
     (define l (q-layout w1))
     (values w1 (and l (layout-pane-for-view l anchor-vid)))]))

(define (world-attach-view-as-tab! w anchor-vid vid)
  ;; -> (values world attached?)
  (define-values (w1 pid) (prepare-attach-target w anchor-vid vid))
  (cond
    [(not pid) (values w1 #f)]
    [else
     (define fr1 (world-frame w1))
     (define l1 (frame-layout fr1))
     (cond
       [(not l1) (values w1 #f)]
       [else
        (define-values (l2 added?) (layout-pane-add-view l1 pid vid))
        (cond
          [(not added?) (values w1 #f)]
          [else
           (define-values (l3 _active?) (layout-pane-set-active-view l2 pid vid))
           (define l4 (layout-set-focus l3 pid))
           (values (world-with-frame w1 (frame-set-layout fr1 l4)) #t)])])]))

(define (world-attach-view-in-new-split! w anchor-vid vid dir)
  ;; -> (values world ok?)
  (define-values (w1 pid1) (prepare-attach-target w anchor-vid vid))
  (cond
    [(not pid1) (values w1 #f)]
    [else
     (define fr1 (world-frame w1))
     (define l1 (frame-layout fr1))
     (define new-pid (frame-next-pane-id fr1))
     (define-values (l2 ok?) (layout-split l1 pid1 dir new-pid
                                          #:config (frame-layout-config fr1)))
     (cond
       [(not ok?) (values w1 #f)]
       [else
        (define-values (l3 added?) (layout-pane-add-view l2 new-pid vid))
        (cond
          [(not added?) (values w1 #f)]
          [else
           (define-values (l4 _a?) (layout-pane-set-active-view l3 new-pid vid))
           (define l5 (layout-set-focus l4 new-pid))
           (define fr2 (frame-set-next-pane-id (frame-set-layout fr1 l5) (add1 new-pid)))
           (values (world-with-frame w1 fr2) #t)])])]))

(define (world-focus-view-if-attached! w vid)
  ;; -> (values world effects attached?)
  (define fr (world-frame w))
  (define loc (and fr vid (frame-view-location fr vid)))
  (cond
    [(not loc) (values w '() #f)]
    [else
     (define target-area (view-location-area-id loc))
     (define-values (w0 fx0)
       (if (equal? target-area (frame-current-area fr))
           (values w '())
           (area-world-switch w target-area)))
     (define l (q-layout w0))
     (define pid (and l vid (layout-pane-for-view l vid)))
     (cond
       [(not pid) (values w0 fx0 #f)]
       [else
        (define-values (l* ok?) (layout-pane-set-active-view l pid vid))
        (cond
          [(not ok?) (values w0 fx0 #f)]
          [else
           (define l** (layout-set-focus l* pid))
           (values (world-with-frame w0 (frame-set-layout (world-frame w0) l**))
                   fx0 #t)])])]))

(define (world-create-view-for-resource! w rid caps)
  ;; -> (values world effects)
  (define r (resources-find-id (world-resources w) rid))
  (cond
    [(not r) (flash w (tr caps 'core.flash.view-resource-not-found))]
    [else
     (define st (world-store w))
     (define-values (nvid st1) (store-alloc-view-id st))
     (define fr (world-frame w))
     (define doc-vids (store-view-ids-for-doc st (resource-doc-id r)))
     (define anchor
       (or (for/first ([vid (in-list doc-vids)]
                       #:when (frame-view-in-current-area? fr vid))
             vid)
           (for/first ([vid (in-list doc-vids)]
                       #:when (frame-view-location fr vid))
             vid)))
     (define src
       (cond
         [anchor (store-view st1 anchor)]
         [else #f]))
     (define v0 (if src
                    (struct-copy view src [id nvid])
                    (make-view nvid (resource-doc-id r))))
     (define-values (st2 v) (store-add-view st1 nvid v0))
     (define w1 (world-with-store w st2))
     (cond
       [anchor
        (define-values (w2 attached?) (world-attach-view-as-tab! w1 anchor nvid))
        (values (world-with-session
                 w2 (session-with-flash (world-session w2)
                                        (if attached?
                                            (tr caps 'core.flash.view-created nvid)
                                            (tr caps 'core.flash.view-created-detached nvid))))
                '())]
       [else
        (values (world-with-session
                 w1 (session-with-flash (world-session w1)
                                        (tr caps 'core.flash.view-created-detached nvid)))
                '())])]))

(define (world-delete-view! w vid caps)
  (define r (q-resource-for-view w vid))
  (cond
    [(not r) (flash w (tr caps 'core.flash.view-not-found))]
    [else
     (define w1 (world-detach-view! w vid))
     (define st (world-store w1))
     (define st* (store-remove-view st vid))
     (values (world-with-session
              (world-with-store w1 st*)
              (session-with-flash (world-session w1) (tr caps 'core.flash.view-deleted vid)))
             '())]))

;;; ════════════════ sidebar / area ════════════════

(define (sidebar-pane-id w)
  (define l (q-layout w))
  (define focus (and l (layout-focus l)))
  (define fp (and focus l (layout-pane l focus)))
  (cond
    [(and fp (eq? (pane-kind fp) 'sidebar)) focus]
    [l (for/first ([pid (in-list (layout-pane-ids l))]
                   #:when (eq? (pane-kind (layout-pane l pid)) 'sidebar))
         pid)]
    [else #f]))

(define (world-cycle-sidebar-view! caps w)
  (define pid (sidebar-pane-id w))
  (cond
    [(not pid) (flash w (tr caps 'core.flash.sidebar-no-pane))]
    [else
     (define l (q-layout w))
     (define-values (l* ok2?) (layout-pane-cycle-active-view l pid))
     (if ok2?
         (values (world-with-frame w (frame-set-layout (world-frame w) l*)) '())
         (flash w (tr caps 'core.flash.sidebar-only-one-view)))]))

(define (world-toggle-sidebar! caps w)
  (define pid (sidebar-pane-id w))
  (if pid
      (world-toggle-pane! caps w pid)
      (flash w (tr caps 'core.flash.sidebar-no-pane))))

(define (world-switch-area w target-id)
  (area-world-switch w target-id))
