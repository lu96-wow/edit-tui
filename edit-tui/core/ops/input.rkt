#lang racket

;;; edit-tui/ops/input.rkt —— 纯 key dispatch（modal / scope / pending / guard）

(require (except-in racket/list range)
         racket/match
         "../api.rkt"
         "../layout/api.rkt"
         "../pane/api.rkt"
         "../model/query.rkt"
         "../model/world.rkt"
         "../model/session.rkt"
         "../model/error.rkt"
         "../model/program.rkt"
         "../model/plugin.rkt"
         "../model/doc.rkt"
         "../model/view.rkt"
         "../model/resource.rkt"
         "../model/frame.rkt"
         "../model/store.rkt"
         "../../rebuild/messages/plugin.rkt"
         "./surface.rkt"
         "./layout.rkt"
         "./session.rkt"
         "./workflow.rkt"
         "./runtime.rkt"
         "./hook.rkt")

(provide dispatch-key)

(define (flash w msg)
  (values (world-with-session w (session-with-flash (world-session w) msg)) '()))

(define (editor-focused? w)
  (eq? (q-focus-pane-kind w) 'editor))

(define (focus-command-scope w)
  (define vid (q-focus-view-id w))
  (define pid (q-focus-pane-id w))
  (define scopes (or (q-view-scopes w) (hash)))
  (or (and vid (hash-ref scopes vid #f))
      (and pid (hash-ref scopes pid #f))
      (and (eq? (q-focus-pane-kind w) 'editor) 'editor)
      'global))

(define (focus-resource-id w)
  (and (eq? (q-focus-pane-kind w) 'editor)
       (let ([r (q-resource-for-view w (q-focus-view-id w))])
         (and r (resource-id r)))))

(define (host-table-for-scope caps scope)
  (define h (program-host-command-tables (caps-program caps)))
  (if h
      (hash-ref h scope (hash-ref h 'navigation command-table-empty))
      command-table-empty))

(define (pane-tables caps w scope)
  (define p (caps-program caps))
  (list (program-command-table p scope)
        (host-table-for-scope caps scope)))

(define (scope-tables caps scope)
  (define p (caps-program caps))
  (list (program-command-table p scope)
        (host-table-for-scope caps scope)))

(define (focus-resource w)
  (and (eq? (q-focus-pane-kind w) 'editor)
       (q-resource-for-view w (q-focus-view-id w))))

(define (editor-tables caps w)
  (define r (focus-resource w))
  (define stack (and r (resource-command-stack r)))
  (define scopes
    (cond
      [(and (list? stack) (pair? stack) (eq? (car stack) 'command-stack))
       (cdr stack)]
      [else
       (define mode (and r (resource-mode r)))
       (append (if mode (list mode) '()) (list 'editor))]))
  (append* (for/list ([scope (in-list scopes)])
             (scope-tables caps scope))))

(define (normal-tables caps w)
  (define owner (active-key-owner caps w))
  (define focus (focus-command-scope w))
  (define base
    (if (eq? focus 'editor)
        (editor-tables caps w)
        (pane-tables caps w focus)))
  (append
   (if (and owner (not (memq owner (list focus 'global))))
       (pane-tables caps w owner)
       '())
   base
   (if (eq? focus 'global)
       '()
       (pane-tables caps w 'global))))

(define (modal-tables caps w)
  (define m (q-modal w))
  (cond
    [(eq? m 'input) (list (host-table-for-scope caps 'input))]
    [(and (pair? m) (eq? (car m) 'placement)) (list (host-table-for-scope caps 'placement))]
    [(and (pair? m) (eq? (car m) 'command-mode))
     (define owner (cadr m)) (define mid (caddr m))
     (define t (program-mode-table (caps-program caps) owner mid))
     (if t (list t) '())]
    [else '()]))

(define (resolve-command-desc caps owner desc)
  (if (and (pair? desc) (eq? (car desc) 'named-command))
      (or (program-named-descriptor (caps-program caps) owner (caddr desc))
          desc)
      desc))

(define (entry-allowed? caps w entry)
  (match-define (cons owner desc0) entry)
  (define desc (resolve-command-desc caps owner desc0))
  (cond
    [(and (pair? desc) (eq? (car desc) 'named-command)) #f]
    [(and (pair? desc) (eq? (car desc) 'guarded))
     (define idx (caddr desc))
     (define impl (program-command-impl (caps-program caps) owner idx))
     (and impl
          (let ([guard (command-impl-guard impl)])
            (or (not guard)
                (with-handlers ([exn:fail? (lambda (_) #f)])
                  (guard caps w (world-plugin-state w owner))))))]
    [else #t]))

(define (leaf-allowed? caps w leaf)
  (cond
    [(and (list? leaf) (andmap pair? leaf))
     (for/or ([e (in-list leaf)]) (entry-allowed? caps w e))]
    [else #t]))

(define (prefix-has-allowed? caps w table prefix)
  (define n (length prefix))
  (for/or ([b (in-list (command-table-bindings table))])
    (define seq (car b))
    (and (>= (length seq) n)
         (equal? prefix (for/list ([i (in-range n)]) (list-ref seq i)))
         (leaf-allowed? caps w (cadr b)))))

(define (lookup-tables caps w tables seq)
  (let loop ([ts tables])
    (cond
      [(null? ts) (values 'unbound #f #f)]
      [else
       (define-values (st leaf) (command-table-lookup (car ts) seq))
       (case st
         [(command)
          (define entries (if (and (list? leaf) (andmap pair? leaf)) leaf '()))
          (define hit (for/first ([e (in-list entries)]
                                  #:when (entry-allowed? caps w e))
                        e))
          (if hit
              (values 'command (cdr hit) (car hit))
              (loop (cdr ts)))]
         [(prefix)
          (if (prefix-has-allowed? caps w (car ts) seq)
              (values 'prefix #f #f)
              (loop (cdr ts)))]
         [else (loop (cdr ts))])])))

(define (execute-plugin-command caps w owner desc0)
  (define program (caps-program caps))
  (define desc (resolve-command-desc caps owner desc0))
  (cond
    [(and (pair? desc) (eq? (car desc) 'mode-exit))
     (define sess (world-session w))
     (define modal (session-modal sess))
     (define sess* (if (and (pair? modal) (eq? (car modal) 'command-mode))
                       (session-with-flash
                        (session-clear-pending
                         (session-with-modal sess #f))
                        (tr caps 'core.flash.mode-exited))
                       (session-clear-pending sess)))
     (values (world-with-session w sess*) '())]
    [(and (pair? desc) (eq? (car desc) 'mode-command))
     (define mid (caddr desc))
     (define sess (session-clear-pending
                   (session-with-modal (world-session w)
                                       (list 'command-mode owner mid))))
     (values (world-with-session w (session-with-flash sess
                                                       (tr caps 'core.flash.mode-c-b-exits mid)))
             '())]
    [else
     (define id
       (cond
         [(and (pair? desc) (memq (car desc) '(plugin-cmd guarded)))
          (caddr desc)]
         [else #f]))
     (define impl (and id (program-command-impl program owner id)))
     (cond
       [(not impl)
        (values (record-error/flash w 'command owner desc
                                    (tr caps 'core.flash.command-not-found desc))
                '())]
       [else
        (define ps (world-plugin-state w owner))
        (define-values (w2 ps2 fx failed?)
          (with-handlers ([exn:fail? (lambda (e) (values w ps '() e))])
            (define-values (w* ps* fx*) ((command-impl-run impl) caps w ps))
            (values w* ps* fx* #f)))
        (if failed?
            (values (record-error/flash w2 'command owner desc
                                        (tr caps 'core.flash.plugin-command-failed
                                                owner (exn-message failed?)))
                    '())
            (values (world-set-plugin-state w2 owner ps2) fx))])]))

(define (focus-view-id w) (q-focus-view-id w))

(define (run-host-command caps w desc)
  (define kind (car desc))
  (define args (cdr desc))
  (case kind
    [(insert)
     (define vid (focus-view-id w))
     (cond
       [(or (not vid) (not (editor-focused? w))) (flash w (tr caps 'core.flash.insert-not-editor))]
       [else (surface-insert! caps w vid (car args))])]
    [(delete)
     (define vid (focus-view-id w))
     (cond
       [(or (not vid) (not (editor-focused? w))) (flash w (tr caps 'core.flash.delete-not-editor))]
       [else (surface-delete! caps w vid (car args))])]
    [(move)
     (define vid (focus-view-id w))
     (if vid
         (surface-move! caps w vid (car args) (cadr args))
         (flash w (tr caps 'core.flash.move-no-focused-view)))]
    [(scroll)
     (define vid (focus-view-id w))
     (if vid
         (surface-scroll! caps w vid (car args))
         (flash w (tr caps 'core.flash.scroll-no-focused-view)))]
    [(undo)
     (define vid (focus-view-id w))
     (if (and vid (editor-focused? w))
         (surface-undo! caps w vid)
         (flash w (tr caps 'core.flash.undo-not-editor)))]
    [(redo)
     (define vid (focus-view-id w))
     (if (and vid (editor-focused? w))
         (surface-redo! caps w vid)
         (flash w (tr caps 'core.flash.redo-not-editor)))]
    [(kill-line)
     (define vid (focus-view-id w))
     (if (and vid (editor-focused? w))
         (surface-kill-line! caps w vid)
         (flash w (tr caps 'core.flash.kill-line-not-editor)))]
    [(find-open) (find-open-prompt w caps)]
    [(find-next) (find-next! caps w)]
    [(find-prev) (find-prev! caps w)]
    [(replace-open)
     (replace-open-prompt! caps w (car args))]
    [(save) (save-command! caps w)]
    [(quit) (request-quit! caps w (car args))]
    [(toggle-errors) (world-toggle-pane! caps w 'errors)]
    [(clear-errors)
     (values (world-with-errors w (errors-clear (world-errors w))) '())]
    [(help)
     (define help-doc
       (for/first ([did (in-list (q-doc-ids w))]
                   #:when (and (eq? (q-doc-role w did) 'system)
                               (equal? (doc-name (q-doc w did)) "*help*")))
         did))
     (define help-view
       (or (and help-doc (for/first ([vid (in-list (q-view-ids-for-doc w help-doc))]) vid))
           (and help-doc (car (q-view-ids-for-doc w help-doc)))))
     (cond
       [(not help-view) (flash w (tr caps 'core.flash.help-no-doc))]
       [else
        ;; help view 可能挂在别的 area；先按跨 area location 尝试聚焦。
        (define-values (w1 fx ok?) (world-focus-view-if-attached! w help-view))
        (cond
          [ok?
           (define-values (wf fxf) (flash w1 (tr caps 'core.flash.help)))
           (values wf (append fx fxf))]
          [else
           (define l0 (q-layout w1))
           (define pid
             (or (and (eq? (q-focus-pane-kind w1) 'editor) (q-focus-pane-id w1))
                 (for/first ([x (in-list (or (q-visible-editor-panes w1) '()))]) x)))
           (cond
             [(or (not pid) (not l0)) (values (flash w1 (tr caps 'core.flash.help-no-editor-pane)) '())]
             [else
              (define-values (l* ok2?) (layout-pane-add-view l0 pid help-view))
              (cond
                [(not ok2?) (values (flash w1 (tr caps 'core.flash.help-attach-failed)) '())]
                [else
                 (define-values (l** _active?) (layout-pane-set-active-view l* pid help-view))
                 (define l*** (layout-set-focus l** pid))
                 (define w2 (world-with-frame w1 (frame-set-layout (world-frame w1) l***)))
                 (flash w2 (tr caps 'core.flash.help-opened))])])])])]
    [(toggle-line-numbers)
     (define vid (focus-view-id w))
     (cond
       [(or (not vid) (not (editor-focused? w))) (flash w (tr caps 'core.flash.line-numbers-not-editor))]
       [else
        (define did (q-view-doc-id w vid))
        (define on? (not (q-view-line-numbers? w vid)))
        (define (set-ln v)
          (define vp (view-viewport v))
          (define vp* (struct-copy viewport vp [line-numbers? on?]))
          (struct-copy view v [viewport vp*]))
        (define st*
          (for/fold ([s (world-store w)])
                    ([x (in-list (store-view-ids-for-doc (world-store w) did))])
            (let-values ([(s* _) (store-update-view s x set-ln)])
              s*)))
        (define-values (wf fxf)
          (flash (world-with-store w st*)
                 (if on?
                   (tr caps 'core.flash.line-numbers-on)
                   (tr caps 'core.flash.line-numbers-off))))
        (values wf fxf)])]
    [(switch-area) (world-switch-area w (car args))]
    [(input-enter) (handle-input-submit! caps w)]
    [(input-cancel)
     (values (world-with-session (input-close w)
                                 (session-with-flash (world-session (input-close w))
                                                            (tr caps 'core.flash.input-cancelled)))
             '())]
    [(input-backspace) (input-backspace w)]
    [(input-delete) (input-delete w)]
    [(input-left) (input-left w)]
    [(input-right) (input-right w)]
    [(input-home) (input-home w)]
    [(input-end) (input-end w)]
    [(placement-enter) (placement-commit w caps)]
    [(placement-cancel) (placement-cancel w caps)]
    [(placement-focus) (placement-focus w (car args) caps)]
    [(mode-exit)
     (values (world-with-session
              w
              (session-with-flash
               (session-clear-pending (session-with-modal (world-session w) #f))
               (tr caps 'core.flash.mode-exited)))
             '())]
    [else (flash w (tr caps 'core.flash.not-a-command desc))]))

(define (execute-command caps w owner desc)
  (if owner
      (execute-plugin-command caps w owner desc)
      (run-host-command caps w desc)))

(define (scope-key caps w)
  (define owner (active-key-owner caps w))
  (define focus (focus-command-scope w))
  (define r (focus-resource w))
  (list owner focus (focus-resource-id w)
        (and r (resource-command-stack r))))

(define (dispatch-key caps w tok)
  (define sess0 (session-clear-flash (world-session w)))
  (define w0 (world-with-session w sess0))
  (define sk (scope-key caps w0))
  (define pending0 (session-pending (world-session w0)))
  (define pscope0 (session-pending-scope (world-session w0)))
  (define w1
    (cond
      [(and (pair? pending0) (not (equal? pscope0 sk)))
       (world-with-session w0 (session-clear-pending (world-session w0)))]
      [else w0]))
  (define pending (session-pending (world-session w1)))
  (define seq (append pending (list tok)))
  (define modal? (and (q-modal w1) #t))
  (define tables
    (cond
      [modal? (modal-tables caps w1)]
      [else (normal-tables caps w1)]))
  (define-values (status desc owner) (lookup-tables caps w1 tables seq))
  (case status
    [(command)
     (define w2 (world-with-session w1 (session-clear-pending (world-session w1))))
     (execute-command caps w2 owner desc)]
    [(prefix)
     (values (world-with-session
              w1 (session-with-pending-scope
                  (session-with-pending (world-session w1) seq) sk))
             '())]
    [else
     (define w2 (world-with-session w1 (session-clear-pending (world-session w1))))
     (define text (key-text tok))
     (define modal (q-modal w2))
     (cond
       [(and (pair? modal) (eq? (car modal) 'command-mode))
        (flash w2 (tr caps 'core.flash.mode-c-b-exits (caddr modal)))]
       [(and text (null? pending) (input-active? w2))
        (input-insert w2 text)]
       [(and text (null? pending) (editor-focused? w2) (focus-view-id w2))
        (surface-insert! caps w2 (focus-view-id w2) text)]
       [(and text (null? pending) (not (focus-view-id w2)))
        (flash w2 (tr caps 'core.flash.insert-no-focused-view))]
       [(and text (null? pending) (not (editor-focused? w2)))
        (flash w2 (tr caps 'core.flash.insert-not-editor))]
       [else
        (flash w2 (tr caps 'core.flash.unbound (string-join (map key->string seq) " ")))])]))
