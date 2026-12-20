#lang racket

;;; edit-tui/ops/session.rkt —— 输入栏 / placement / find 纯迁移

(require (except-in racket/list range)
         racket/match
         racket/string
         "../api.rkt"
         "../model/query.rkt"
         "../model/session.rkt"
         "../model/doc.rkt"
         "../model/view.rkt"
         "../model/store.rkt"
         "../model/frame.rkt"
         "../model/world.rkt"
         "../model/text.rkt"
         "../pane/api.rkt"
         "../layout/api.rkt"
         "../focus/api.rkt"
         "./surface.rkt"
         "../../rebuild/messages/plugin.rkt")

(provide world-alloc-req-id
         world-register-io!
         flash-world
         input-active? input-open input-close input-insert input-backspace
         input-delete input-left input-right input-home input-end input-paste
         input-submit-dispatch
         placement-active? placement-view-id placement-start placement-cancel
         placement-commit placement-commit-to-pane placement-focus
         find-open-prompt find-submit! find-current find-next! find-prev!)

(define (world-alloc-req-id w)
  (define-values (id sess*) (session-alloc-req-id (world-session w)))
  (values (world-with-session w sess*) id))

;; 通用 IO 续体：分配 req-id，登记 pending op，返回 (values world' req-id)。
;; 结果回来后 core workflow 只看 op 里记录的 action kind，不认识具体插件。
(define (world-register-io! w op)
  (define-values (req sess*) (session-alloc-req-id (world-session w)))
  (define w1 (world-with-session w sess*))
  (define sess (world-session w1))
  (values
   (world-with-session
    w1 (session-with-pending-ops
        sess (hash-set (session-pending-ops sess) req op)))
   req))

(define (flash-world w text)
  (world-with-session w (session-with-flash (world-session w) text)))

;;; ════════════════ input ════════════════

(define (input-active? w)
  (and (q-input w) #t))

(define (switch-pane-active-view w pane-id vid)
  (define l (q-layout w))
  (define-values (l* ok?)
    (layout-pane-set-active-view l pane-id vid))
  (if ok? (world-with-frame w (frame-set-layout (world-frame w) l*)) w))

(define (input-open w kind prompt context #:text [text ""])
  (define seed (q-input-seed w))
  (cond
    [(not seed) w]
    [else
     (define prev (or (input-state-prev-focus seed) (q-focus-pane-id w)))
     (define s* (struct-copy input-state seed
                             [active? #t]
                             [kind kind]
                             [prompt prompt]
                             [text text]
                             [cursor (string-length text)]
                             [prev-focus prev]
                             [context context]))
     (define w1 (world-with-session w
                                    (session-with-modal
                                     (session-with-pending-scope
                                      (session-with-pending
                                       (session-with-input-seed (world-session w) s*)
                                       '())
                                      #f)
                                     'input)))
     (define w2 (switch-pane-active-view w1 (input-state-pane-id s*) (input-state-input-view s*)))
     (define l (q-layout w2))
     (if l
         (world-with-frame w2 (frame-set-layout (world-frame w2)
                                                (layout-set-focus l (input-state-pane-id s*))))
         w2)]))

(define (input-close w)
  (define seed (q-input-seed w))
  (cond
    [(not seed) w]
    [else
     (define prev (input-state-prev-focus seed))
     (define s* (struct-copy input-state seed
                             [active? #f] [kind #f] [prompt ""] [text ""]
                             [cursor 0] [prev-focus #f] [context #f]))
     (define sess (world-session w))
     (define sess* (struct-copy session sess
                                [input-seed s*]
                                [modal (if (eq? (session-modal sess) 'input) #f (session-modal sess))]))
     (define w1 (world-with-session w sess*))
     (define w2 (switch-pane-active-view w1 (input-state-pane-id s*)
                                         (input-state-status-view s*)))
     (define l (q-layout w2))
     (if (and l prev (layout-pane l prev))
         (world-with-frame w2 (frame-set-layout (world-frame w2)
                                                (layout-set-focus l prev)))
         w2)]))

(define (active-input-seed w)
  (define seed (q-input-seed w))
  (and seed (input-state-active? seed) seed))

(define (set-input-text w text cursor)
  (define seed (q-input-seed w))
  (define s* (struct-copy input-state seed [text text] [cursor cursor]))
  (world-with-session w (session-with-input-seed (world-session w) s*)))

(define (input-insert w str)
  (define seed (active-input-seed w))
  (cond
    [(not seed) (values w '())]
    [else
     (define i (max 0 (min (input-state-cursor seed)
                           (string-length (input-state-text seed)))))
     (define t (input-state-text seed))
     (define text* (string-append (substring t 0 i) str (substring t i)))
     (values (set-input-text w text* (+ i (string-length str))) '())]))

(define (input-backspace w)
  (define seed (active-input-seed w))
  (cond
    [(not seed) (values w '())]
    [else
     (define i (input-state-cursor seed))
     (define t (input-state-text seed))
     (cond
       [(<= i 0) (values w '())]
       [else
        (define text* (string-append (substring t 0 (sub1 i)) (substring t i)))
        (values (set-input-text w text* (sub1 i)) '())])]))

(define (input-delete w)
  (define seed (active-input-seed w))
  (cond
    [(not seed) (values w '())]
    [else
     (define i (input-state-cursor seed))
     (define t (input-state-text seed))
     (cond
       [(>= i (string-length t)) (values w '())]
       [else
        (define text* (string-append (substring t 0 i) (substring t (add1 i))))
        (values (set-input-text w text* i) '())])]))

(define (input-left w)
  (define seed (active-input-seed w))
  (if seed
      (values (set-input-text w (input-state-text seed)
                              (max 0 (sub1 (input-state-cursor seed)))) '())
      (values w '())))

(define (input-right w)
  (define seed (active-input-seed w))
  (if seed
      (values (set-input-text w (input-state-text seed)
                              (min (string-length (input-state-text seed))
                                   (add1 (input-state-cursor seed)))) '())
      (values w '())))

(define (input-home w)
  (define seed (active-input-seed w))
  (if seed
      (values (set-input-text w (input-state-text seed) 0) '())
      (values w '())))

(define (input-end w)
  (define seed (active-input-seed w))
  (if seed
      (values (set-input-text w (input-state-text seed)
                              (string-length (input-state-text seed))) '())
      (values w '())))

(define (printable-string s)
  (list->string (for/list ([c (in-string s)]
                           #:when (or (char-graphic? c) (char=? c #\space)))
                  c)))

(define (input-paste w bytes)
  (input-insert w (printable-string (bytes->string/utf-8 bytes (integer->char 65533)))))

;; 这里不实现具体保存 / 插件流程，只 hook 到外部传入 handler；
;; step 会对 prompt kind 做分发（find 等在本模块）。
(define (input-submit-dispatch caps w)
  (define seed (q-input-seed w))
  (define kind (and seed (input-state-kind seed)))
  (define text (and seed (input-state-text seed)))
  (case kind
    [(find) (find-submit! caps (input-close w) (input-state-context seed) text)]
    [else (values (flash-world (input-close w) (tr caps 'core.flash.input-submit kind)) '())]))

;;; ════════════════ placement ════════════════

(define (placement-active? w)
  (define m (q-modal w))
  (and (pair? m) (eq? (car m) 'placement) #t))

(define (placement-view-id w)
  (define m (q-modal w))
  (and (pair? m) (eq? (car m) 'placement) (cadr m)))

(define (first-editor-pane w)
  (for/first ([pid (in-list (or (q-visible-editor-panes w) '()))]) pid))

(define (focus-editor-if-needed w)
  (cond
    [(eq? (q-focus-pane-kind w) 'editor) w]
    [else
     (define pid (first-editor-pane w))
     (if (and pid (q-layout w))
         (world-with-frame w (frame-set-layout (world-frame w)
                                                (layout-set-focus (q-layout w) pid)))
         w)]))

(define (placement-start w vid)
  (define w1 (world-with-session w
                                 (session-with-modal
                                  (session-with-pending (world-session w) '())
                                  (list 'placement vid))))
  (focus-editor-if-needed w1))

(define (placement-cancel w caps)
  (values (flash-world
           (world-with-session w (session-with-modal (world-session w) #f))
           (tr caps 'core.flash.placement-cancelled))
          '()))

(define (placement-commit-to-pane w pid caps)
  ;; -> (values world handled?)
  (define vid (placement-view-id w))
  (define l (q-layout w))
  (define p (and l pid (layout-pane l pid)))
  (cond
    [(or (not vid) (not p) (not (eq? (pane-kind p) 'editor)))
     (values w #f)]
    [else
     (define-values (l* ok?) (layout-pane-add-view l pid vid))
     (cond
       [(not ok?) (values (flash-world w (tr caps 'core.flash.place-target-missing)) #f)]
       [else
        (define l** (layout-set-focus l* pid))
        (define w1 (world-with-frame w (frame-set-layout (world-frame w) l**)))
        (define w2 (world-with-session w1 (session-with-modal (world-session w1) #f)))
        (values (flash-world w2 (tr caps 'core.flash.view-placed)) #t)])]))

(define (placement-commit w caps)
  (define vid (placement-view-id w))
  (cond
    [(not vid) (values w '())]
    [else
     (define pid
       (let ([fp (q-focus-pane w)])
         (if (and fp (eq? (pane-kind fp) 'editor))
             (pane-id fp)
             (first-editor-pane w))))
     (cond
       [(not pid) (values (flash-world w (tr caps 'core.flash.place-no-editor-pane)) '())]
       [else
        (define-values (w* handled?) (placement-commit-to-pane w pid caps))
        (values w* '())])]))

(define (placement-focus w dir caps)
  (define l (q-layout w))
  (define area (q-screen w))
  (define from (q-focus-pane-id w))
  (define to (and l area from (layout-focus-neighbor l area (q-layout-config w) from dir)))
  (define pid
    (let loop ([next to] [seen '()])
      (cond
        [(not next) #f]
        [(memv next seen) #f]
        [(and l (eq? (pane-kind (layout-pane l next)) 'editor)) next]
        [else (loop (and l area (layout-focus-neighbor l area (q-layout-config w) next dir))
                    (cons next seen))])))
  (if (and pid l)
      (values (world-with-frame w (frame-set-layout (world-frame w)
                                                     (layout-set-focus l pid)))
              '())
      (values (flash-world w (tr caps 'core.flash.place-no-editor-dir dir)) '())))

;;; ════════════════ find ════════════════

(define (advance-position text i line col end)
  (let loop ([j i] [ln line] [c col])
    (cond
      [(>= j end) (values ln c)]
      [(char=? (string-ref text j) #\newline) (loop (add1 j) (add1 ln) 0)]
      [else (loop (add1 j) ln (add1 c))])))

(define (text->matches text query)
  (define qlen (string-length query))
  (cond
    [(zero? qlen) '()]
    [else
     (define rx (regexp (regexp-quote query)))
     (let loop ([start 0] [line 0] [col 0] [acc '()])
       (define m (regexp-match-positions rx text start))
       (cond
         [(not m) (reverse acc)]
         [else
          (define pos (caar m))
          (define-values (sl sc) (advance-position text start line col pos))
          (define end (+ pos qlen))
          (define-values (el ec) (advance-position text pos sl sc end))
          (loop end el ec
                (cons (range (point sl sc) (point el ec)) acc))]))]))

(define (point<* a b)
  (or (< (point-line a) (point-line b))
      (and (= (point-line a) (point-line b))
           (< (point-column a) (point-column b)))))

(define (find-open-prompt w caps)
  (define vid (q-focus-view-id w))
  (cond
    [(not vid) (values (flash-world w (tr caps 'core.flash.find-no-focused-view)) '())]
    [else
     (define fs (q-find w))
     (values (input-open w 'find (tr caps 'core.prompt.find) (list 'find vid)
                         #:text (if (and (find-state? fs) (find-state-query fs))
                                    (find-state-query fs) ""))
             '())]))

(define (find-submit! caps w context text)
  (match-define (list 'find vid) context)
  (define text* (q-view-text w vid))
  (define did (q-view-doc-id w vid))
  (define version (and did (q-doc-content-version w did)))
  (cond
    [(or (not text*) (string=? text ""))
     (define fs (find-state "" vid version '() 0))
     (values (flash-world
              (world-with-session w (session-with-find (world-session w) fs))
              (tr caps 'core.flash.find-empty-query))
             '())]
    [else
     (define matches (text->matches text* text))
     (define fs (find-state text vid version matches 0))
     (define w1 (world-with-session w (session-with-find (world-session w) fs)))
     (cond
       [(null? matches)
        (values (flash-world w1 (tr caps 'core.flash.find-no-match-query text)) '())]
       [else
        (define line (or (q-view-point-line w1 vid) 0))
        (define col (or (q-view-point-column w1 vid) 0))
        (define idx
          (or (for/first ([m (in-list matches)] [i (in-naturals)]
                          #:when (not (point<* (range-start m) (point line col))))
                i)
              0))
        (define r (list-ref matches idx))
        (define-values (w2 fx)
          (surface-select! caps w1 vid
                           (selections-one (selection (range-start r) (range-end r)))))
        (define-values (w3 fx2) (surface-ensure! caps w2 vid))
        (values (world-with-session w3
                                    (session-with-find
                                     (session-with-flash (world-session w3)
                                                         (tr caps 'core.flash.find-position
                                                                 (add1 idx) (length matches)))
                                     (struct-copy find-state fs [index idx])))
                (append fx fx2))])]))

(define (find-current w)
  (define fs (q-find w))
  (cond
    [(not (find-state? fs)) #f]
    [(string=? (find-state-query fs) "") #f]
    [else
     (define vid (or (q-focus-view-id w) (find-state-target-vid fs)))
     (define text (and vid (q-view-text w vid)))
     (define did (and vid (q-view-doc-id w vid)))
     (define version (and did (q-doc-content-version w did)))
     (cond
       [(or (not vid) (not text) (not version)) #f]
       [else
        (define matches (text->matches text (find-state-query fs)))
        (define same? (and (equal? vid (find-state-target-vid fs))
                           (equal? version (find-state-target-version fs))
                           (equal? matches (find-state-matches fs))))
        (define idx
          (if same?
              (find-state-index fs)
              (let ([line (or (q-view-point-line w vid) 0)]
                    [col (or (q-view-point-column w vid) 0)])
                (or (for/first ([m (in-list matches)] [i (in-naturals)]
                                #:when (not (point<* (range-start m) (point line col))))
                      i)
                    0))))
        (find-state (find-state-query fs) vid version matches idx)])]))

(define (find-move! caps w step)
  (define fs (find-current w))
  (cond
    [(not fs) (values (flash-world w (tr caps 'core.flash.find-no-active-query)) '())]
    [(null? (find-state-matches fs))
     (values (flash-world w (tr caps 'core.flash.find-no-match)) '())]
    [else
     (define n (length (find-state-matches fs)))
     (define idx (modulo (+ (find-state-index fs) step) n))
     (define vid (find-state-target-vid fs))
     (define r (list-ref (find-state-matches fs) idx))
     (define-values (w1 fx) (surface-select! caps w vid (selections-one (selection (range-start r) (range-end r)))))
     (define-values (w2 fx2) (surface-ensure! caps w1 vid))
     (values (world-with-session w2
                                 (session-with-find
                                  (session-with-flash (world-session w2)
                                                      (tr caps 'core.flash.find-position (add1 idx) n))
                                  (struct-copy find-state fs [index idx])))
             (append fx fx2))]))

(define (find-next! caps w) (find-move! caps w 1))
(define (find-prev! caps w) (find-move! caps w -1))
