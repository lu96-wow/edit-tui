#lang racket

;;; edit-tui/plugins/completion/plugin.rkt —— 补全菜单（第一阶段）
;;;
;;; 流程：
;;;   changes -> 取消旧 timer，schedule 180ms
;;;   timer   -> 本地候选同步开菜单 + 提交 completion job
;;;   job     -> 校验 request-id，更新候选
;;;   菜单    -> overlay 显示候选；Up/Down/Tab/Enter/Esc
;;;
;;; 本地候选先开菜单；完整候选由 workspace 的跨 buffer analysis 提供。
;;; 跨插件请求只发 action（show-docs-action），不直接写 docs 的 plugin-state。

(require racket/match
         (only-in racket/list take)
         racket/string
         "../../core/command/api.rkt"
         "../../editor/api/plugin.rkt"
         "../../editor/api/read.rkt"
         "../../editor/api/state.rkt"
         "../../editor/api/resource.rkt"
         "../../editor/api/action.rkt"
         "../../editor/api/view.rkt"
         "../../editor/api/layout.rkt"
         "../../editor/api/runtime.rkt"
         "../../editor/api/value.rkt"
         "../../editor/api/edit.rkt"
         "../../lang/racket/api.rkt"
         (only-in "../../lang/c/api.rkt"
                  c-completion-at c-completion-prefix c-include-context?)
         "../../features/input/api.rkt"
         "../../features/placement/api.rkt"
         "../../features/open-buffers/api.rkt")

(provide make-completion-plugin
         (struct-out completion-state))

(struct completion-state
  (view-id
   target-vid
   target-did
   target-version
   prefix
   candidates
   index
   open?
   request-id
   timer-id
   anchor-line
   anchor-col
   suppress-next?
   popup-rect
   inner-width)
  #:transparent)

(define (empty-completion-state view-id)
  (completion-state view-id #f #f #f "" '() 0 #f #f #f 0 0 #f #f 1))

;; → (list vid did mode) | #f
(define (current-target ed state)
  (define vid (editor-focus-view-id state))
  (define did (and vid (editor-view-doc-id ed vid)))
  (define mode (and did (state-doc-mode state did)))
  (and vid did (memq mode '(racket c))
       (list vid did mode)))

(define (resource-path-for-state ed state vid)
  (define r (and vid (editor-resource-for-view ed state vid)))
  (and r (resource-path r)))

(define (prefix-at ed vid mode)
  (define text (editor-view-text ed vid))
  (define line (editor-view-point-line ed vid))
  (define col (editor-view-point-column ed vid))
  (and text line col
       (case mode
         [(c) (c-completion-prefix text line col)]
         [else (completion-prefix text line col)])))

(define (all-candidates ed state vid did open local-only? mode)
  (define text (editor-doc-text ed did))
  (define path (resource-path-for-state ed state vid))
  (define line (editor-view-point-line ed vid))
  (define col (editor-view-point-column ed vid))
  (define ws (editor-workspace ed))
  (cond
    [(or (not text) (not line) (not col)) '()]
    [else
     (define cands
       (with-handlers ([exn:fail? (λ (_) '())])
         (case mode
           [(c)
            (c-completion-at path text line col
                             #:local-only? local-only?)]
           [else
            (completion-at path text line col
                           #:open open
                           #:workspace ws
                           #:id did
                           #:local-only? local-only?)])))
     (if local-only?
         (take cands (min 50 (length cands)))
         cands)]))

;; 补全列表可以包含 prefix 本身，但只有存在“更长/其他候选”时才显示 popup。
(define (has-other-candidates? candidates prefix)
  (for/or ([c (in-list candidates)])
    (not (string=? c prefix))))

(define (completion-focused? state c)
  (and (completion-state? c)
       (completion-state-open? c)
       (eq? (editor-focus-view-id state) (completion-state-target-vid c))))

(define (close-completion ps)
  (cond
    [(not (completion-state? ps)) ps]
    [else
     (struct-copy completion-state ps
                  [open? #f]
                  [candidates '()]
                  [index 0]
                  [request-id #f]
                  [popup-rect #f])]))

;;; ════════════════ 打开 / refine ════════════════

;; → (values state' ps' actions)
(define (open-completion! ed state ps vid did mode)
  (cond
    [(not (completion-state? ps)) (values state ps '())]
    [else
     (define prefix (prefix-at ed vid mode))
     (define empty-prefix-ok?
       (and (eq? mode 'c)
            (let ([text (editor-view-text ed vid)]
                  [line (editor-view-point-line ed vid)]
                  [col (editor-view-point-column ed vid)])
              (and text line col
                   (c-include-context? text line col)))))
     (cond
       [(or (not prefix)
            (and (zero? (string-length prefix))
                 (not empty-prefix-ok?)))
        (values state (close-completion ps) '())]
       [else
        (define ws (editor-workspace ed))
        ;; workspace 已有当前文档时，open 映射会被 workspace 替代，不必重复构建。
        (define open
          (if (and ws (workspace-doc ws did))
              (hash)
              (editor-open-texts ed state)))
        (define local (all-candidates ed state vid did open #t mode))
        (define open? (has-other-candidates? local prefix))
        (define c1
          (struct-copy completion-state ps
                       [target-vid vid]
                       [target-did did]
                       [target-version (editor-doc-version ed did)]
                       [prefix prefix]
                       [candidates local]
                       [index 0]
                       [open? open?]
                       [request-id #f]
                       [timer-id #f]
                       [anchor-line (editor-view-point-line ed vid)]
                       [anchor-col (editor-view-point-column ed vid)]
                       [popup-rect #f]))
        (define-values (state2 job)
          (state-submit-job state 'completion
                                   (list prefix
                                         (resource-path-for-state ed state vid)
                                         (editor-doc-text ed did)
                                         (editor-view-point-line ed vid)
                                         (editor-view-point-column ed vid)
                                         open
                                         ws
                                         did
                                         mode)
                                   (list 'completion (editor-doc-version ed did))))
        (values state2
                (struct-copy completion-state c1 [request-id (job-id job)])
                (if (and open? (pair? local))
                    (list (show-docs-action (car local)))
                    '()))])]))

(define (handle-timer ed state ps ev)
  (cond
    [(not (completion-state? ps)) (values state ps '())]
    [(not (equal? (timer-event-id ev) (completion-state-timer-id ps)))
     (values state ps '())]
    [else
     (define ps1 (struct-copy completion-state ps [timer-id #f]))
     (cond
       [(editor-input-active? state) (values state ps1 '())]
       [(editor-placement-active? state) (values state ps1 '())]
       [else
        (define target (current-target ed state))
        (cond
          [(not target) (values state (close-completion ps1) '())]
          [else
           (match-define (list vid did mode) target)
           (open-completion! ed state ps1 vid did mode)])])]))

;;; ════════════════ changes hook ════════════════

(define (handle-changes ctx ps)
  (define ed (change-context-editor ctx))
  (define state (change-context-state ctx))
  (define did (change-context-doc-id ctx))
  (define version (change-context-version ctx))
  (cond
    [(not (completion-state? ps)) (values ctx ps '() #t)]
    [(completion-state-suppress-next? ps)
     (values ctx (struct-copy completion-state ps [suppress-next? #f]) '() #t)]
    [else
     (define fvid (editor-focus-view-id state))
     (define fdid (and fvid (editor-view-doc-id ed fvid)))
     (cond
       [(or (not fvid) (not (equal? did fdid))) (values ctx ps '() #t)]
       [else
        (define ps1
          (cond
            [(completion-state-open? ps)
             (struct-copy completion-state ps
                          [target-version version]
                          [anchor-line (editor-view-point-line
                                        ed (completion-state-target-vid ps))]
                          [anchor-col (editor-view-point-column
                                       ed (completion-state-target-vid ps))])]
            [else
             (struct-copy completion-state ps
                          [target-vid fvid]
                          [target-did did]
                          [target-version version]
                          [anchor-line (editor-view-point-line ed fvid)]
                          [anchor-col (editor-view-point-column ed fvid)])]))
        (define ps2
          (cond
            [(not (memq (state-doc-mode state did) '(racket c))) ps1]
            [else
             (editor-cancel-timer! ed (completion-state-timer-id ps1))
             (define tid (editor-schedule-timer! ed 180))
             (struct-copy completion-state ps1 [timer-id tid])]))
        (values ctx ps2 '() #t)])]))

;;; ════════════════ job result ════════════════

(define (handle-job ed state ps ev)
  (cond
    [(not (eq? (job-result-event-kind ev) 'completion)) (values state ps '())]
    [(not (completion-state? ps)) (values state ps '())]
    [(not (equal? (completion-state-request-id ps) (job-result-event-id ev)))
     (values state ps '())]
    [else
     (define result (job-result-event-result ev))
     (cond
       [(job-error? result)
        (values state (struct-copy completion-state ps [request-id #f]) '())]
       [(and (list? result) (andmap string? result))
        (cond
          [(null? result)
           (values state
                   (close-completion (struct-copy completion-state ps [request-id #f]))
                   '())]
          [else
           (define idx (min (completion-state-index ps) (sub1 (length result))))
           (define open? (has-other-candidates? result
                                                (completion-state-prefix ps)))
           (define ps*
             (struct-copy completion-state ps
                          [candidates result]
                          [index idx]
                          [open? open?]
                          [request-id #f]))
           (values state ps*
                   (if open?
                       (list (show-docs-action (list-ref result idx)))
                       '()))])]
       [else (values state (struct-copy completion-state ps [request-id #f]) '())])]))

;;; ════════════════ 命令 ════════════════

(define (move-selection ed state ps step)
  (cond
    [(or (not (completion-state? ps))
         (not (completion-state-open? ps))
         (null? (completion-state-candidates ps)))
     (values state ps '())]
    [else
     (define n (length (completion-state-candidates ps)))
     (define idx (modulo (+ (completion-state-index ps) step) n))
     (values state
             (struct-copy completion-state ps [index idx])
             (list (show-docs-action
                    (list-ref (completion-state-candidates ps) idx))))]))

(define (next-command ed state ps) (move-selection ed state ps 1))
(define (prev-command ed state ps) (move-selection ed state ps -1))

(define (accept-command ed state ps)
  (cond
    [(or (not (completion-state? ps))
         (not (completion-state-open? ps))
         (null? (completion-state-candidates ps)))
     (values state ps '())]
    [else
     (define idx (min (completion-state-index ps)
                      (sub1 (length (completion-state-candidates ps)))))
     (define cand (list-ref (completion-state-candidates ps) idx))
     (define ins (completion-insert-text cand (completion-state-prefix ps)))
     (define ps*
       (struct-copy completion-state ps
                    [open? #f]
                    [candidates '()]
                    [index 0]
                    [request-id #f]
                    [suppress-next? #t]
                    [popup-rect #f]))
     (cond
       [(zero? (string-length ins)) (values state ps* '())]
       [else
        (define-values (state* actions)
          (editor-insert! ed state (completion-state-target-vid ps) ins))
        (values state* ps* actions)])]))

(define (cancel-command ed state ps)
  (values state (close-completion ps) '()))

(define (manual-open-command ed state ps)
  (define target (current-target ed state))
  (cond
    [(not target)
     (values (state-with-flash state "completion: focus is not Racket/C editor")
             ps '())]
    [else
     (match-define (list vid did mode) target)
     (open-completion! ed state ps vid did mode)]))

;;; ════════════════ overlay / sync ════════════════

(define (fit-line s width)
  (define w (max 0 width))
  (cond
    [(<= (string-length s) w) (string-append s (make-string (- w (string-length s)) #\space))]
    [else (substring s 0 w)]))

(define (popup-geometry ed state c)
  (define content (editor-focus-content-rect state))
  (define vid (completion-state-target-vid c))
  (define cur (and content vid (editor-view-cursor-screen-position ed vid)))
  (define cands (completion-state-candidates c))
  (cond
    [(or (not content) (not cur) (null? cands)) #f]
    [else
     (define max-w (for/fold ([m 1]) ([x (in-list cands)]) (max m (string-length x))))
     (define outer-w (max 4 (min (+ max-w 2) (rect-w content))))
     (define inner-w (- outer-w 2))
     (define cursor-x (+ (rect-x content) (cdr cur)))
     (define cursor-y (+ (rect-y content) (car cur)))
     (define below-y (add1 cursor-y))
     (define below-space (max 0 (- (rect-bottom content) below-y)))
     (define above-space (max 0 (- cursor-y (rect-y content))))
     (define desired (length cands))
     (define below-cap (max 0 (- below-space 2)))
     (define above-cap (max 0 (- above-space 2)))
     (define use-below?
       (cond [(>= below-cap desired) #t]
             [(>= above-cap desired) #f]
             [else (>= below-cap above-cap)]))
     (define cap (if use-below? below-cap above-cap))
     (define inner-h (min desired cap))
     (cond
       [(<= inner-h 0) #f]
       [else
        (define outer-h (+ inner-h 2))
        (define x (max (rect-x content)
                       (min cursor-x (- (rect-right content) outer-w))))
        (define y (if use-below? below-y (- cursor-y outer-h)))
        (cons (rect x y outer-w outer-h) inner-w)])]))

;; → ps'
(define (sync-completion-view! ed state ps)
  (cond
    [(or (not (completion-state? ps))
         (not (completion-state-open? ps))
         (null? (completion-state-candidates ps)))
     (if (and (completion-state? ps) (completion-state-popup-rect ps))
         (struct-copy completion-state ps [popup-rect #f])
         ps)]
    [else
     (define g (popup-geometry ed state ps))
     (cond
       [(not g)
        (struct-copy completion-state ps [popup-rect #f])]
       [else
        (define r (car g))
        (define inner-w (cdr g))
        (define lines (for/list ([x (in-list (completion-state-candidates ps))])
                        (fit-line x inner-w)))
        (define idx (min (completion-state-index ps) (sub1 (length lines))))
        (define faces (for/list ([i (in-range (length lines))])
                        (if (= i idx) 'completion-selected 'completion)))
        (editor-set-view-content! ed (completion-state-view-id ps) lines faces)
        (editor-set-view-cursor! ed (completion-state-view-id ps) idx #:column 0)
        (struct-copy completion-state ps
                     [popup-rect r]
                     [inner-width inner-w])])]))

(define (sync-completion! ed state ps)
  (cond
    [(or (not (completion-state? ps)) (not (completion-state-open? ps)))
     (values state ps)]
    [else
     (define vid (completion-state-target-vid ps))
     (define did (completion-state-target-did ps))
     (define version (and did (editor-doc-version ed did)))
     (define line (and vid (editor-view-point-line ed vid)))
     (define col (and vid (editor-view-point-column ed vid)))
     (cond
       [(or (not vid) (not version) (not line) (not col))
        (values state (close-completion ps))]
       [(not (equal? version (completion-state-target-version ps)))
        (values state (close-completion ps))]
       [(and (= line (completion-state-anchor-line ps))
             (= col (completion-state-anchor-col ps)))
        (values state (sync-completion-view! ed state ps))]
       [else (values state (close-completion ps))])]))

(define (completion-overlays ed state ps)
  (cond
    [(and (completion-state? ps)
          (completion-state-open? ps)
          (completion-state-popup-rect ps)
          (eq? (editor-focus-view-id state)
               (completion-state-target-vid ps)))
     (list (make-editor-overlay (completion-state-view-id ps)
                                (completion-state-popup-rect ps)
                                #:anchor-view-id (completion-state-target-vid ps)
                                #:face 'float-border
                                #:deep 100
                                #:weight 100))]
    [else '()]))

(define (service-completion payload)
  (match-define (list _prefix path text line col open ws did mode) payload)
  (case mode
    [(c) (c-completion-at path text line col)]
    [else
     (completion-at path text line col
                    #:open open
                    #:workspace ws
                    #:id did)]))

(define completion-global-command-table
  (keys
   [(key 'o 'ctrl) manual-open-command]))

(define completion-command-table
  (keys
   [(key 'up) (make-guarded-command
               #:when (λ (ed state ps) (completion-focused? state ps))
               #:run prev-command)]
   [(key 'down) (make-guarded-command
                 #:when (λ (ed state ps) (completion-focused? state ps))
                 #:run next-command)]
   [(key 'tab) (make-guarded-command
                #:when (λ (ed state ps) (completion-focused? state ps))
                #:run next-command)]
   [(key 'enter) (make-guarded-command
                  #:when (λ (ed state ps) (completion-focused? state ps))
                  #:run accept-command)]
   [(key 'escape) (make-guarded-command
                   #:when (λ (ed state ps) (completion-focused? state ps))
                   #:run cancel-command)]
   [(key 'g 'ctrl) (make-guarded-command
                    #:when (λ (ed state ps) (completion-focused? state ps))
                    #:run cancel-command)]))

(define (make-completion-plugin #:view vid)
  (make-plugin
   #:id 'completion
   #:state (empty-completion-state vid)
   #:key-owner (λ (ed state ps)
                (and (completion-state? ps)
                     (completion-state-open? ps)
                     'completion))
   #:hooks
   (list
    (make-hook #:owner 'completion
               #:id 'changes
               #:operation 'changes
               #:phase 'observe
               #:fn handle-changes))
   #:sync sync-completion!
   #:services (list (service 'completion service-completion))
   #:handle-job handle-job
   #:handle-timer handle-timer
   #:overlays completion-overlays
   #:commands
   (list (command-group 'global completion-global-command-table)
         (command-group 'completion completion-command-table))))
