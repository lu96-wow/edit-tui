#lang racket

;;; rebuild/edit-tui/plugins/completion.rkt —— 补全菜单（纯状态 + timer/job/overlay）
;;;
;;; 流程：
;;;   changes -> 取消旧 timer，schedule 180ms（接受候选后的下一次变化被 suppress）
;;;   timer   -> 本地候选同步开菜单 + 提交 completion job
;;;   job     -> 校验 request-id，更新候选 / docs 联动
;;;   菜单    -> overlay 显示候选；Up/Down/Tab/Enter/Esc；C-o 手动打开
;;;
;;; Racket 候选来自 workspace 跨 buffer 分析 / require 导出；C 支持 include 上下文。

(require (except-in racket/list range)
         racket/string
         "../api/value.rkt"
         "../api/plugin.rkt"
         "../api/query.rkt"
         "../api/layout.rkt"
         "../api/runtime.rkt"
         "../api/edit.rkt"
         "../api/doc.rkt"
         "../api/session.rkt"
         "../model/coords.rkt"
         (only-in "../lang/racket/parse/codec.rkt" workspace->sexpr sexpr->workspace)
         (only-in "../lang/racket/api.rkt"
                  completion-prefix completion-at completion-insert-text
                  workspace-doc)
         (only-in "../lang/c/api.rkt"
                  c-completion-prefix c-completion-at c-include-context?))

(provide make-completion-plugin
         completion-plugin-state?
         completion-state-open?
         completion-state-candidates
         completion-state-index
         completion-service)

;; state =
;; (completion-state view-id target-vid target-did target-version prefix
;;                   candidates index open? request-id timer-id
;;                   anchor-line anchor-col suppress-next? popup-rect inner-width)
;; popup-rect = #f | (x y w h)  （纯数据，不进 world 非序列化结构）
(define (cstate vid tv td ver prefix cands idx open? req tid al ac suppress popup inner)
  (list 'completion-state vid tv td ver prefix cands idx open? req tid al ac suppress popup inner))
(define (cstate? x)
  (and (list? x) (= (length x) 16) (eq? (car x) 'completion-state)))
(define (cs-ref ps i) (list-ref ps i))
(define (cs-set ps i v) (list-set ps i v))
(define (cs-set-many ps kvs)
  (for/fold ([p ps]) ([kv (in-list kvs)])
    (cs-set p (car kv) (cdr kv))))

(define (completion-plugin-state? x) (cstate? x))
(define (completion-state-open? ps) (and (cstate? ps) (cs-ref ps 8)))
(define (completion-state-candidates ps) (and (cstate? ps) (cs-ref ps 6)))
(define (completion-state-index ps) (and (cstate? ps) (cs-ref ps 7)))

(define (empty-cstate vid)
  (cstate vid #f #f #f "" '() 0 #f #f #f 0 0 #f #f 1))

(define (rect->data r) (and r (list (rect-x r) (rect-y r) (rect-w r) (rect-h r))))
(define (data->rect x)
  (and (list? x) (= (length x) 4)
       (apply rect x)))

;;; ════════════════ 候选计算（纯；service 与本地首屏共用） ════════════════

;; payload = (list mode path text line col open ws-data did local-only?)
(define (compute-candidates payload)
  (define-values (mode path text line col open ws-data did local-only?)
    (apply values payload))
  (define ws (and ws-data (sexpr->workspace ws-data)))
  (with-handlers ([exn:fail? (lambda (_) '())])
    (case mode
      [(c) (c-completion-at path text line col #:local-only? local-only?)]
      [(racket)
       (completion-at path text line col
                      #:open (if (hash? open) open (hash))
                      #:workspace ws
                      #:id did
                      #:local-only? local-only?)]
      [else '()])))

(define (completion-service payload) (compute-candidates payload))
(define completion-service-obj (service 'completion completion-service))

;; 候选可以包含 prefix 本身；只有存在“更长/其他候选”时才弹菜单。
(define (has-other-candidates? candidates prefix)
  (for/or ([c (in-list candidates)])
    (not (string=? c prefix))))

;;; ════════════════ 目标 / 前缀 ════════════════

(define (current-target world)
  (define vid (q-focus-view-id world))
  (define did (and vid (q-view-doc-id world vid)))
  (define doc (and did (q-doc world did)))
  (define mode (and did (q-doc-mode world did)))
  (and vid did doc
       (eq? (doc-role doc) 'user)
       (memq mode '(racket c))
       (list vid did mode)))

(define (target-info world)
  (define-values (vid did mode)
    (let ([t (current-target world)])
      (if t (apply values t) (values #f #f #f))))
  (cond
    [(not vid) (values #f #f #f #f #f #f #f #f #f #f #f)]
    [else
     (define doc (q-doc world did))
     (define res (q-resource-for-doc world did))
     (define ws (q-workspace world))
     (define open (if (and ws (workspace-doc ws did)) (hash) (q-open-texts world)))
     (values vid did (q-doc-version world did)
             (q-view-point-line world vid)
             (q-view-point-column world vid)
             (doc-text doc)
             (and res (resource-path res))
             mode open ws)]))

(define (prefix-at world vid mode)
  (define text (q-view-text world vid))
  (define line (q-view-point-line world vid))
  (define col (q-view-point-column world vid))
  (cond
    [(or (not text) (not line) (not col)) #f]
    [(eq? mode 'c) (c-completion-prefix text line col)]
    [else (completion-prefix text line col)]))

(define (empty-prefix-ok? world vid mode)
  (and (eq? mode 'c)
       (let ([text (q-view-text world vid)]
             [line (q-view-point-line world vid)]
             [col (q-view-point-column world vid)])
         (and text line col (c-include-context? text line col)))))

(define (close-state ps)
  (if (not (cstate? ps))
      ps
      (cs-set-many ps (list (cons 6 '()) (cons 7 0) (cons 8 #f)
                            (cons 9 #f) (cons 10 #f) (cons 14 #f)
                            (cons 15 1)))))

(define (focused-target? world ps)
  (and (cstate? ps)
       (cs-ref ps 8)
       (cs-ref ps 2)
       (equal? (cs-ref ps 2) (q-focus-view-id world))))

;;; ════════════════ 打开 / 提交 job ════════════════

(define (open-completion! caps world ps vid did mode)
  (cond
    [(not (cstate? ps)) (values world ps '())]
    [else
     (define doc (q-doc world did))
     (define version (and doc (doc-version doc)))
     (define prefix (prefix-at world vid mode))
     (cond
       [(or (not prefix)
            (and (zero? (string-length prefix))
                 (not (empty-prefix-ok? world vid mode))))
        (values world (close-state ps) '())]
       [else
        (define line (q-view-point-line world vid))
        (define col (q-view-point-column world vid))
        (define res (q-resource-for-doc world did))
        (define path (and res (resource-path res)))
        (define ws (q-workspace world))
        (define open (if (and ws (workspace-doc ws did)) (hash) (q-open-texts world)))
        (define ws-data (and ws (workspace->sexpr ws)))
        (define local-payload
          (list mode path (doc-text doc) line col open ws-data did #t))
        (define local (compute-candidates local-payload))
        (define open? (has-other-candidates? local prefix))
        (define c1
          (cstate (cs-ref ps 1) vid did version prefix local 0 open?
                  #f #f line col #f #f 1))
        (define full-payload
          (list mode path (doc-text doc) line col open ws-data did #f))
        (define-values (w1 fx1 job)
          (submit-job! caps world 'completion full-payload
                       (list 'completion version)))
        (define actions
          (if (and open? (pair? local))
              (list (action 'docs/show (car local)))
              '()))
        (values w1
                (cs-set c1 9 (job-id job))
                (append fx1 actions))])]))

;;; ════════════════ timer ════════════════

(define (handle-timer caps world ps ev)
  (define tid (list-ref ev 1))
  (cond
    [(not (cstate? ps)) (values world ps '())]
    [(not (equal? tid (cs-ref ps 10))) (values world ps '())]
    [else
     (define ps1 (cs-set ps 10 #f))
     (cond
       [(or (q-input world) (q-modal world)) (values world ps1 '())]
       [else
        (define target (current-target world))
        (cond
          [(not target) (values world (close-state ps1) '())]
          [else
           (define-values (vid did mode) (apply values target))
           (open-completion! caps world ps1 vid did mode)])])]))

;;; ════════════════ changes hook ════════════════

(define (handle-changes caps world ctx ps)
  (cond
    [(not (cstate? ps)) (values world ps '())]
    [(cs-ref ps 13)
     (values world (cs-set ps 13 #f) '())]
    [else
     (define did (change-context-doc-id ctx))
     (define version (change-context-version ctx))
     (define fvid (q-focus-view-id world))
     (define fdid (and fvid (q-view-doc-id world fvid)))
     (cond
       [(or (not fvid) (not (equal? did fdid))) (values world ps '())]
       [else
        (define ps1
          (if (cs-ref ps 8)
              (cs-set-many ps (list (cons 4 version)
                                    (cons 11 (q-view-point-line world (cs-ref ps 2)))
                                    (cons 12 (q-view-point-column world (cs-ref ps 2)))))
              (cs-set-many ps (list (cons 2 fvid)
                                    (cons 3 did)
                                    (cons 4 version)
                                    (cons 11 (q-view-point-line world fvid))
                                    (cons 12 (q-view-point-column world fvid))))))
        (define mode (q-doc-mode world did))
        (cond
          [(not (memq mode '(racket c)))
           (define old-tid (cs-ref ps1 10))
           (values world (cs-set ps1 10 #f)
                   (if old-tid (list (effect 'timer/cancel old-tid)) '()))]
          [else
           (define old-tid (cs-ref ps1 10))
           (define-values (w1 fx1 tid) (schedule-timer! world 180))
           (define ps2 (cs-set ps1 10 tid))
           (values w1 ps2
                   (append (if old-tid (list (effect 'timer/cancel old-tid)) '())
                           fx1))])])]))

;;; ════════════════ job handler ════════════════

(define (handle-job caps world ps ev)
  (define kind (list-ref ev 2))
  (define result (list-ref ev 3))
  (define id (list-ref ev 1))
  (cond
    [(not (cstate? ps)) (values world ps '())]
    [(not (eq? kind 'completion)) (values world ps '())]
    [(not (equal? id (cs-ref ps 9))) (values world ps '())]
    [(job-error? result)
     (values world (cs-set ps 9 #f) '())]
    [(not (and (list? result) (andmap string? result)))
     (values world (cs-set ps 9 #f) '())]
    [(null? result)
     (values world (close-state (cs-set ps 9 #f)) '())]
    [else
     (define prefix (cs-ref ps 5))
     (define old-idx (cs-ref ps 7))
     (define idx (min old-idx (sub1 (length result))))
     (define open? (has-other-candidates? result prefix))
     (define ps*
       (cs-set-many (cs-set ps 9 #f)
                    (list (cons 6 result) (cons 7 idx) (cons 8 open?))))
     (define actions
       (if open?
           (list (action 'docs/show (list-ref result idx)))
           '()))
     (values world ps* actions)]))

;;; ════════════════ popup 几何 / 视图同步 ════════════════

(define (fit-line s width)
  (define w (max 0 width))
  (define out
    (let loop ([cs (string->list s)] [used 0] [acc '()])
      (cond
        [(null? cs) (list->string (reverse acc))]
        [else
         (define cw (char-display-width (car cs)))
         (cond
           [(> (+ used cw) w) (list->string (reverse acc))]
           [else (loop (cdr cs) (+ used cw) (cons (car cs) acc))])])))
  (define used (string-display-width out))
  (string-append out (make-string (max 0 (- w used)) #\space)))

(define (popup-geometry world ps)
  (define content (q-content-rect world))
  (define vid (cs-ref ps 2))
  (define cands (cs-ref ps 6))
  (define pos (and content vid
                   (world-view-point->screen world vid
                                             (cs-ref ps 11)
                                             (cs-ref ps 12))))
  (cond
    [(or (not content) (not pos) (null? cands)) #f]
    [else
     (define max-w
       (for/fold ([m 1]) ([x (in-list cands)])
         (max m (string-display-width x))))
     (define outer-w (max 4 (min (+ max-w 2) (rect-w content))))
     (define inner-w (max 1 (- outer-w 2)))
     (define cursor-x (+ (rect-x content) (cdr pos)))
     (define cursor-y (+ (rect-y content) (car pos)))
     (define below-y (add1 cursor-y))
     (define below-space (max 0 (- (rect-bottom content) below-y)))
     (define above-space (max 0 (- cursor-y (rect-y content))))
     (define desired (length cands))
     (define below-cap (max 0 (- below-space 2)))
     (define above-cap (max 0 (- above-space 2)))
     (define use-below?
       (cond
         [(>= below-cap desired) #t]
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
        (define y (if use-below?
                      below-y
                      (- cursor-y outer-h)))
        (define y* (max (rect-y content)
                        (min y (- (rect-bottom content) outer-h))))
        (values (rect x y* outer-w outer-h) inner-w)])]))

(define (sync-completion caps world ps)
  (cond
    [(not (cstate? ps)) (values world ps '())]
    [(not (cs-ref ps 8))
     (define ps* (if (cs-ref ps 14)
                     (cs-set-many ps (list (cons 14 #f) (cons 15 1)))
                     ps))
     (define-values (w1 _fx1)
       (world-set-view-content! world (cs-ref ps 1) '("") (list #f)))
     (values w1 ps* '())]
    [else
     (define vid (cs-ref ps 2))
     (define did (cs-ref ps 3))
     (define version (and did (q-doc-version world did)))
     (define line (and vid (q-view-point-line world vid)))
     (define col (and vid (q-view-point-column world vid)))
     (define fvid (q-focus-view-id world))
     (cond
       [(or (not vid) (not version) (not line) (not col))
        (values world (close-state ps) '())]
       [(not (equal? version (cs-ref ps 4)))
        (values world (close-state ps) '())]
       [(or (not (equal? line (cs-ref ps 11)))
            (not (equal? col (cs-ref ps 12))))
        (values world (close-state ps) '())]
       [(and fvid (not (equal? fvid vid)))
        (values world (close-state ps) '())]
       [else
        (define-values (r inner-w) (popup-geometry world ps))
        (cond
          [(not r)
           (values world
                   (cs-set-many ps (list (cons 14 #f) (cons 15 1)))
                   '())]
          [else
           (define cands (cs-ref ps 6))
           (cond
             [(null? cands) (values world (close-state ps) '())]
             [else
              (define lines
                (for/list ([x (in-list cands)]) (fit-line x inner-w)))
              (define idx (min (cs-ref ps 7) (sub1 (length lines))))
              (define faces
                (for/list ([i (in-range (length lines))])
                  (if (= i idx) 'completion-selected 'completion)))
              (define ps*
                (cs-set-many ps
                             (list (cons 7 idx)
                                   (cons 14 (rect->data r))
                                   (cons 15 inner-w))))
              (define-values (w1 _fx1)
                (world-set-view-content! world (cs-ref ps 1) lines faces))
              (define-values (w2 _fx2)
                (world-set-view-cursor! w1 (cs-ref ps 1) idx #:column 0))
              (values w2 ps* '())])])])]))

;;; ════════════════ 命令 ════════════════

(define (move-index ps step)
  (define n (length (cs-ref ps 6)))
  (if (zero? n)
      ps
      (cs-set ps 7 (modulo (+ (cs-ref ps 7) step) n))))

(define (move-selection caps world ps step)
  (cond
    [(or (not (cstate? ps))
         (not (cs-ref ps 8))
         (null? (cs-ref ps 6)))
     (values world ps '())]
    [else
     (define ps* (move-index ps step))
     (define idx (cs-ref ps* 7))
     (values world ps*
             (list (action 'docs/show (list-ref (cs-ref ps* 6) idx))))]))

(define (accept-command caps world ps)
  (define cands (cs-ref ps 6))
  (define idx (cs-ref ps 7))
  (define cand (and (pair? cands) (< idx (length cands)) (list-ref cands idx)))
  (cond
    [(not cand)
     (values world (close-state ps) '())]
    [else
     (define vid (cs-ref ps 2))
     (define prefix (cs-ref ps 5))
     (define ins (completion-insert-text cand prefix))
     (define ps* (cs-set-many (close-state ps)
                              (list (cons 13 #t))))
     (cond
       [(zero? (string-length ins)) (values world ps* '())]
       [else
        (define-values (w1 fx1)
          (surface-insert! caps world vid ins))
        (values w1 ps* fx1)])]))

(define (manual-open-command caps world ps)
  (define target (current-target world))
  (cond
    [(not target)
     (values (flash-world world "completion: focus is not Racket/C editor") ps '())]
    [else
     (define-values (vid did mode) (apply values target))
     (open-completion! caps world ps vid did mode)]))

;;; ════════════════ overlay / plugin ════════════════

(define (overlay-fn world ps)
  (cond
    [(not (and (cstate? ps) (cs-ref ps 8) (cs-ref ps 14))) '()]
    [else
     (define r (data->rect (cs-ref ps 14)))
     (define target-vid (cs-ref ps 2))
     (cond
       [(or (not r) (not (equal? (q-focus-view-id world) target-vid))) '()]
       [else
        (list (make-editor-overlay (cs-ref ps 1) r
                                   #:anchor-view-id target-vid
                                   #:face 'float-border
                                   #:deep 100
                                   #:weight 100))])]))

(define (guarded-open world ps)
  (focused-target? world ps))

(define (make-completion-plugin #:view vid)
  (define commands
    (list
     (command-group
      'global
      (keys
       [(key 'o 'ctrl) manual-open-command]))
     (command-group
      'completion
      (keys
       [(key 'up)
        (make-guarded-command #:when (lambda (caps world ps) (guarded-open world ps))
                              #:run (lambda (caps world ps)
                                      (move-selection caps world ps -1)))]
       [(key 'down)
        (make-guarded-command #:when (lambda (caps world ps) (guarded-open world ps))
                              #:run (lambda (caps world ps)
                                      (move-selection caps world ps 1)))]
       [(key 'tab)
        (make-guarded-command #:when (lambda (caps world ps) (guarded-open world ps))
                              #:run (lambda (caps world ps)
                                      (move-selection caps world ps 1)))]
       [(key 'enter)
        (make-guarded-command #:when (lambda (caps world ps) (guarded-open world ps))
                              #:run (lambda (caps world ps)
                                      (accept-command caps world ps)))]
       [(key 'escape)
        (make-guarded-command #:when (lambda (caps world ps) (guarded-open world ps))
                              #:run (lambda (caps world ps)
                                      (values world (close-state ps) '())))]
       [(key 'g 'ctrl)
        (make-guarded-command #:when (lambda (caps world ps) (guarded-open world ps))
                              #:run (lambda (caps world ps)
                                      (values world (close-state ps) '())))]))))
  (make-plugin
   #:id 'completion
   #:state (empty-cstate vid)
   #:commands commands
   #:sync sync-completion
   #:overlays overlay-fn
   #:key-owner (lambda (world ps)
                 (and (cstate? ps)
                      (cs-ref ps 8)
                      'completion))
   #:services (list completion-service-obj)
   #:hooks
   (list (make-hook #:owner 'completion #:id 'retrigger
                    #:operation 'changes #:phase 'observe #:priority 50
                    #:fn handle-changes))
   #:handle-timer handle-timer
   #:handle-job handle-job))
