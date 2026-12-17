#lang racket

;;; rebuild/edit-tui/plugins/completion.rkt —— 补全菜单（纯状态 + timer/job/overlay）
;;;
;;; 状态 = (completion-state vid target-vid target-did target-version prefix
;;;                          candidates index open? request-id timer-id
;;;                          anchor-line anchor-col)
;;; 纯候选计算放在 service 'completion；changes hook 只 schedule timer；
;;; timer handler 打开本地候选并提交 job；job-result 安装最终候选。
;;; 命令通过 guard/key-owner 叠在 focus 之上，guard 失败会回落到 editor 表。

(require (except-in racket/list range)
         racket/string
         "../api/value.rkt"
         "../api/plugin.rkt"
         "../api/query.rkt"
         "../api/layout.rkt"
         "../api/runtime.rkt"
         "../api/edit.rkt"
         "../api/doc.rkt"
         (only-in "../lang/racket/completion/completion.rkt" completion-at)
         (only-in "../lang/c/completion/completion.rkt" c-completion-at))

(provide make-completion-plugin
         completion-plugin-state?
         completion-state-open?
         completion-state-candidates
         completion-state-index)

(define (cstate vid tv td ver prefix cands idx open? req tid al ac)
  (list 'completion-state vid tv td ver prefix cands idx open? req tid al ac))
(define (cstate? x)
  (and (list? x) (= (length x) 13) (eq? (car x) 'completion-state)))
(define (cs-ref ps i) (list-ref ps i))
(define (cs-set ps i v) (list-set ps i v))

(define (completion-plugin-state? x) (cstate? x))
(define (completion-state-open? ps) (and (cstate? ps) (cs-ref ps 8)))
(define (completion-state-candidates ps) (and (cstate? ps) (cs-ref ps 6)))
(define (completion-state-index ps) (and (cstate? ps) (cs-ref ps 7)))

(define (token-char? c)
  (or (char-alphabetic? c) (char-numeric? c)
      (char=? c #\_) (char=? c #\-) (char=? c #\?) (char=? c #\!)))

(define (prefix-before text line col)
  (define lines (string-split text "\n" #:trim? #f))
  (define l (and (< line (length lines)) (list-ref lines line)))
  (cond
    [(not l) ""]
    [else
     (define end (min col (string-length l)))
     (let loop ([i end])
       (cond
         [(<= i 0) (substring l 0 end)]
         [(token-char? (string-ref l (sub1 i))) (loop (sub1 i))]
         [else (substring l i end)]))]))

(define (all-tokens text)
  (regexp-match* #px"[A-Za-z0-9_?!-]+" text))

(define (compute-candidates payload)
  ;; payload : (path mode text line col open prefix)
  (define-values (path mode text line col open prefix) (apply values payload))
  (cond
    [(eq? mode 'racket)
     (with-handlers ([exn:fail? (lambda (_) '())])
       (completion-at path text line col
                      #:open (if (hash? open) open (hash))
                      #:local-only? #t))]
    [(eq? mode 'c)
     (with-handlers ([exn:fail? (lambda (_) '())])
       (c-completion-at path text line col #:local-only? #t))]
    [else
     (define p (or prefix ""))
     (define n (string-length p))
     (cond
       [(zero? n) '()]
       [else
        (define words (remove-duplicates (all-tokens text)))
        (define hits
          (for/list ([w (in-list words)]
                     #:when (and (>= (string-length w) n)
                                 (string=? (substring w 0 n) p)
                                 (not (string=? w p))))
            w))
        (take (sort hits string<?) (min 20 (length hits)))])]))

(define (completion-service payload)
  (compute-candidates payload))

(define (target-info world)
  (define vid (q-focus-view-id world))
  (define did (and vid (q-view-doc-id world vid)))
  (define doc (and did (q-doc world did)))
  (define lines (and doc (doc-lines doc)))
  (define line (and vid (q-view-point-line world vid)))
  (define col (and vid (q-view-point-column world vid)))
  (cond
    [(and vid did doc line col (eq? (doc-role doc) 'user))
     (define r (q-resource-for-doc world did))
     (define path (and r (resource-path r)))
     (define mode (or (q-doc-mode world did) 'text))
     (values vid did (q-doc-version world did) line col (doc-text doc)
             path mode (q-open-texts world))]
    [else (values #f #f #f #f #f #f #f #f #f)]))

(define (close-state ps)
  (if (not (cstate? ps))
      ps
      (cstate (cs-ref ps 1) #f #f #f "" '() 0 #f #f #f 0 0)))

(define (open-state ps vid did ver prefix cands line col)
  (cstate (cs-ref ps 1) vid did ver prefix cands 0
          (pair? cands) #f #f line col))

(define (focused-target? world ps)
  (and (cstate? ps)
       (cs-ref ps 2)
       (equal? (cs-ref ps 2) (q-focus-view-id world))))

(define (sync-completion caps world ps)
  (cond
    [(not (cstate? ps)) (values world ps '())]
    [else
     (define vid (cs-ref ps 1))
     (define open? (cs-ref ps 8))
     (define lines
       (cond
         [(not open?) (list "")]
         [else
          (define cands (cs-ref ps 6))
          (define idx (cs-ref ps 7))
          (for/list ([c (in-list cands)] [i (in-naturals)])
            (if (= i idx) (format "> ~a" c) (format "  ~a" c)))]))
     (define faces (if open? (map (lambda (_) 'completion-item) lines) (list #f)))
     (define-values (w1 fx)
       (world-set-view-content! world vid lines faces))
     (values w1 ps fx)]))

(define (overlay-fn world ps)
  (cond
    [(not (and (cstate? ps) (cs-ref ps 8))) '()]
    [else
     (define r (or (q-content-rect world) (rect 0 0 20 5)))
     (define al (cs-ref ps 11)) (define ac (cs-ref ps 12))
     (list (make-editor-overlay
            (cs-ref ps 1)
            (rect (+ (rect-x r) (max 0 ac))
                  (+ (rect-y r) al 1)
                  (min (rect-w r) 24)
                  (min 8 (max 1 (length (cs-ref ps 6)))))
            #:anchor-view-id (cs-ref ps 2)))] ))

(define (handle-changes caps world ctx ps)
  (define did (change-context-doc-id ctx))
  (cond
    [(not (cstate? ps)) (values world ps '())]
    [else
     ;; 任意用户文本变化：取消旧 timer，180ms 后再算候选
     (define tid0 (cs-ref ps 10))
     (when tid0 (void))
     (define-values (w1 fx1 tid) (schedule-timer! world 180))
     (define ps1 (cs-set (cs-set ps 10 tid) 8 #f))
     (define ps2 (cs-core ps1 did))
     (define fx2 (append (if tid0 (list (effect 'timer/cancel tid0)) '()) fx1))
     (values w1 ps2 fx2)]))

(define (cs-core ps did)
  ;; 保留结构，仅重置 prefix/candidates/index/req
  (cstate (cs-ref ps 1) (cs-ref ps 2) did (cs-ref ps 4) "" '() 0 #f #f (cs-ref ps 10)
          (cs-ref ps 11) (cs-ref ps 12)))

(define (handle-timer caps world ps ev)
  (define tid (list-ref ev 1))
  (cond
    [(not (cstate? ps)) (values world ps '())]
    [(not (equal? tid (cs-ref ps 10))) (values world ps '())]
    [else
     (define ps1 (cs-set ps 10 #f))
     (define-values (vid did ver line col text path mode open)
       (target-info world))
     (cond
       [(not vid) (values world (close-state ps1) '())]
       [else
        (define prefix (prefix-before text line col))
        (cond
          [(string=? prefix "") (values world (close-state ps1) '())]
          [else
           (define payload (list path mode text line col open prefix))
           (define local (compute-candidates payload))
           (define ps2 (cstate (cs-ref ps 1) vid did ver prefix local 0
                               (pair? local) #f #f line col))
           (define-values (w1 fx1 job)
             (submit-job! caps world 'completion payload (list 'completion ver)))
           (define ps3 (cs-set ps2 9 (job-id job)))
           (values w1 ps3 fx1)])])]))

(define (handle-job caps world ps ev)
  (define kind (list-ref ev 2))
  (define result (list-ref ev 3))
  (define id (list-ref ev 1))
  (cond
    [(not (cstate? ps)) (values world ps '())]
    [(not (eq? kind 'completion)) (values world ps '())]
    [(not (equal? id (cs-ref ps 9))) (values world ps '())]
    [(not (list? result)) (values world (close-state ps) '())]
    [else
     (define cands result)
     (define ps* (cstate (cs-ref ps 1) (cs-ref ps 2) (cs-ref ps 3)
                         (cs-ref ps 4) (cs-ref ps 5) cands 0
                         (pair? cands) #f #f (cs-ref ps 11) (cs-ref ps 12)))
     (values world ps* '())]))

(define (move-index ps step)
  (define n (length (cs-ref ps 6)))
  (if (zero? n)
      ps
      (cs-set ps 7 (modulo (+ (cs-ref ps 7) step) n))))

(define (accept-command caps world ps)
  (define vid (cs-ref ps 2))
  (define cands (cs-ref ps 6))
  (define idx (cs-ref ps 7))
  (define cand (and (pair? cands) (< idx (length cands)) (list-ref cands idx)))
  (cond
    [(not cand) (values world (close-state ps) '())]
    [else
     (define line (q-view-point-line world vid))
     (define col (q-view-point-column world vid))
     (define prefix (cs-ref ps 5))
     (define start (max 0 (- col (string-length prefix))))
     (define r (range (point line start) (point line col)))
     (define-values (w1 fx1)
       (surface-replace-range! caps world vid r cand))
     (values w1 (close-state ps) fx1)]))

(define (guarded-open vid world ps)
  (and (focused-target? world ps) (cs-ref ps 8)))

(define (make-completion-plugin #:view vid)
  (define commands
    (list
     (command-group
      'completion
      (keys
       [(key 'up)
        (make-guarded-command #:when (lambda (caps world ps) (guarded-open vid world ps))
                              #:run (lambda (caps world ps)
                                      (values world (move-index ps -1) '())))]
       [(key 'down)
        (make-guarded-command #:when (lambda (caps world ps) (guarded-open vid world ps))
                              #:run (lambda (caps world ps)
                                      (values world (move-index ps 1) '())))]
       [(key 'tab)
        (make-guarded-command #:when (lambda (caps world ps) (guarded-open vid world ps))
                              #:run (lambda (caps world ps)
                                      (values world (move-index ps 1) '())))]
       [(key 'enter)
        (make-guarded-command #:when (lambda (caps world ps) (guarded-open vid world ps))
                              #:run (lambda (caps world ps) (accept-command caps world ps)))]
       [(key 'escape)
        (make-guarded-command #:when (lambda (caps world ps) (guarded-open vid world ps))
                              #:run (lambda (caps world ps)
                                      (values world (close-state ps) '())))]
       [(key 'g 'ctrl)
        (make-guarded-command #:when (lambda (caps world ps) (guarded-open vid world ps))
                              #:run (lambda (caps world ps)
                                      (values world (close-state ps) '())))]))))
  (make-plugin
   #:id 'completion
   #:state (cstate vid #f #f #f "" '() 0 #f #f #f 0 0)
   #:commands commands
   #:sync sync-completion
   #:overlays overlay-fn
   #:key-owner (lambda (world ps)
                 (and (cstate? ps)
                      (cs-ref ps 8)
                      (equal? (cs-ref ps 2) (q-focus-view-id world))
                      'completion))
   #:services (list (service 'completion completion-service))
   #:hooks
   (list (make-hook #:owner 'completion #:id 'retrigger
                    #:operation 'changes #:phase 'observe #:priority 50
                    #:fn handle-changes))
   #:handle-timer handle-timer
   #:handle-job handle-job))
