#lang racket

;;; rebuild/edit-tui/plugins/filetree.rkt —— 文件树（纯状态 + job effect）
;;;
;;; 插件不在 sync 里读磁盘：它只提交 filetree-scan job（由 host shell 的
;;; effectful service 执行），job result 回来后再更新纯状态 / UI 投影。

(require (except-in racket/list range)
         racket/path
         racket/string
         "../api/value.rkt"
         "../api/plugin.rkt"
         "../api/query.rkt"
         "../api/layout.rkt"
         "../api/runtime.rkt"
         "../api/doc.rkt"
         "../api/session.rkt")

(provide make-filetree-plugin
         filetree-plugin-state?
         filetree-state-rows)

;; state = (filetree-state vid root expanded show-hidden? rows pending-job-id scan-key)
(define (ft-state vid root expanded show-hidden rows pending scan-key)
  (list 'filetree-state vid root expanded show-hidden rows pending scan-key))
(define (filetree-plugin-state? ps)
  (and (list? ps) (= (length ps) 8) (eq? (car ps) 'filetree-state)))
(define (ft-vid ps) (list-ref ps 1))
(define (ft-root ps) (list-ref ps 2))
(define (ft-expanded ps) (list-ref ps 3))
(define (ft-hidden? ps) (list-ref ps 4))
(define (ft-rows ps) (list-ref ps 5))
(define (ft-pending ps) (list-ref ps 6))
(define (ft-key ps) (list-ref ps 7))
(define (filetree-state-rows ps) (and (filetree-plugin-state? ps) (ft-rows ps)))

(define (ft-set ps idx val)
  (list-set ps idx val))

(define (row-path row) (list-ref row 0))
(define (row-kind row) (list-ref row 1))
(define (row-text row) (list-ref row 2))
(define (row-depth row) (list-ref row 3))

(define (project-rows rows expanded opened)
  (for/list ([row (in-list rows)])
    (define path (row-path row))
    (define kind (row-kind row))
    (define name (let ([p (file-name-from-path (string->path path))])
                   (if p (path->string p) path)))
    (define indent (make-string (* 2 (row-depth row)) #\space))
    (define label (if (eq? kind 'root)
                      path
                      (string-append indent name)))
    (define face
      (case kind
        [(root) 'filetree-root]
        [(dir) 'filetree-dir]
        [else (if (hash-has-key? opened path)
                  'filetree-open
                  'filetree-file)]))
    (list face label kind path)))

(define (rows->faces rows) (map car rows))
(define (rows->lines rows) (map cadr rows))

(define (ft-focused? world ps vid)
  (eq? (q-focus-view-id world) vid))

(define (current-row world ps vid)
  (define rows (ft-rows ps))
  (define line (q-view-point-line world vid))
  (and (exact-nonnegative-integer? line)
       (< line (length rows))
       (list-ref rows line)))

(define (opened-paths world)
  (resources-opened-paths (q-resources world)))

(define (ft-write-view world ps rows)
  (define proj (project-rows rows (ft-expanded ps) (opened-paths world)))
  (define-values (w2 fx)
    (world-set-view-content! world (ft-vid ps)
                             (rows->lines proj)
                             (rows->faces proj)))
  (values w2 ps fx))

(define (sync-filetree caps world ps)
  (cond
    [(not (filetree-plugin-state? ps)) (values world ps '())]
    [else
     (define key (list (ft-root ps) (ft-expanded ps) (ft-hidden? ps)))
     (cond
       [(and (ft-pending ps)
             (let ([j (job-find (q-jobs world) (ft-pending ps))])
               (and j #t)))
        (values world ps '())]
       [(equal? key (ft-key ps))
        (values world ps '())]
       [else
        (define payload (list (ft-root ps) (ft-expanded ps) (ft-hidden? ps)))
        (define-values (w1 fx job)
          (submit-job! caps world 'filetree-scan payload (list 'filetree key)))
        (define ps* (ft-set (ft-set ps 6 (job-id job)) 7 key))
        (values w1 ps* fx)])]))

(define (handle-filetree-job caps world ps ev)
  (define kind (list-ref ev 2))
  (define result (list-ref ev 3))
  (define tag (list-ref ev 4))
  (cond
    [(not (filetree-plugin-state? ps)) (values world ps '())]
    [(not (eq? kind 'filetree-scan)) (values world ps '())]
    [(not (and (pair? tag) (eq? (car tag) 'filetree))) (values world ps '())]
    [(and (ft-pending ps) (not (equal? (list-ref ev 1) (ft-pending ps))))
     (values world ps '())]
    [(job-error? result)
     (define ps* (ft-set ps 6 #f))
     (values world ps* '())]
    [(not (list? result))
     (define ps* (ft-set ps 6 #f))
     (values world ps* '())]
    [else
     (define rows (if (list? result) result '()))
     (define ps* (ft-set (ft-set ps 5 rows) 6 #f))
     (ft-write-view world ps* rows)]))

(define (enter-command caps world ps vid)
  (define row (current-row world ps vid))
  (cond
    [(not row) (values (flash-world world "filetree: no line") ps '())]
    [(eq? (row-kind row) 'file)
     (values world ps (list (action 'open-file (row-path row))))]
    [else
     ;; root / dir：切换展开
     (define key (row-path row))
     (define exp (ft-expanded ps))
     (define exp* (if (hash-has-key? exp key)
                      (hash-remove exp key)
                      (hash-set exp key #t)))
     (values world (ft-set ps 3 exp*) '())]))

(define (refresh-command caps world ps vid)
  (values (flash-world world "filetree refreshed")
          (ft-set (ft-set ps 6 #f) 7 #f)
          '()))

(define (toggle-hidden-command caps world ps vid)
  (values world (ft-set (ft-set ps 4 (not (ft-hidden? ps))) 7 #f) '()))

(define (make-filetree-plugin #:view vid #:root [root (current-directory)])
  (define root* (path->string (simplify-path (path->complete-path root))))
  (make-plugin
   #:id 'filetree
   #:state (ft-state vid root*
                     (hash root* #t) #t '() #f #f)
   #:command-scope 'filetree
   #:view-scopes (hash vid 'filetree)
   #:commands
   (keys
    [(key 'enter)
     (make-guarded-command
      #:when (lambda (caps world ps) (ft-focused? world ps vid))
      #:run (lambda (caps world ps) (enter-command caps world ps vid)))]
    [(key 'r 'ctrl)
     (make-guarded-command
      #:when (lambda (caps world ps) (ft-focused? world ps vid))
      #:run (lambda (caps world ps) (refresh-command caps world ps vid)))]
    [(key 'h 'ctrl)
     (make-guarded-command
      #:when (lambda (caps world ps) (ft-focused? world ps vid))
      #:run (lambda (caps world ps) (toggle-hidden-command caps world ps vid)))])
   #:sync sync-filetree
   #:handle-job handle-filetree-job))
