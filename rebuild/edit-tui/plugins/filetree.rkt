#lang racket

;;; rebuild/edit-tui/plugins/filetree.rkt —— 文件树（纯状态 + 异步 scan/search job）
;;;
;;; 插件不在 sync 里读磁盘：目录扫描与递归查找都提交 host-equivalent job，
;;; job result 回纯状态后再更新投影 / 光标。查找结果展开祖先目录，并在下一次
;;; scan 完成后把光标定位到目标行。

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
         filetree-state-rows
         filetree-state-find-query
         filetree-state-find-matches
         filetree-state-find-index
         filetree-state-find-truncated?
         filetree-state-expanded
         filetree-state-pending-cursor)

;; state =
;; (filetree-state vid root expanded show-hidden? rows pending-scan scan-key
;;                 find-query find-stale? find-pending find-matches find-index
;;                 find-truncated? pending-cursor pending-column)
(define ft-fields 16)
(define (ft-state vid root expanded show-hidden rows pending key
                 find-query find-stale? find-pending find-matches find-index
                 find-truncated? pending-cursor pending-column)
  (list 'filetree-state vid root expanded show-hidden rows pending key
        find-query find-stale? find-pending find-matches find-index
        find-truncated? pending-cursor pending-column))
(define (filetree-plugin-state? ps)
  (and (list? ps) (= (length ps) ft-fields) (eq? (car ps) 'filetree-state)))
(define (ft-vid ps) (list-ref ps 1))
(define (ft-root ps) (list-ref ps 2))
(define (ft-expanded ps) (list-ref ps 3))
(define (ft-hidden? ps) (list-ref ps 4))
(define (ft-rows ps) (list-ref ps 5))
(define (ft-pending ps) (list-ref ps 6))
(define (ft-key ps) (list-ref ps 7))
(define (ft-find-query ps) (list-ref ps 8))
(define (ft-find-stale? ps) (list-ref ps 9))
(define (ft-find-pending ps) (list-ref ps 10))
(define (ft-find-matches ps) (list-ref ps 11))
(define (ft-find-index ps) (list-ref ps 12))
(define (ft-find-truncated? ps) (list-ref ps 13))
(define (ft-pending-cursor ps) (list-ref ps 14))
(define (ft-pending-column ps) (list-ref ps 15))
(define (ft-set ps idx val) (list-set ps idx val))
(define (ft-set-many ps . pairs)
  (for/fold ([p ps]) ([kv (in-list pairs)])
    (ft-set p (car kv) (cdr kv))))

(define filetree-state-rows (lambda (ps) (and (filetree-plugin-state? ps) (ft-rows ps))))
(define filetree-state-find-query (lambda (ps) (and (filetree-plugin-state? ps) (ft-find-query ps))))
(define filetree-state-find-matches (lambda (ps) (and (filetree-plugin-state? ps) (ft-find-matches ps))))
(define filetree-state-find-index (lambda (ps) (and (filetree-plugin-state? ps) (ft-find-index ps))))
(define filetree-state-find-truncated? (lambda (ps) (and (filetree-plugin-state? ps) (ft-find-truncated? ps))))
(define filetree-state-expanded (lambda (ps) (and (filetree-plugin-state? ps) (ft-expanded ps))))
(define filetree-state-pending-cursor (lambda (ps) (and (filetree-plugin-state? ps) (ft-pending-cursor ps))))

(define (row-path row) (list-ref row 0))
(define (row-kind row) (list-ref row 1))

(define (project-rows rows expanded opened)
  (for/list ([row (in-list rows)])
    (define path (row-path row))
    (define kind (row-kind row))
    (define name (let ([p (file-name-from-path (string->path path))])
                   (if p (path->string p) path)))
    (define indent (make-string (* 2 (list-ref row 3)) #\space))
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

(define (find-line rows path)
  (for/first ([row (in-list rows)] [i (in-naturals)]
              #:when (equal? (row-path row) path))
    i))

(define (write-ft-view world ps rows)
  (define proj (project-rows rows (ft-expanded ps) (opened-paths world)))
  (define-values (w2 fx)
    (world-set-view-content! world (ft-vid ps)
                             (map cadr proj)
                             (map car proj)))
  (define path (ft-pending-cursor ps))
  (cond
    [(not path)
     (values w2 ps fx)]
    [else
     (define line (find-line rows path))
     (cond
       [(not line)
        (values w2 (ft-set-many ps (cons 14 #f) (cons 15 #f)) fx)]
       [else
        (define-values (w3 fx2)
          (world-set-view-cursor! w2 (ft-vid ps) line
                                  #:column (or (ft-pending-column ps) 0)))
        (values w3 (ft-set-many ps (cons 14 #f) (cons 15 #f))
                (append fx fx2))])]))

;;; ════════════════ 查找：路径展开 ════════════════

;; root 下 path 的祖先目录（含 root，不含 path 本身）；root 外 -> #f。
(define (path-ancestors root path)
  (define rel (with-handlers ([exn:fail? (lambda (_u) #f)])
                (find-relative-path (string->path root) (string->path path))))
  (define rel-str (and rel (path->string rel)))
  (cond
    [(or (not rel)
         (absolute-path? rel)
         (regexp-match? #rx"^\\.\\.[/\\\\]" rel-str))
     #f]
    [else
     (define parts (explode-path rel))
     (define dirs (drop-right parts 1))
     (let loop ([parts dirs]
                [prefix (string->path root)]
                [acc (list root)])
       (cond
         [(null? parts) (reverse acc)]
         [else
          (define next (build-path prefix (car parts)))
          (loop (cdr parts) next (cons (path->string next) acc))]))]))

(define (expand-parents expanded root path)
  (define dirs (path-ancestors root path))
  (if (not dirs)
      expanded
      (for/fold ([h expanded]) ([d (in-list dirs)])
        (hash-set h d #t))))

(define (clear-find-state ps)
  (ft-set-many ps
               (cons 8 #f) (cons 9 #f) (cons 10 #f)
               (cons 11 '()) (cons 12 0) (cons 13 #f)))

(define (find-tag ps)
  (list 'filetree-find (ft-root ps) (ft-find-query ps) (ft-hidden? ps)))

;;; ════════════════ sync：scan + search ════════════════

(define (sync-scan caps world ps)
  (define key (list (ft-root ps) (ft-expanded ps) (ft-hidden? ps)))
  (cond
    [(and (ft-pending ps)
          (job-find (q-jobs world) (ft-pending ps)))
     (values world ps '())]
    [(equal? key (ft-key ps))
     (values world ps '())]
    [else
     (define payload (list (ft-root ps) (ft-expanded ps) (ft-hidden? ps)))
     (define-values (w1 fx job)
       (submit-job! caps world 'filetree-scan payload (list 'filetree-scan key)))
     (values w1 (ft-set-many ps (cons 6 (job-id job)) (cons 7 key)) fx)]))

(define (sync-find caps world ps)
  (define q (ft-find-query ps))
  (cond
    [(or (not q) (string=? q ""))
     (values world ps '())]
    [(not (ft-find-stale? ps))
     (values world ps '())]
    [(ft-find-pending ps)
     (values world ps '())]
    [else
     (define payload (list (ft-root ps) q (ft-hidden? ps)))
     (define tag (find-tag ps))
     (define-values (w1 fx job)
       (submit-job! caps world 'filetree-search payload tag))
     (values w1 (ft-set ps 10 tag) fx)]))

(define (sync-filetree caps world ps)
  (cond
    [(not (filetree-plugin-state? ps)) (values world ps '())]
    [else
     (define-values (w1 ps1 fx1) (sync-scan caps world ps))
     (define-values (w2 ps2 fx2) (sync-find caps w1 ps1))
     (values w2 ps2 (append fx1 fx2))]))

;;; ════════════════ job result ════════════════

(define (handle-scan-result caps world ps ev)
  (define id (list-ref ev 1))
  (define result (list-ref ev 3))
  (define tag (list-ref ev 4))
  (cond
    [(and (ft-pending ps) (not (equal? id (ft-pending ps))))
     (values world ps '())]
    [(job-error? result)
     (values (flash-world world "filetree scan failed")
             (ft-set ps 6 #f) '())]
    [(not (and (pair? tag) (eq? (car tag) 'filetree-scan)
               (equal? (cadr tag) (ft-key ps))))
     (values world (ft-set ps 6 #f) '())]
    [(not (list? result))
     (values world (ft-set ps 6 #f) '())]
    [else
     (define rows (if (list? result) result '()))
     (define ps* (ft-set-many ps (cons 5 rows) (cons 6 #f)))
     (write-ft-view world ps* rows)]))

(define (search-message world query matches truncated?)
  (cond
    [(null? matches) (flash-world world (format "find: no match: ~a" query))]
    [truncated? (flash-world world (format "find: ~a+ matches" 200))]
    [else world]))

(define (apply-search-result caps world ps query matches truncated?)
  (define base
    (ft-set-many ps
                 (cons 10 #f) (cons 9 #f)
                 (cons 11 matches) (cons 12 0)
                 (cons 13 truncated?)))
  (define first-path (and (pair? matches) (car matches)))
  (define w* (search-message world query matches truncated?))
  (cond
    [(not first-path) (values w* base '())]
    [else
     (define expanded (expand-parents (ft-expanded ps) (ft-root ps) first-path))
     (define ps*
       (ft-set-many base
                    (cons 3 expanded)
                    (cons 7 #f)          ; 强制重新 scan 展开后的树
                    (cons 14 first-path) ; scan 完后定位到目标行
                    (cons 15 #f)))
     (values w* ps* '())]))

(define (handle-search-result caps world ps ev)
  (define result (list-ref ev 3))
  (define tag (list-ref ev 4))
  (define current-tag (find-tag ps))
  (cond
    [(not (equal? tag current-tag))
     ;; 旧查询 / 状态已变化：丢弃结果；若它是当前 pending，释放后让 sync 重提。
     (define ps*
       (if (equal? tag (ft-find-pending ps))
           (ft-set ps 10 #f)
           ps))
     (values world ps* '())]
    [(job-error? result)
     (values (flash-world world "filetree find failed")
             (ft-set-many ps (cons 10 #f) (cons 9 #f))
             '())]
    [(not (and (list? result) (= (length result) 2) (list? (car result))))
     (values world (ft-set-many ps (cons 10 #f) (cons 9 #f)) '())]
    [else
     (define matches (car result))
     (define truncated? (and (cadr result) #t))
     (apply-search-result caps world ps (ft-find-query ps) matches truncated?)]))

(define (handle-filetree-job caps world ps ev)
  (define kind (list-ref ev 2))
  (cond
    [(not (filetree-plugin-state? ps)) (values world ps '())]
    [(eq? kind 'filetree-scan) (handle-scan-result caps world ps ev)]
    [(eq? kind 'filetree-search) (handle-search-result caps world ps ev)]
    [else (values world ps '())]))

;;; ════════════════ commands / actions ════════════════

(define (enter-command caps world ps vid)
  (define row (current-row world ps vid))
  (cond
    [(not row) (values (flash-world world "filetree: no line") ps '())]
    [(eq? (row-kind row) 'file)
     (values world ps (list (action 'open-file (row-path row))))]
    [else
     (define path (row-path row))
     (define column (q-view-point-column world vid))
     (define expanded (ft-expanded ps))
     (define exp* (if (hash-has-key? expanded path)
                      (hash-remove expanded path)
                      (hash-set expanded path #t)))
     (define ps*
       (ft-set-many ps
                    (cons 3 exp*)
                    (cons 7 #f)
                    (cons 14 path)
                    (cons 15 column)))
     (values world ps* '())]))

(define (refresh-state ps path column)
  (ft-set-many ps
               (cons 6 #f) (cons 7 #f)
               (cons 14 path) (cons 15 (and path column))))

(define (refresh-command caps world ps vid)
  (define row (current-row world ps vid))
  (values (flash-world world "filetree refreshed")
          (refresh-state ps (and row (row-path row))
                         (q-view-point-column world vid))
          '()))

(define (toggle-hidden-command caps world ps vid)
  (define row (current-row world ps vid))
  (define ps* (ft-set ps 4 (not (ft-hidden? ps))))
  (values world
          (refresh-state ps* (and row (row-path row))
                         (q-view-point-column world vid))
          '()))

(define (find-command caps world ps vid)
  (define prev (or (ft-find-query ps) ""))
  (values (input-open world 'filetree-find "Find file: " (list 'filetree-find vid)
                      #:text prev)
          ps '()))

(define (row-parent-directory ps row)
  (define p (row-path row))
  (case (row-kind row)
    [(root dir) p]
    [(file)
     (let-values ([(base _name _dir?) (split-path (string->path p))])
       (if (path? base) (path->string base) (ft-root ps)))]
    [else (ft-root ps)]))

(define (create-command caps world ps vid kind)
  (define row (current-row world ps vid))
  (cond
    [(not row) (values (flash-world world "filetree: no line") ps '())]
    [else
     (define parent (row-parent-directory ps row))
     (define prompt (if (eq? kind 'file) "New file: " "New directory: "))
     (define ikind (if (eq? kind 'file)
                       'filetree-create-file
                       'filetree-create-dir))
     (values (input-open world ikind prompt
                         (list 'filetree-create kind parent))
             ps '())]))

(define (delete-command caps world ps vid)
  (define row (current-row world ps vid))
  (cond
    [(not row) (values (flash-world world "filetree: no line") ps '())]
    [(eq? (row-kind row) 'root)
     (values (flash-world world "filetree: cannot delete root") ps '())]
    [else
     (define path (row-path row))
     (define kind (row-kind row))
     (values (input-open world 'filetree-delete-confirm
                         (format "Delete ~a? (y/n) " path)
                         (list 'filetree-delete kind path))
             ps '())]))

(define (rename-command caps world ps vid)
  (define row (current-row world ps vid))
  (cond
    [(not row) (values (flash-world world "filetree: no line") ps '())]
    [(eq? (row-kind row) 'root)
     (values (flash-world world "filetree: cannot rename root") ps '())]
    [else
     (define path (row-path row))
     (define name
       (let ([n (file-name-from-path (string->path path))])
         (if n (path->string n) path)))
     (values (input-open world 'filetree-rename
                         (format "Rename ~a to: " name)
                         (list 'filetree-rename path)
                         #:text name)
             ps '())]))

(define (clear-find-command caps world ps vid)
  (values (flash-world world "filetree find cleared")
          (clear-find-state ps)
          '()))

(define (find-step-command caps world ps vid step)
  (define matches (ft-find-matches ps))
  (cond
    [(null? matches)
     (if (ft-find-query ps)
         (values (flash-world world "find: no matches") ps '())
         (values world ps '()))]
    [else
     (define n (length matches))
     (define idx (modulo (+ (ft-find-index ps) step) n))
     (define path (list-ref matches idx))
     (define ps*
       (ft-set-many ps
                    (cons 12 idx)
                    (cons 3 (expand-parents (ft-expanded ps) (ft-root ps) path))
                    (cons 7 #f)
                    (cons 14 path)
                    (cons 15 #f)))
     (values (flash-world world (format "find ~a/~a" (add1 idx) n))
             ps*
             '())]))

(define (find-submit-action caps world ps payload)
  (define text (cond [(list? payload) (car payload)] [else payload]))
  (define q (string-trim (or text "")))
  (cond
    [(string=? q "")
     (values world (clear-find-state ps) '())]
    [else
     (define base
       (ft-set-many ps
                    (cons 8 q) (cons 9 #t)
                    (cons 10 #f) (cons 11 '())
                    (cons 12 0) (cons 13 #f)))
     ;; 直接提交一次查找 job，避免等待下一次 sync。
     (define tag (find-tag base))
     (define payload* (list (ft-root base) q (ft-hidden? base)))
     (define-values (w1 fx job)
       (submit-job! caps world 'filetree-search payload* tag))
     (values w1 (ft-set base 10 tag) fx)]))

(define (io-done-action caps world ps payload)
  (define op-kind (car payload))
  (define ok? (cadr payload))
  (define detail (cadddr payload))
  (cond
    [(not ok?) (values world ps '())]
    [else
     (define target
       (case op-kind
         [(create) (cadr detail)]
         [(rename) (cadr detail)]
         [else #f]))
     (define ps*
       (ft-set-many ps
                    (cons 6 #f)
                    (cons 7 #f)
                    (cons 9 (and (ft-find-query ps) #t))
                    (cons 10 #f)
                    (cons 14 target)
                    (cons 15 #f)))
     (define msg
       (case op-kind
         [(create) (format "created: ~a" target)]
         [(rename) (format "renamed: ~a -> ~a" (car detail) (cadr detail))]
         [(delete) (format "deleted: ~a" (cadr detail))]
         [else "filetree updated"]))
     (values (flash-world world msg) ps* '())]))

(define (make-filetree-plugin #:view vid #:root [root (current-directory)])
  (define root* (path->string (simplify-path (path->complete-path root))))
  (make-plugin
   #:id 'filetree
   #:state (ft-state vid root*
                     (hash root* #t) #f '() #f #f
                     #f #f #f '() 0 #f #f #f)
   #:command-scope 'filetree
   #:view-scopes (hash vid 'filetree)
   #:commands
   (keys
    [(key 'enter)
     (make-guarded-command
      #:when (lambda (caps world ps) (ft-focused? world ps vid))
      #:run (lambda (caps world ps) (enter-command caps world ps vid)))]
    [(key 'escape)
     (make-guarded-command
      #:when (lambda (caps world ps)
               (and (ft-focused? world ps vid)
                    (filetree-plugin-state? ps)
                    (or (ft-find-query ps)
                        (pair? (ft-find-matches ps)))))
      #:run (lambda (caps world ps) (clear-find-command caps world ps vid)))]
    [(key 'left 'ctrl)
     (make-guarded-command
      #:when (lambda (caps world ps) (ft-focused? world ps vid))
      #:run (lambda (caps world ps) (find-step-command caps world ps vid -1)))]
    [(key 'right 'ctrl)
     (make-guarded-command
      #:when (lambda (caps world ps) (ft-focused? world ps vid))
      #:run (lambda (caps world ps) (find-step-command caps world ps vid 1)))]
    [(key 'r 'ctrl)
     (make-guarded-command
      #:when (lambda (caps world ps) (ft-focused? world ps vid))
      #:run (lambda (caps world ps) (refresh-command caps world ps vid)))]
    [(key 'h 'ctrl)
     (make-guarded-command
      #:when (lambda (caps world ps) (ft-focused? world ps vid))
      #:run (lambda (caps world ps) (toggle-hidden-command caps world ps vid)))]
    [(key 'f 'ctrl) (key 's)
     (make-guarded-command
      #:when (lambda (caps world ps) (ft-focused? world ps vid))
      #:run (lambda (caps world ps) (find-command caps world ps vid)))]
    [(key 'f 'ctrl) (key 'n)
     (make-guarded-command
      #:when (lambda (caps world ps) (ft-focused? world ps vid))
      #:run (lambda (caps world ps) (create-command caps world ps vid 'file)))]
    [(key 'f 'ctrl) (key 'f 'ctrl) (key 'n)
     (make-guarded-command
      #:when (lambda (caps world ps) (ft-focused? world ps vid))
      #:run (lambda (caps world ps) (create-command caps world ps vid 'dir)))]
    [(key 'f 'ctrl) (key 'd)
     (make-guarded-command
      #:when (lambda (caps world ps) (ft-focused? world ps vid))
      #:run (lambda (caps world ps) (delete-command caps world ps vid)))]
    [(key 'f 'ctrl) (key 'r)
     (make-guarded-command
      #:when (lambda (caps world ps) (ft-focused? world ps vid))
      #:run (lambda (caps world ps) (rename-command caps world ps vid)))]
    [(key 'f 'ctrl) (key 'l)
     (make-guarded-command
      #:when (lambda (caps world ps) (ft-focused? world ps vid))
      #:run (lambda (caps world ps) (refresh-command caps world ps vid)))])
   #:actions (list (cons 'filetree/find-submit find-submit-action)
                   (cons 'filetree/io-done io-done-action))
   #:sync sync-filetree
   #:handle-job handle-filetree-job))
