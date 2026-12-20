#lang racket

;;; edit-tui/plugins/filetree.rkt —— 文件树（纯状态 + 异步 scan/search job）
;;;
;;; 插件不在 sync 里读磁盘：目录扫描与递归查找都提交 host-equivalent job，
;;; job result 回纯状态后再更新投影 / 光标。查找结果展开祖先目录，并在下一次
;;; scan 完成后把光标定位到目标行。

(require (except-in racket/list range)
         racket/path
         racket/string
         racket/runtime-path
         "../api/value.rkt"
         "../api/plugin.rkt"
         "../api/query.rkt"
         "../api/layout.rkt"
         "../api/runtime.rkt"
         "../api/display.rkt"
         "../api/session.rkt"
         "../api/state-codec.rkt"
         "../api/resource.rkt"
         "../api/fs.rkt"
         "../config/filetree/theme.rkt"
         "../rebuild/messages/plugin.rkt")

(define-runtime-path config-dir-path "../config")
(define default-config-root
  (path->string (simplify-path (path->complete-path config-dir-path))))

(provide make-filetree-plugin
         filetree-plugin-state?
         filetree-state-rows
         filetree-state-find-query
         filetree-state-find-matches
         filetree-state-find-index
         filetree-state-find-truncated?
         filetree-state-expanded
         filetree-state-pending-cursor)

;; state = 命名记录 (filetree-state (schema . 1) (root . ...)
;;                                  (expanded . ((path . #t) ...)) ...)
(define (ft-state root config-root expanded)
  (make-record 'filetree-state
               (list (cons 'schema 1)
                     (cons 'root root)
                     (cons 'workspace-root root)
                     (cons 'config-root config-root)
                     (cons 'expanded expanded)
                     (cons 'show-hidden? #f)
                     (cons 'rows '())
                     (cons 'opened-key #f)
                     (cons 'pending #f)
                     (cons 'key #f)
                     (cons 'find-query #f)
                     (cons 'find-stale? #f)
                     (cons 'find-pending #f)
                     (cons 'find-matches '())
                     (cons 'find-index 0)
                     (cons 'find-truncated? #f)
                     (cons 'pending-cursor #f)
                     (cons 'pending-column #f))))
(define (filetree-plugin-state? ps) (record? ps 'filetree-state))
(define (filetree-view-id world)
  (q-display-view-id-for world 'filetree 'main))

(define (ft-root ps) (record-ref ps 'root))
(define (ft-workspace-root ps) (record-ref ps 'workspace-root (ft-root ps)))
(define (ft-config-root ps) (record-ref ps 'config-root (ft-workspace-root ps)))
(define (ft-expanded ps) (record-ref ps 'expanded '()))
(define (ft-hidden? ps) (record-ref ps 'show-hidden? #f))
(define (ft-rows ps) (record-ref ps 'rows '()))
(define (ft-opened-key ps) (record-ref ps 'opened-key #f))
(define (ft-pending ps) (record-ref ps 'pending #f))
(define (ft-key ps) (record-ref ps 'key #f))
(define (ft-find-query ps) (record-ref ps 'find-query #f))
(define (ft-find-stale? ps) (record-ref ps 'find-stale? #f))
(define (ft-find-pending ps) (record-ref ps 'find-pending #f))
(define (ft-find-matches ps) (record-ref ps 'find-matches '()))
(define (ft-find-index ps) (record-ref ps 'find-index 0))
(define (ft-find-truncated? ps) (record-ref ps 'find-truncated? #f))
(define (ft-pending-cursor ps) (record-ref ps 'pending-cursor #f))
(define (ft-pending-column ps) (record-ref ps 'pending-column #f))
(define (ft-set ps key val) (record-set ps key val))
(define (ft-set-many ps . pairs)
  (record-set* ps pairs))

;; expanded 用排序 alist：((path . #t) ...)，纯 S-expr 且顺序稳定。
(define (expanded-has? exp path)
  (cond
    [(hash? exp) (hash-ref exp path #f)]
    [(list? exp) (and (assoc path exp) #t)]
    [else #f]))
(define (expanded-add exp path)
  (cond
    [(expanded-has? exp path) exp]
    [else (sort (cons (cons path #t) (if (list? exp) exp '()))
                string<? #:key car)]))
(define (expanded-remove exp path)
  (for/list ([kv (in-list (if (list? exp) exp '()))]
             #:unless (and (pair? kv) (equal? (car kv) path)))
    kv))
(define (expanded-toggle exp path)
  (if (expanded-has? exp path)
      (expanded-remove exp path)
      (expanded-add exp path)))

(define (filetree-state-rows ps)
  (and (filetree-plugin-state? ps) (ft-rows ps)))
(define (filetree-state-find-query ps)
  (and (filetree-plugin-state? ps) (ft-find-query ps)))
(define (filetree-state-find-matches ps)
  (and (filetree-plugin-state? ps) (ft-find-matches ps)))
(define (filetree-state-find-index ps)
  (and (filetree-plugin-state? ps) (ft-find-index ps)))
(define (filetree-state-find-truncated? ps)
  (and (filetree-plugin-state? ps) (ft-find-truncated? ps)))
(define (filetree-state-expanded ps)
  (and (filetree-plugin-state? ps) (ft-expanded ps)))
(define (filetree-state-pending-cursor ps)
  (and (filetree-plugin-state? ps) (ft-pending-cursor ps)))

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

(define (ft-focused? world ps)
  (define vid (filetree-view-id world))
  (and vid (eq? (q-focus-view-id world) vid)))

(define (current-row world ps)
  (define vid (filetree-view-id world))
  (define rows (ft-rows ps))
  (define line (and vid (q-view-point-line world vid)))
  (and (exact-nonnegative-integer? line)
       (< line (length rows))
       (list-ref rows line)))

(define (opened-paths world)
  (resources-opened-paths (q-resources world)))

(define (opened-key world)
  (sort (hash-keys (opened-paths world)) string<?))

(define (find-line rows path)
  (for/first ([row (in-list rows)] [i (in-naturals)]
              #:when (equal? (row-path row) path))
    i))

(define (write-ft-view world ps rows)
  (define-values (world* disp)
    (display-ensure! world 'filetree 'main #:name "*filetree*"))
  (define proj (project-rows rows (ft-expanded ps) (opened-paths world*)))
  (define-values (w2 _changed?)
    (display-write! world* disp
                    (map cadr proj)
                    (map car proj)))
  (define ps* (ft-set ps 'opened-key (opened-key world*)))
  (define path (ft-pending-cursor ps*))
  (cond
    [(not path)
     (values w2 ps* '())]
    [else
     (define line (find-line rows path))
     (cond
       [(not line)
        (values w2 (ft-set-many ps* (cons 'pending-cursor #f) (cons 'pending-column #f)) '())]
       [else
        (define-values (w3 _ok?)
          (display-set-cursor! w2 disp line
                               #:column (or (ft-pending-column ps*) 0)))
        (values w3 (ft-set-many ps* (cons 'pending-cursor #f) (cons 'pending-column #f))
                '())])]))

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
        (expanded-add h d))))

(define (clear-find-state ps)
  (ft-set-many ps
               (cons 'find-query #f) (cons 'find-stale? #f) (cons 'find-pending #f)
               (cons 'find-matches '()) (cons 'find-index 0) (cons 'find-truncated? #f)))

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
     (define snapshot (plugin-state-set world 'filetree ps))
     (define-values (w1 fx job)
       (submit-job! caps world 'filetree-scan '() (list 'filetree-scan key) snapshot))
     (values w1 (ft-set-many ps (cons 'pending (job-id job)) (cons 'key key)) fx)]))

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
     (define tag (find-tag ps))
     (define snapshot (plugin-state-set world 'filetree ps))
     (define-values (w1 fx job)
       (submit-job! caps world 'filetree-search '() tag snapshot))
     (values w1 (ft-set ps 'find-pending tag) fx)]))

;; 打开文件集合变化时，直接用缓存的 rows 重绘，不必等待下一次磁盘 scan。
(define (sync-opened world ps)
  (define rows (ft-rows ps))
  (cond
    [(or (null? rows)
         (equal? (opened-key world) (ft-opened-key ps)))
     (values world ps '())]
    [else (write-ft-view world ps rows)]))

(define (sync-filetree caps world ps)
  (cond
    [(not (filetree-plugin-state? ps)) (values world ps '())]
    [else
     (define-values (world* _disp)
       (display-ensure! world 'filetree 'main #:name "*filetree*"))
     (define-values (w1 ps1 fx1) (sync-scan caps world* ps))
     (define-values (w2 ps2 fx2) (sync-find caps w1 ps1))
     (define-values (w3 ps3 fx3) (sync-opened w2 ps2))
     (values w3 ps3 (append fx1 fx2 fx3))]))

;;; ════════════════ job result ════════════════

(define (handle-scan-result caps world ps ev)
  (define id (list-ref ev 1))
  (define result (list-ref ev 3))
  (define tag (list-ref ev 4))
  (cond
    [(and (ft-pending ps) (not (equal? id (ft-pending ps))))
     (values world ps '())]
    [(job-error? result)
     (values (flash-world world (tr caps 'filetree.flash.scan-failed))
             (ft-set ps 'pending #f) '())]
    [(not (and (pair? tag) (eq? (car tag) 'filetree-scan)
               (equal? (cadr tag) (ft-key ps))))
     (values world (ft-set ps 'pending #f) '())]
    [(not (list? result))
     (values world (ft-set ps 'pending #f) '())]
    [else
     (define rows (if (list? result) result '()))
     (define ps* (ft-set-many ps (cons 'rows rows) (cons 'pending #f)))
     (write-ft-view world ps* rows)]))

(define (search-message caps world query matches truncated?)
  (cond
    [(null? matches) (flash-world world (tr caps 'filetree.flash.find-no-match query))]
    [truncated? (flash-world world (tr caps 'filetree.flash.find-truncated 200))]
    [else world]))

(define (apply-search-result caps world ps query matches truncated?)
  (define base
    (ft-set-many ps
                 (cons 'find-pending #f) (cons 'find-stale? #f)
                 (cons 'find-matches matches) (cons 'find-index 0)
                 (cons 'find-truncated? truncated?)))
  (define first-path (and (pair? matches) (car matches)))
  (define w* (search-message caps world query matches truncated?))
  (cond
    [(not first-path) (values w* base '())]
    [else
     (define expanded (expand-parents (ft-expanded ps) (ft-root ps) first-path))
     (define ps*
       (ft-set-many base
                    (cons 'expanded expanded)
                    (cons 'key #f)          ; 强制重新 scan 展开后的树
                    (cons 'pending-cursor first-path) ; scan 完后定位到目标行
                    (cons 'pending-column #f)))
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
           (ft-set ps 'find-pending #f)
           ps))
     (values world ps* '())]
    [(job-error? result)
     (values (flash-world world (tr caps 'filetree.flash.find-failed))
             (ft-set-many ps (cons 'find-pending #f) (cons 'find-stale? #f))
             '())]
    [(not (and (list? result) (= (length result) 2) (list? (car result))))
     (values world (ft-set-many ps (cons 'find-pending #f) (cons 'find-stale? #f)) '())]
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

(define (enter-command caps world ps)
  (define row (current-row world ps))
  (define vid (filetree-view-id world))
  (cond
    [(not row) (values (flash-world world (tr caps 'filetree.flash.no-line)) ps '())]
    [(eq? (row-kind row) 'file)
     (values world ps (list (action 'open-file (row-path row))))]
    [else
     (define path (row-path row))
     (define column (q-view-point-column world vid))
     (define expanded (ft-expanded ps))
     (define exp* (expanded-toggle expanded path))
     (define ps*
       (ft-set-many ps
                    (cons 'expanded exp*)
                    (cons 'key #f)
                    (cons 'pending-cursor path)
                    (cons 'pending-column column)))
     (values world ps* '())]))

(define (refresh-state ps path column)
  (ft-set-many ps
               (cons 'pending #f) (cons 'key #f)
               (cons 'pending-cursor path) (cons 'pending-column (and path column))))

(define (refresh-command caps world ps)
  (define vid (filetree-view-id world))
  (define row (current-row world ps))
  (values (flash-world world (tr caps 'filetree.flash.refreshed))
          (refresh-state ps (and row (row-path row))
                         (q-view-point-column world vid))
          '()))

(define (toggle-hidden-command caps world ps)
  (define vid (filetree-view-id world))
  (define row (current-row world ps))
  (define ps* (ft-set ps 'show-hidden? (not (ft-hidden? ps))))
  (values world
          (refresh-state ps* (and row (row-path row))
                         (q-view-point-column world vid))
          '()))

(define (find-command caps world ps)
  (define vid (filetree-view-id world))
  (define prev (or (ft-find-query ps) ""))
  (values (input-open world 'filetree-find (tr caps 'filetree.prompt.find) (list 'filetree-find vid)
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

(define (create-command caps world ps kind)
  (define row (current-row world ps))
  (cond
    [(not row) (values (flash-world world (tr caps 'filetree.flash.no-line)) ps '())]
    [else
     (define parent (row-parent-directory ps row))
     (define prompt (if (eq? kind 'file)
                         (tr caps 'filetree.prompt.new-file)
                         (tr caps 'filetree.prompt.new-directory)))
     (define ikind (if (eq? kind 'file)
                       'filetree-create-file
                       'filetree-create-dir))
     (values (input-open world ikind prompt
                         (list 'filetree-create kind parent))
             ps '())]))

(define (delete-command caps world ps)
  (define row (current-row world ps))
  (cond
    [(not row) (values (flash-world world (tr caps 'filetree.flash.no-line)) ps '())]
    [(eq? (row-kind row) 'root)
     (values (flash-world world (tr caps 'filetree.flash.cannot-delete-root)) ps '())]
    [else
     (define path (row-path row))
     (define kind (row-kind row))
     (values (input-open world 'filetree-delete-confirm
                         (tr caps 'filetree.prompt.delete path)
                         (list 'filetree-delete kind path))
             ps '())]))

(define (rename-command caps world ps)
  (define row (current-row world ps))
  (cond
    [(not row) (values (flash-world world (tr caps 'filetree.flash.no-line)) ps '())]
    [(eq? (row-kind row) 'root)
     (values (flash-world world (tr caps 'filetree.flash.cannot-rename-root)) ps '())]
    [else
     (define path (row-path row))
     (define name
       (let ([n (file-name-from-path (string->path path))])
         (if n (path->string n) path)))
     (values (input-open world 'filetree-rename
                         (tr caps 'filetree.prompt.rename name)
                         (list 'filetree-rename path (row-kind row))
                         #:text name)
             ps '())]))

(define (clear-find-command caps world ps)
  (values (flash-world world (tr caps 'filetree.flash.find-cleared))
          (clear-find-state ps)
          '()))

(define (find-step-command caps world ps step)
  (define matches (ft-find-matches ps))
  (cond
    [(null? matches)
     (if (ft-find-query ps)
         (values (flash-world world (tr caps 'filetree.flash.find-no-matches)) ps '())
         (values world ps '()))]
    [else
     (define n (length matches))
     (define idx (modulo (+ (ft-find-index ps) step) n))
     (define path (list-ref matches idx))
     (define ps*
       (ft-set-many ps
                    (cons 'find-index idx)
                    (cons 'expanded (expand-parents (ft-expanded ps) (ft-root ps) path))
                    (cons 'key #f)
                    (cons 'pending-cursor path)
                    (cons 'pending-column #f)))
     (values (flash-world world (tr caps 'filetree.flash.find-position (add1 idx) n))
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
                    (cons 'find-query q) (cons 'find-stale? #t)
                    (cons 'find-pending #f) (cons 'find-matches '())
                    (cons 'find-index 0) (cons 'find-truncated? #f)))
     ;; 直接提交一次查找 job，避免等待下一次 sync。
     (define tag (find-tag base))
     (define snapshot (plugin-state-set world 'filetree base))
     (define-values (w1 fx job)
       (submit-job! caps world 'filetree-search '() tag snapshot))
     (values w1 (ft-set base 'find-pending tag) fx)]))

(define (valid-new-name? name)
  (and (string? name)
       (not (string=? name ""))
       (not (string=? name "."))
       (not (string=? name ".."))
       (not (regexp-match? #rx"[/\\]" name))))

(define (reopen-input-after-io-failure caps world detail)
  (define op-kind (car detail))
  (cond
    [(q-modal world) world]
    [(eq? op-kind 'create)
     (define kind (cadr detail))
     (define target (caddr detail))
     (define text (if (>= (length detail) 4) (cadddr detail) ""))
     (define parent
       (let ([p (path-only (string->path target))])
         (if (path? p) (path->string p) (q-workspace-root world))))
     (define ikind (if (eq? kind 'file) 'filetree-create-file 'filetree-create-dir))
     (define prompt (if (eq? kind 'file)
                         (tr caps 'filetree.prompt.new-file)
                         (tr caps 'filetree.prompt.new-directory)))
     (input-open world ikind prompt (list 'filetree-create kind parent) #:text text)]
    [(eq? op-kind 'rename)
     (define old-path (cadr detail))
     (define old-kind (if (>= (length detail) 4) (cadddr detail) 'file))
     (define text (if (>= (length detail) 5) (list-ref detail 4) ""))
     (define old-name
       (let ([n (file-name-from-path (string->path old-path))])
         (if n (path->string n) (path->string old-path))))
     (input-open world 'filetree-rename
                 (tr caps 'filetree.prompt.rename old-name)
                 (list 'filetree-rename old-path old-kind)
                 #:text text)]
    [(eq? op-kind 'delete)
     (define kind (cadr detail))
     (define path (caddr detail))
     (define text (if (>= (length detail) 4) (cadddr detail) ""))
     (input-open world 'filetree-delete-confirm
                 (tr caps 'filetree.prompt.delete path)
                 (list 'filetree-delete kind path)
                 #:text text)]
    [else world]))

(define (io-done-action caps world ps payload)
  (define ok? (car payload))
  (define data (cadr payload))
  (define detail (caddr payload))
  (define op-kind (car detail))
  (cond
    [(not ok?)
     (define target (caddr detail))
     (define msg
       (case op-kind
         [(create) (tr caps 'filetree.flash.create-failed target)]
         [(rename) (tr caps 'filetree.flash.rename-failed target)]
         [(delete) (tr caps 'filetree.flash.delete-failed target)]
         [else (tr caps 'filetree.flash.op-failed op-kind data)]))
     (define ctx
       (case op-kind
         [(create) (list 'filetree-create target)]
         [(rename) (list 'filetree-rename target)]
         [(delete) (list 'filetree-delete target)]
         [else (list 'filetree-op op-kind)]))
     (define w-err (record-io-error! world ctx (format "~a" data)))
     (define w-flash (flash-world w-err msg))
     (values (reopen-input-after-io-failure caps w-flash detail) ps '())]
    [else
     (define-values (w-base fx1)
       (case op-kind
         [(delete)
          (define kind (cadr detail))
          (define path (caddr detail))
          (close-resources-at-path! caps world path kind)]
         [(rename)
          (define old-path (cadr detail))
          (define new-path (caddr detail))
          (define kind (cadddr detail))
          (values (rename-resources-at-path! world old-path new-path kind) '())]
         [else (values world '())]))
     (define target
       (case op-kind
         [(create) (cadr detail)]
         [(rename) (caddr detail)]
         [else #f]))
     (define ps*
       (ft-set-many ps
                    (cons 'pending #f)
                    (cons 'key #f)
                    (cons 'find-stale? (and (ft-find-query ps) #t))
                    (cons 'find-pending #f)
                    (cons 'pending-cursor target)
                    (cons 'pending-column #f)))
     (define msg
       (case op-kind
         [(create) (tr caps 'filetree.flash.created target)]
         [(rename) (tr caps 'filetree.flash.renamed (cadr detail) (caddr detail))]
         [(delete) (tr caps 'filetree.flash.deleted (caddr detail))]
         [else (tr caps 'filetree.flash.updated)]))
     (values (flash-world w-base msg) ps* fx1)]))

(define (emit-io-request world ps effect-builder detail)
  (define-values (base req)
    (world-register-io! world
                        (list 'plugin-op 'filetree/io-done detail)))
  (values base ps (list (effect-builder req))))

(define (input-submit-find caps world ps payload)
  (define-values (text _context) (apply values payload))
  (define base (input-close world))
  (find-submit-action caps base ps (list text _context)))

(define (input-submit-create caps world ps payload kind)
  (define-values (text context) (apply values payload))
  (define parent (caddr context))
  (define name (string-trim text))
  (cond
    [(not (valid-new-name? name))
     (values (flash-world world (tr caps 'filetree.flash.invalid-name)) ps '())]
    [else
     (define target (resource-normalize-path
                     (build-path (string->path parent) name)))
     (define base (input-close world))
     (define detail (list 'create kind target text))
     (emit-io-request
      base ps
      (lambda (req)
        (if (eq? kind 'file)
            (effect 'fs/write req target "" 'error)
            (effect 'fs/mkdir req target)))
      detail)]))

(define (input-submit-rename caps world ps payload)
  (define-values (text context) (apply values payload))
  (define old-path (cadr context))
  (define old-kind (if (>= (length context) 3) (caddr context) 'file))
  (define name (string-trim text))
  (define old-name
    (let ([n (file-name-from-path (string->path old-path))])
      (if n (path->string n) (path->string old-path))))
  (cond
    [(not (valid-new-name? name))
     (values (flash-world world (tr caps 'filetree.flash.invalid-name)) ps '())]
    [(string=? name old-name)
     (values (input-close world) ps '())]
    [else
     (define parent
       (let-values ([(base _name _dir?) (split-path (string->path old-path))])
         (if (path? base) (path->string base) (q-workspace-root world))))
     (define new-path (resource-normalize-path
                       (build-path (string->path parent) name)))
     (define base (input-close world))
     (define detail (list 'rename old-path new-path old-kind text))
     (emit-io-request base ps
                      (lambda (req) (effect 'fs/rename req old-path new-path))
                      detail)]))

(define (input-submit-delete caps world ps payload)
  (define-values (text context) (apply values payload))
  (define answer (string-downcase (string-trim text)))
  (cond
    [(not (member answer '("y" "n")))
     (values (flash-world world (tr caps 'core.flash.answer-y-n)) ps '())]
    [(string=? answer "n")
     (values (input-close world) ps '())]
    [else
     (define kind (cadr context))
     (define path (caddr context))
     (define base (input-close world))
     (define detail (list 'delete kind path text))
     (emit-io-request base ps
                      (lambda (req) (effect 'fs/delete req path kind))
                      detail)]))

;;; ════════════════ 插件自有 scan / search services（通过 core/fs 只读能力） ════════════════

(define (hidden-name? s)
  (and (positive? (string-length s))
       (char=? (string-ref s 0) #\.)))

(define (default-hidden-entry? path)
  (hidden-name? (path->string path)))

(define (list-entries dir show-hidden? hidden-entry?)
  (with-handlers ([exn:fail? (lambda (_) '())])
    (sort (filter (lambda (p)
                    (or show-hidden?
                        (not (hidden-entry? p))))
                  (fs-list-directory dir))
          string<?
          #:key path->string)))

(define (children dir depth expanded show-hidden? hidden-entry?)
  (append*
   (for/list ([p (in-list (list-entries dir show-hidden? hidden-entry?))])
     (define full
       (path->string
        (simplify-path (build-path (string->path dir) p))))
     (define name (path->string p))
     (define label (string-append (make-string (* 2 depth) #\space) name))
     (define kind
       (if (and (not (fs-link-exists? full))
                (fs-directory-exists? full))
           'dir 'file))
     (define self (list full kind label depth))
     (if (and (eq? kind 'dir) (expanded-has? expanded full))
         (cons self (children full (add1 depth) expanded show-hidden? hidden-entry?))
         (list self)))))

(define (scan-tree root expanded show-hidden? hidden-entry?)
  (define root* (path->string (string->path root)))
  (define root-row (list root* 'root root* 0))
  (if (expanded-has? expanded root*)
      (cons root-row (children root* 1 expanded show-hidden? hidden-entry?))
      (list root-row)))

(define filetree-find-limit 200)

(define (search-tree root query show-hidden? hidden-entry?)
  (define root-path (string->path root))
  (define needle (string-downcase query))
  (define (entry-kind full)
    (define symlink? (fs-link-exists? full))
    (define dir? (and (not symlink?) (fs-directory-exists? full)))
    (define file? (and (not dir?) (fs-file-exists? full)))
    (cond
      [dir? 'dir]
      [file? 'file]
      [else #f]))
  (define (label-matches? full)
    (string-contains?
     (string-downcase
      (path->string (find-relative-path root-path full)))
     needle))
  ;; 返回 (values 逆序 matches count truncated?)；只有再发现第 201 个匹配时才标记截断。
  (define (walk dir matches count truncated?)
    (define-values (matches* count* truncated?*)
      (for/fold ([ms matches] [c count] [tr #f]
                 #:result (values ms c tr))
                ([p (in-list (list-entries dir show-hidden? hidden-entry?))]
                 #:break tr)
        (define full (build-path (if (path? dir) dir (string->path dir)) p))
        (define kind (entry-kind full))
        (cond
          [(not kind) (values ms c #f)]
          [else
           (define-values (ms1 c1 tr1)
             (cond
               [(not (label-matches? full)) (values ms c #f)]
               [(>= c filetree-find-limit) (values ms c #t)]
               [else
                (values (cons (path->string full) ms) (add1 c) #f)]))
           (if (and (eq? kind 'dir) (not tr1))
               (walk full ms1 c1 tr1)
               (values ms1 c1 tr1))])))
    (values matches* count* truncated?*))
  (define-values (matches _count truncated?)
    (walk root '() 0 #f))
  (values (reverse matches) truncated?))

(define (snapshot-filetree-state snapshot)
  (define ps (q-plugin-state snapshot 'filetree))
  (and (filetree-plugin-state? ps) ps))

(define (make-filetree-scan-service hidden-entry?)
  (service 'filetree-scan
           (lambda (snapshot _payload)
             (define ps (snapshot-filetree-state snapshot))
             (if ps
                 (scan-tree (ft-root ps) (ft-expanded ps) (ft-hidden? ps)
                            hidden-entry?)
                 '()))))

(define (make-filetree-search-service hidden-entry?)
  (service 'filetree-search
           (lambda (snapshot _payload)
             (define ps (snapshot-filetree-state snapshot))
             (cond
               [(or (not ps) (not (ft-find-query ps)))
                (list '() #f)]
               [else
                (define-values (matches truncated?)
                  (search-tree (ft-root ps) (ft-find-query ps) (ft-hidden? ps)
                               hidden-entry?))
                (list matches truncated?)]))))

(define (toggle-config-root-command caps world ps)
  (define in-config? (equal? (ft-root ps) (ft-config-root ps)))
  (define target (if in-config? (ft-workspace-root ps) (ft-config-root ps)))
  (define ps* (ft-set-many
               (clear-find-state ps)
               (cons 'root target)
               (cons 'expanded (expanded-add (ft-expanded ps) target))
               (cons 'pending #f)
               (cons 'key #f)
               (cons 'pending-cursor #f)
               (cons 'pending-column #f)))
  (define-values (w* fx _ok?) (world-focus-view-if-attached! world (filetree-view-id world)))
  (values (flash-world w* (if in-config?
                              "filetree: workspace directory"
                              "filetree: config directory"))
          ps* fx))

(define (make-filetree-plugin #:root [root (current-directory)]
                              #:config-root [config-root default-config-root]
                              #:hidden-entry? [hidden-entry? default-hidden-entry?])
  (define root* (path->string (simplify-path (path->complete-path root))))
  (define config-root*
    (path->string (simplify-path (path->complete-path config-root))))
  (define (ft-guard run)
    (make-guarded-command
     #:when (lambda (caps world ps) (ft-focused? world ps))
     #:run run))
  (define named-commands
    (list
     (cons 'filetree/open (ft-guard (lambda (caps world ps) (enter-command caps world ps))))
     (cons 'filetree/refresh (ft-guard (lambda (caps world ps) (refresh-command caps world ps))))
     (cons 'filetree/toggle-hidden (ft-guard (lambda (caps world ps) (toggle-hidden-command caps world ps))))
     (cons 'filetree/find (ft-guard (lambda (caps world ps) (find-command caps world ps))))
     (cons 'filetree/clear-find
           (make-guarded-command
            #:when (lambda (caps world ps)
                     (and (ft-focused? world ps)
                          (filetree-plugin-state? ps)
                          (or (ft-find-query ps)
                              (pair? (ft-find-matches ps)))))
            #:run (lambda (caps world ps) (clear-find-command caps world ps))))
     (cons 'filetree/find-prev (ft-guard (lambda (caps world ps) (find-step-command caps world ps -1))))
     (cons 'filetree/find-next (ft-guard (lambda (caps world ps) (find-step-command caps world ps 1))))
     (cons 'filetree/new-file (ft-guard (lambda (caps world ps) (create-command caps world ps 'file))))
     (cons 'filetree/new-directory (ft-guard (lambda (caps world ps) (create-command caps world ps 'dir))))
     (cons 'filetree/rename (ft-guard (lambda (caps world ps) (rename-command caps world ps))))
     (cons 'filetree/delete (ft-guard (lambda (caps world ps) (delete-command caps world ps))))
     (cons 'filetree/config-dir toggle-config-root-command)))
  (make-plugin
   #:id 'filetree
   #:state (ft-state root* config-root* (expanded-add '() root*))
   #:named-commands named-commands
   #:display-scopes (list (list 'main 'filetree))
   #:actions (list (cons 'filetree/find-submit find-submit-action)
                   (cons 'filetree/io-done io-done-action))
   #:input-handlers
   (list (cons 'filetree-find input-submit-find)
         (cons 'filetree-create-file
               (lambda (caps world ps payload)
                 (input-submit-create caps world ps payload 'file)))
         (cons 'filetree-create-dir
               (lambda (caps world ps payload)
                 (input-submit-create caps world ps payload 'dir)))
         (cons 'filetree-rename input-submit-rename)
         (cons 'filetree-delete-confirm input-submit-delete))
   #:theme filetree-theme
   #:services (list (make-filetree-scan-service hidden-entry?)
                    (make-filetree-search-service hidden-entry?))
   #:sync sync-filetree
   #:handle-job handle-filetree-job))
