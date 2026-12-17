#lang racket

;;; rebuild/edit-tui/lang/racket/parse/codec.rkt —— 分析切片的纯 S-expr codec
;;;
;;; world.analysis 里的 source-store / workspace / module-analysis 都是纯值，
;;; 但为了让整个 world 可以无损转成 S-expr，这里提供显式编解码。
;;; 分析切片本身不进入 durable snapshot；codec 只服务于 world 比较 / 调试 / 测试。

(require (except-in racket/list range)
         racket/string
         "../../source/api.rkt"
         "analysis.rkt"
         "workspace.rkt")

(provide source-snapshot->sexpr sexpr->source-snapshot
         source-store->sexpr sexpr->source-store
         module-analysis->sexpr sexpr->module-analysis
         document-entry->sexpr sexpr->document-entry
         workspace->sexpr sexpr->workspace
         analysis-slice->alist alist->analysis-slice)

;;; ════════════════ 排序辅助（保证 codec 输出稳定） ════════════════

(define (sort-by-encoded-key entries [key-all? #f])
  (sort entries string<?
        #:key (lambda (x) (format "~s" (if key-all? x (car x))))))

;;; ════════════════ source ════════════════

(define (source-id->sexpr sid)
  (list 'source-id (source-id-kind sid) (source-id-value sid)))
(define (sexpr->source-id x)
  (if (and (list? x) (= (length x) 3) (eq? (car x) 'source-id))
      (source-id (cadr x) (caddr x))
      (source-id 'virtual #f)))

(define (source-snapshot->sexpr s)
  (list 'source-snapshot
        (source-id->sexpr (source-snapshot-id s))
        (source-snapshot-path s)
        (source-snapshot-authority s)
        (source-snapshot-version s)
        (source-snapshot-text s)))

(define (sexpr->source-snapshot x)
  (if (and (list? x) (= (length x) 6) (eq? (car x) 'source-snapshot))
      (source-snapshot (sexpr->source-id (cadr x))
                       (list-ref x 2)
                       (list-ref x 3)
                       (list-ref x 4)
                       (list-ref x 5))
      #f))

(define (source-store->sexpr store)
  (list 'source-store
        (list 'by-id
              (sort-by-encoded-key
               (for/list ([(id snap) (in-hash (source-store-by-id store))])
                 (cons (source-id->sexpr id)
                       (source-snapshot->sexpr snap)))))
        (list 'by-path
              (sort-by-encoded-key
               (for/list ([(p id) (in-hash (source-store-by-path store))])
                 (cons p (source-id->sexpr id)))))))

(define (sexpr->source-store x)
  (cond
    [(not (and (list? x) (pair? x) (eq? (car x) 'source-store)))
     source-store-empty]
    [else
     (define (fld k)
       (let ([p (assq k (cdr x))])
         (and p (pair? (cdr p)) (car (cdr p)))))
     (define by-id-data (let ([v (fld 'by-id)]) (if (list? v) v '())))
     (define by-path-data (let ([v (fld 'by-path)]) (if (list? v) v '())))
     (define by-id
       (for/fold ([h (hash)]) ([kv (in-list by-id-data)]
                               #:when (pair? kv))
         (define id (sexpr->source-id (car kv)))
         (define snap (sexpr->source-snapshot (cdr kv)))
         (if snap (hash-set h id snap) h)))
     (define by-path
       (for/fold ([h (hash)]) ([kv (in-list by-path-data)]
                               #:when (pair? kv))
         (hash-set h (car kv) (sexpr->source-id (cdr kv)))))
     (source-store by-id by-path)]))

;;; ════════════════ module-analysis / workspace ════════════════

(define (form-entry->sexpr e)
  (list 'form-entry
        (form-entry-start-line e)
        (form-entry-end-line e)
        (form-entry-form e)))

(define (sexpr->form-entry x)
  (if (and (list? x) (= (length x) 4) (eq? (car x) 'form-entry))
      (form-entry (cadr x) (caddr x) (cadddr x))
      #f))

(define (module-analysis->sexpr a)
  (list 'module-analysis
        (module-analysis-lang a)
        (module-analysis-forms a)
        (module-analysis-requires a)
        (module-analysis-specs a)
        (module-analysis-definitions a)
        (module-analysis-provides a)
        (module-analysis-bindings a)
        (let ([entries (module-analysis-entries a)])
          (and entries (map form-entry->sexpr entries)))))

(define (sexpr->module-analysis x)
  (if (not (and (list? x) (= (length x) 9) (eq? (car x) 'module-analysis)))
      #f
      (let* ([entries-data (list-ref x 8)]
             [entries (and (list? entries-data)
                           (map sexpr->form-entry entries-data))])
        (module-analysis (list-ref x 1)
                         (list-ref x 2)
                         (list-ref x 3)
                         (list-ref x 4)
                         (list-ref x 5)
                         (list-ref x 6)
                         (list-ref x 7)
                         (and entries (andmap values entries) entries)))))

(define (document-entry->sexpr e)
  (list 'document-entry
        (document-entry-id e)
        (document-entry-path e)
        (document-entry-text e)
        (document-entry-version e)
        (module-analysis->sexpr (document-entry-analysis e))))

(define (sexpr->document-entry x)
  (if (and (list? x) (= (length x) 6) (eq? (car x) 'document-entry))
      (let ([a (sexpr->module-analysis (list-ref x 5))])
        (and a
             (document-entry (list-ref x 1) (list-ref x 2)
                             (list-ref x 3) (list-ref x 4) a)))
      #f))

(define (workspace->sexpr ws)
  (list 'workspace
        (sort-by-encoded-key
         (for/list ([(id e) (in-hash (workspace-docs ws))])
           (cons id (document-entry->sexpr e))))))

(define (sexpr->workspace x)
  (if (not (and (list? x) (= (length x) 2) (eq? (car x) 'workspace)))
      workspace-empty
      (let ([data (cadr x)])
        (workspace
         (for/fold ([h (hash)]) ([kv (in-list (if (list? data) data '()))]
                                 #:when (pair? kv))
           (define e (sexpr->document-entry (cdr kv)))
           (if e (hash-set h (car kv) e) h))))))

;;; ════════════════ analysis 切片 ════════════════

(define (analysis-slice->alist a)
  (define src (and (hash? a) (hash-ref a 'sources #f)))
  (define ws (and (hash? a) (hash-ref a 'workspace #f)))
  `((sources . ,(and (source-store? src) (source-store->sexpr src)))
    (workspace . ,(and (workspace? ws) (workspace->sexpr ws)))))

(define (alist->analysis-slice x)
  (define (fld k)
    (let ([p (and (list? x) (assq k x))]) (and p (cdr p))))
  (define src-data (fld 'sources))
  (define ws-data (fld 'workspace))
  ;; 兼容旧值的直接 hash 形态（如果出现）；否则正常解码。
  (hash 'sources (and (list? src-data) (sexpr->source-store src-data))
        'workspace (and (list? ws-data) (sexpr->workspace ws-data))))
