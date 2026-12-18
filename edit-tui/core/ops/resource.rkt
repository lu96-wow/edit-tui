#lang racket

;;; edit-tui/ops/resource.rkt —— 通用文件资源管理能力（纯）
;;;
;;; core 只提供资源路径匹配 / 关闭受影响资源 / 重命名已打开资源等能力；
;;; 文件树等插件通过 api/resource 调用，不把业务逻辑塞回 core。

(require (except-in racket/list range)
         racket/path
         racket/string
         "../model/query.rkt"
         "../model/resource.rkt"
         "../model/doc.rkt"
         "../model/mode.rkt"
         "../model/world.rkt"
         "./workflow.rkt")

(provide resource-path-within?
         affected-resource-by-path?
         close-resources-at-path!
         rename-resources-at-path!)

(define (resource-path-within? root path)
  (define root* (resource-normalize-path root))
  (define path* (resource-normalize-path path))
  (or (equal? root* path*)
      (let* ([rel (find-relative-path (string->path root*)
                                      (string->path path*))]
             [rel-str (path->string rel)])
        (and (not (absolute-path? rel))
             (not (regexp-match? #rx"^\\.\\.[/\\\\]" rel-str))))))

(define (affected-resource-by-path? path kind r)
  (define p (resource-path r))
  (and p
       (case kind
         [(file) (equal? (resource-normalize-path p)
                         (resource-normalize-path path))]
         [(dir) (resource-path-within? path p)]
         [else #f])))

(define (close-resources-at-path! caps w path kind)
  (define affected
    (filter (lambda (r) (affected-resource-by-path? path kind r))
            (resources-list (world-resources w))))
  (for/fold ([x w] [fx '()]) ([r (in-list affected)])
    (define-values (x* fx*) (close-resource! caps x (resource-id r)))
    (values x* (append fx fx*))))

(define (rename-resources-at-path! w old new kind)
  (define new-path (string->path new))
  (define old* (resource-normalize-path old))
  (define new* (resource-normalize-path new))
  (define rs
    (for/fold ([rs (world-resources w)])
              ([r (in-list (resources-list (world-resources w)))])
      (define p (resource-path r))
      (cond
        [(not p) rs]
        [else
         (define p* (resource-normalize-path p))
         (define affected?
           (case kind
             [(file) (equal? p* old*)]
             [(dir) (resource-path-within? old* p*)]
             [else #f]))
         (cond
           [(not affected?) rs]
           [else
            (define new-p
              (case kind
                [(file) new*]
                [(dir)
                 (define rel (find-relative-path (string->path old*)
                                                 (string->path p*)))
                 (resource-normalize-path (build-path new-path rel))]))
            (define text (q-doc-text w (resource-doc-id r)))
            (define mode (doc-mode-for new-p text))
            (define name
              (let ([n (file-name-from-path (string->path new-p))])
                (if n (path->string n) new-p)))
            (resources-set-path rs (resource-id r) new-p name mode)])])))
  (world-with-resources w rs))
