#lang racket

;;; rebuild/edit-tui/model/resource.rkt —— 已打开文档元数据（纯值）
;;;
;;; view 成员关系唯一事实在 store；这里不存 view 列表。

(require racket/path
         racket/string
         "mode.rkt")

(provide (struct-out resource)
         (struct-out resources)
         empty-resources
         make-resource
         resources-add
         resources-list
         resources-find-path
         resources-find-doc
         resources-find-id
         resources-remove
         resources-set-saved-version
         resources-set-path
         resources-set-command-stack
         resources-opened-paths
         resource-normalize-path
         resource-display-path
         resource-dirty?)

(struct resource
  (id doc-id path name mode command-stack saved-version)
  #:transparent)

(struct resources (items) #:transparent)

(define empty-resources (resources '()))

(define (make-resource id doc-id path name mode saved-version
                       #:command-stack [command-stack #f])
  (resource id doc-id path name mode
            (or command-stack (and mode (mode-command-stack mode)))
            saved-version))

(define (resources-add rs r)
  (resources (cons r (resources-items rs))))

(define (resources-list rs)
  (reverse (resources-items rs)))

(define (resources-find-path rs path)
  (and path
       (for/first ([r (in-list (resources-items rs))]
                   #:when (equal? (resource-path r) path))
         r)))

(define (resources-find-doc rs did)
  (for/first ([r (in-list (resources-items rs))]
              #:when (equal? (resource-doc-id r) did))
    r))

(define (resources-find-id rs rid)
  (for/first ([r (in-list (resources-items rs))]
              #:when (equal? (resource-id r) rid))
    r))

(define (resources-remove rs id)
  (resources
   (for/list ([r (in-list (resources-items rs))]
              #:unless (equal? (resource-id r) id))
     r)))

(define (resources-set-command-stack rs id cs)
  (resources
   (for/list ([r (in-list (resources-items rs))])
     (if (equal? (resource-id r) id)
         (struct-copy resource r [command-stack cs])
         r))))

(define (resources-set-path rs id path name mode)
  (resources
   (for/list ([r (in-list (resources-items rs))])
     (if (equal? (resource-id r) id)
         (struct-copy resource r
                      [path path] [name name] [mode mode]
                      [command-stack (and mode (mode-command-stack mode))])
         r))))

(define (resources-set-saved-version rs id version)
  (resources
   (for/list ([r (in-list (resources-items rs))])
     (if (equal? (resource-id r) id)
         (struct-copy resource r [saved-version version])
         r))))

(define (resources-opened-paths rs)
  (for/fold ([h (hash)]) ([r (in-list (resources-items rs))])
    (if (resource-path r)
        (hash-set h (resource-path r) #t)
        h)))

(define (resource-normalize-path p)
  (path->string (simplify-path (path->complete-path p))))

(define (resource-display-path root path)
  (define path* (resource-normalize-path path))
  (cond
    [(or (not root) (equal? root "")) path*]
    [else
     (define root* (resource-normalize-path root))
     (cond
       [(equal? root* path*) "."]
       [else
        (define rel (find-relative-path (string->path root*)
                                        (string->path path*)))
        (define rel-str (path->string rel))
        (if (or (absolute-path? rel)
                (regexp-match? #rx"^\\.\\.[/\\\\]" rel-str))
            path*
            rel-str)])]))

(define (resource-dirty? r version)
  (and version (not (equal? version (resource-saved-version r)))))
