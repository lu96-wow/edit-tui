#lang racket

;;; rebuild/edit-tui/host/services.rkt —— 需要 IO 的 host-owned job services
;;;
;;; 这些 service 只在 shell worker 中执行；输入输出都是纯 S-expr。

(require racket/file
         (except-in racket/list range)
         racket/path
         racket/string
         "../core/job/api.rkt")

(provide host-filetree-scan-service
         host-filetree-search-service
         host-extra-services)

(define (hidden-name? s)
  (and (positive? (string-length s)) (char=? (string-ref s 0) #\.)))

(define (list-entries dir show-hidden?)
  (define dir-path (if (path? dir) dir (string->path dir)))
  (with-handlers ([exn:fail? (lambda (_u) '())])
    (sort (filter (lambda (p)
                    (or show-hidden?
                        (not (hidden-name? (path->string p)))))
                  (directory-list dir-path))
          string<?
          #:key path->string)))

(define (children dir depth expanded show-hidden?)
  (append*
   (for/list ([p (in-list (list-entries dir show-hidden?))])
     (define full (path->string (simplify-path (build-path (string->path dir) p))))
     (define name (path->string p))
     (define label (string-append (make-string (* 2 depth) #\space) name))
     (define kind
       (if (and (not (link-exists? (string->path full)))
                (directory-exists? (string->path full)))
           'dir 'file))
     (define self (list full kind label depth))
     (if (and (eq? kind 'dir) (hash-ref expanded full #f))
         (cons self (children full (add1 depth) expanded show-hidden?))
         (list self)))))

(define (scan-tree root expanded show-hidden?)
  (define root* (path->string (string->path root)))
  (define root-row (list root* 'root root* 0))
  (if (hash-ref expanded root* #f)
      (cons root-row (children root* 1 expanded show-hidden?))
      (list root-row)))

(define (filetree-scan-service payload)
  (define-values (root expanded show-hidden?) (apply values payload))
  (scan-tree root expanded show-hidden?))

(define host-filetree-scan-service
  (service 'filetree-scan filetree-scan-service))

;;; ════════════════ 递归查找 ════════════════

(define filetree-find-limit 200)

(define (search-tree root query show-hidden?)
  (define root-path (string->path root))
  (define needle (string-downcase query))
  (define matches '())
  (define count 0)
  (define truncated? #f)
  (define (walk dir)
    (for ([p (in-list (list-entries dir show-hidden?))])
      (unless truncated?
        (define full (build-path (if (path? dir) dir (string->path dir)) p))
        (define symlink? (link-exists? full))
        (define dir? (and (not symlink?) (directory-exists? full)))
        (define file? (and (not dir?) (file-exists? full)))
        (when (or dir? file?)
          (define rel (find-relative-path root-path full))
          (define label (path->string rel))
          (when (string-contains? (string-downcase label) needle)
            (cond
              [(>= count filetree-find-limit) (set! truncated? #t)]
              [else
               (set! matches (cons (path->string full) matches))
               (set! count (add1 count))]))
          (when (and dir? (not truncated?))
            (walk full))))))
  (walk root)
  (values (reverse matches) truncated?))

(define (filetree-search-service payload)
  (define-values (root query show-hidden?) (apply values payload))
  (define-values (matches truncated?) (search-tree root query show-hidden?))
  (list matches truncated?))

(define host-filetree-search-service
  (service 'filetree-search filetree-search-service))

(define (host-extra-services)
  (list host-filetree-scan-service host-filetree-search-service))
