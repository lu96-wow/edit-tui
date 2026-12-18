#lang racket

(require rackunit racket/file racket/path)

(define test-dir
  (path->string
   (let-values ([(base _name _dir?) (split-path (path->complete-path (find-system-path 'run-file)))])
     base)))
(define root (path->string (build-path test-dir ".." "edit-tui")))

(define (files-under dir)
  (for*/list ([p (in-directory dir)]
              #:when (and (file-exists? p)
                          (equal? (path-get-extension p) #".rkt")
                          (not (regexp-match? #rx"(^|/)compiled/" (path->string p)))))
    (path->string p)))

(define (source-lines f)
  (string-split (file->string f) "\n" #:trim? #f))

;; model / ops / api / plugins / config 不 require host / tui / 文件 IO / 线程 / 时间。
(define forbidden-line
  #px"(require|only-in|prefix-in|except-in).*(host/|\"tui\"|racket/file|racket/thread|racket/port|racket/async-channel|current-seconds|system\\*|subprocess|file->string|display-to-file)")

(define checked-dirs '("model" "ops" "api" "plugins" "config"))
(define bad '())
(for ([d (in-list checked-dirs)])
  (define dir (build-path root d))
  (when (directory-exists? dir)
    (for ([f (in-list (files-under dir))])
      (when (for/or ([line (in-list (source-lines f))])
              (regexp-match? forbidden-line line))
        (set! bad (cons f bad))))))
(check-equal? (reverse bad) '())

;; plugins 只通过 api/* 访问 world / core；不直接 require model/world 或 core/*。
(define plugin-forbidden-line
  #px"(require|only-in|prefix-in|except-in).*(model/world\\.rkt|\\.\\./core/|\\.\\./host/)")
(define plugin-bad '())
(define plugin-dir (build-path root "plugins"))
(when (directory-exists? plugin-dir)
  (for ([f (in-list (files-under plugin-dir))])
    (when (for/or ([line (in-list (source-lines f))])
            (regexp-match? plugin-forbidden-line line))
      (set! plugin-bad (cons f plugin-bad)))))
(check-equal? (reverse plugin-bad) '())

;; 语义层 / 语言层不出现模块级可变缓存（box / make-hash / delay / semaphore 顶层值）。
(define top-mutable-line
  #px"^\\(define\\s+[^\n(]+\\s*\\(\\s*(make-hash|make-hasheq|make-weak-hash|box|make-semaphore|delay)\\b")
(define mutable-hits '())
(for ([d (in-list '("model" "ops" "plugins" "lang" "api"))])
  (define dir (build-path root d))
  (when (directory-exists? dir)
    (for ([f (in-list (files-under dir))])
      (when (for/or ([line (in-list (source-lines f))])
              (regexp-match? top-mutable-line line))
        (set! mutable-hits (cons f mutable-hits))))))
(check-equal? (reverse mutable-hits) '())
