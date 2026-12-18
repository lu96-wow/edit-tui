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

;; 用 reader 解析完整顶层形式，避免漏掉跨多行的 require。
(define (source-forms f)
  (define lines (source-lines f))
  (define lines*
    (if (and (pair? lines)
             (regexp-match? #rx"^#(?:lang|!)[ \t]" (car lines)))
        (cdr lines)
        lines))
  (let ([in (open-input-string (string-join lines* "\n"))])
    (let loop ([acc '()])
      (define x (read in))
      (if (eof-object? x)
          (reverse acc)
          (loop (cons x acc))))))

(define (require-paths-in-form form)
  (cond
    [(and (pair? form) (eq? (car form) 'require))
     (let walk ([x (cdr form)])
       (cond
         [(string? x) (if (regexp-match? #rx"\\.rkt$" x) (list x) '())]
         [(list? x) (append* (for/list ([y (in-list x)]) (walk y)))]
         [else '()]))]
    [else '()]))

(define (module-require-paths f)
  (append* (for/list ([form (in-list (source-forms f))])
             (require-paths-in-form form))))

(define (resolved-require-paths f)
  (define base (path-only (path->complete-path (string->path f))))
  (for/list ([s (in-list (module-require-paths f))])
    (path->string (simplify-path (build-path base (string->path s)) #f))))

;; model / ops / api / plugins / config 不 require host / tui / 文件 IO / 线程 / 时间。
(define forbidden-line
  #px"(require|only-in|prefix-in|except-in).*(host/|\"tui\"|racket/file|racket/thread|racket/port|racket/async-channel|current-seconds|system\\*|subprocess|file->string|display-to-file)")

(define checked-dirs '("core/model" "core/ops" "api" "plugins" "config"))
(define bad '())
(for ([d (in-list checked-dirs)])
  (define dir (build-path root d))
  (when (directory-exists? dir)
    (for ([f (in-list (files-under dir))])
      (when (for/or ([line (in-list (source-lines f))])
              (regexp-match? forbidden-line line))
        (set! bad (cons f bad))))))
(check-equal? (reverse bad) '())

;; plugins 只通过 api/* 访问 world / core；不直接 require model / ops / core / host。
(define (path-string-contains? s sub)
  (regexp-match? (regexp (regexp-quote sub)) (string-replace s "\\" "/")))
(define (plugin-internal-require? target)
  (or (path-string-contains? target "/edit-tui/core/")
      (path-string-contains? target "/edit-tui/model/")
      (path-string-contains? target "/edit-tui/ops/")
      (path-string-contains? target "/edit-tui/host/")
      (path-string-contains? target "/edit-tui/lang/")
      (path-string-contains? target "/core/")))
(define plugin-bad '())
(define plugin-dir (build-path root "plugins"))
(when (directory-exists? plugin-dir)
  (for ([f (in-list (files-under plugin-dir))])
    (when (for/or ([target (in-list (resolved-require-paths f))])
            (plugin-internal-require? target))
      (set! plugin-bad (cons f plugin-bad)))))
(check-equal? (reverse plugin-bad) '())

;; 物理归属迁移后，旧 model/ops 目录不能再出现。
(check-false (directory-exists? (build-path root "model")))
(check-false (directory-exists? (build-path root "ops")))

;; 语义层 / 语言层不出现模块级可变缓存（box / make-hash / delay / semaphore 顶层值）。
(define top-mutable-line
  #px"^\\(define\\s+[^\n(]+\\s*\\(\\s*(make-hash|make-hasheq|make-weak-hash|box|make-semaphore|delay)\\b")
(define mutable-hits '())
(for ([d (in-list '("core/model" "core/ops" "plugins" "lang" "api"))])
  (define dir (build-path root d))
  (when (directory-exists? dir)
    (for ([f (in-list (files-under dir))])
      (when (for/or ([line (in-list (source-lines f))])
              (regexp-match? top-mutable-line line))
        (set! mutable-hits (cons f mutable-hits))))))
(check-equal? (reverse mutable-hits) '())

;; edit-tui 只能通过根 core/api/* 使用 core；不得直接 require core/text|editor|view 内部。
(define core-internal-bad '())
(define edit-tui-dir root)
(for ([f (in-list (files-under root))])
  (when (for/or ([target (in-list (resolved-require-paths f))])
          (and (regexp-match? #rx"/core/(text|view|editor)/" target)
               (not (regexp-match? #rx"^/.*/edit-tui/core/" target))))
    (set! core-internal-bad (cons f core-internal-bad))))
(check-equal? (reverse core-internal-bad) '())
