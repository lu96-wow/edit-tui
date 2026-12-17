#lang racket

;;; rebuild/edit-tui/model/mode.rkt —— 文件 mode 判断（纯）

(require racket/path
         racket/string
         "../lang/c/base/file.rkt")

(provide doc-mode-for mode-command-stack)

(define racket-exts '(#".rkt" #".rktl" #".rktd" #".scrbl"))

(define (racket-file? p)
  (and p
       (let ([ext (path-get-extension (if (path? p) p (string->path p)))])
         (and ext (member ext racket-exts) #t))))

(define (racket-text? text)
  (and (string? text)
       (regexp-match? #rx"^[ \t]*#lang[ \t]+racket" text)))

(define (doc-mode-for path text)
  (cond
    [(racket-file? path) 'racket]
    [(c-file? path) 'c]
    [(and (not path) (racket-text? text)) 'racket]
    [(and (not path) (c-text? text)) 'c]
    [else 'text]))

;; 新的命令系统不把资源 stack 存进 resource；保留占位返回 #f。
(define (mode-command-stack mode) #f)
