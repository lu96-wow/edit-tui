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

;; resource 级动态键表：按顺序查询这些 scope 的 program / host 表。
;; 值保持纯 S-expr，可随 resource 序列化；当前 active view 对应 resource 切换时
;; 自然切换整套键表。
(define (mode-command-stack mode)
  (list 'command-stack (or mode 'text) 'editor))
