#lang racket

;;; rebuild/edit-tui/model/mode.rkt —— 文件 mode 判断（纯）

(require racket/path
         racket/string)

(provide doc-mode-for mode-command-stack)

(define (path-extension p)
  (and p (let ([e (path-get-extension (string->path p))])
           (and e (string-downcase (if (path? e) (path->string e) (format "~a" e)))))))

(define (doc-mode-for path text)
  (define ext (path-extension path))
  (cond
    [(or (equal? ext ".c") (equal? ext ".h")) 'c]
    [(equal? ext ".rkt") 'racket]
    [(and text (regexp-match? #rx"^#lang[ \t]+racket" (or text ""))) 'racket]
    [else 'text]))

;; 新的命令系统不把资源 stack 存进 resource；保留占位返回 #f。
(define (mode-command-stack mode) #f)
