#lang racket

;;; edit-tui/rebuild/keymap/help.rkt —— 由有效 keymap + i18n 生成帮助文档（纯）
;;;
;;; 不再维护静态 help 文本副本：改按键 / 禁用插件 / 切换语言后，
;;; 启动时重新生成即可得到一致的帮助内容。

(require racket/string
         "../messages/core.rkt"
         "core.rkt"
         "parse.rkt")

(provide generate-help-lines
         generate-help-text)

(define (localized-text m locale fallback)
  (cond
    [(hash? m)
     (or (hash-ref m locale #f)
         (hash-ref m "en" #f)
         (for/first ([v (in-hash-values m)] #:when (string? v)) v)
         (format "~a" fallback))]
    [(string? m) m]
    [else (format "~a" fallback)]))

(define (binding-line b i18n width)
  (define label (keymap-binding-keys-label b))
  (define locale (i18n-locale i18n))
  (define desc
    (localized-text (hash-ref b 'help #f) locale (hash-ref b 'command "")))
  (format "  ~a~a  ~a"
          label
          (make-string (max 0 (- width (string-length label))) #\space)
          desc))

(define (generate-help-lines km i18n)
  (define locale (i18n-locale i18n))
  (define groups (keymap-groups km))
  (define bindings (keymap-bindings km))
  (define sections
    (for/list ([g (in-list groups)]
               #:do [(define gid (hash-ref g 'id #f))
                     (define rows
                       (sort
                        (for/list ([b (in-list bindings)]
                                   #:when (equal? (hash-ref b 'group #f) gid)
                                   #:when (pair? (hash-ref b 'key-seqs '())))
                          b)
                        (lambda (a b)
                          (define oa (hash-ref a 'order 0))
                          (define ob (hash-ref b 'order 0))
                          (cond
                            [(< oa ob) #t]
                            [(> oa ob) #f]
                            [else (string<? (format "~a" (hash-ref a 'id ""))
                                            (format "~a" (hash-ref b 'id "")))]))))
                     (define notes-map (hash-ref g 'notes #f))
                     (define notes
                       (and notes-map
                            (localized-text notes-map locale (hash-ref g 'id ""))))]
               #:when (or (pair? rows) notes))
      (define title
        (localized-text (hash-ref g 'title #f) locale (hash-ref g 'id "")))
      (define width
        (for/fold ([m 0]) ([b (in-list rows)])
          (max m (string-length (keymap-binding-keys-label b)))))
      (append
       (list title)
       (for/list ([b (in-list rows)]) (binding-line b i18n width))
       (if notes (list (string-append "  " notes)) '())
       (list ""))))
  (define body (append* sections))
  (define trimmed
    (let loop ([xs body])
      (cond
        [(and (pair? xs) (equal? (last xs) "")) (loop (drop-right xs 1))]
        [else xs])))
  (append (list (i18n-tr i18n 'keymap.help.header) "")
          trimmed))

(define (generate-help-text km i18n)
  (string-join (generate-help-lines km i18n) "\n"))
