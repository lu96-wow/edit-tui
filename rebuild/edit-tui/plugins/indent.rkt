#lang racket

;;; rebuild/edit-tui/plugins/indent.rkt —— Enter 换行缩进（使用纯语言层）

(require racket/string
         "../api/value.rkt"
         "../api/plugin.rkt"
         "../api/query.rkt"
         (only-in "../lang/racket/base/indent.rkt" racket-indent-for-newline)
         (only-in "../lang/c/base/indent.rkt" c-indent-for-newline))

(provide indent-plugin)

(define (before-insert caps world plan ps)
  (define text (edit-plan-text plan))
  (cond
    [(not (equal? text "\n")) (values plan ps '() #t)]
    [else
     (define vid (edit-plan-vid plan))
     (define did (q-view-doc-id world vid))
     (define mode (and did (q-doc-mode world did)))
     (define pt (edit-plan-point plan))
     (define line (point-line pt))
     (define col (point-column pt))
     (define whole (or (q-view-text world vid) ""))
     (define indent
       (case mode
         [(racket) (racket-indent-for-newline whole line col)]
         [(c) (c-indent-for-newline whole line col)]
         [else #f]))
     (values (struct-copy edit-plan plan
                          [text (string-append "\n" (or indent ""))])
             ps '() #t)]))

(define indent-plugin
  (make-plugin
   #:id 'indent
   #:state #t
   #:hooks
   (list
    (make-hook #:owner 'indent #:id 'newline-indent
               #:operation 'insert #:phase 'transform #:priority 20
               #:fn before-insert))))
