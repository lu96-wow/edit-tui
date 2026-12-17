#lang racket

;;; rebuild/edit-tui/plugins/pair.rkt —— 纯自动配对插件

(require racket/string
         "../api/value.rkt"
         "../api/plugin.rkt"
         "../api/query.rkt")

(provide pair-plugin)

(define default-pairs
  (list (cons #\( #\)) (cons #\[ #\]) (cons #\{ #\})
        (cons #\" #\") (cons #\' #\')))

(define racket-pairs
  (list (cons #\( #\)) (cons #\[ #\]) (cons #\{ #\}) (cons #\" #\")))

(define c-pairs default-pairs)

(define (pairs-for-mode mode)
  (case mode
    [(racket) racket-pairs]
    [(c) c-pairs]
    [else default-pairs]))

(define (open? pairs c) (and (assv c pairs) #t))
(define (close-char pairs c) (let ([p (assv c pairs)]) (and p (cdr p))))
(define (close? pairs c) (and (memv c (map cdr pairs)) #t))

(define (mode-of caps world vid)
  (define did (q-view-doc-id world vid))
  (or (and did (q-doc-mode world did)) 'text))

(define (line-at caps world vid line)
  (define text (q-view-text world vid))
  (and text
       (let ([lines (string-split text "\n" #:trim? #f)])
         (and (< line (length lines)) (list-ref lines line)))))

(define (char-after caps world vid line col)
  (define l (line-at caps world vid line))
  (and l (< col (string-length l)) (string-ref l col)))

(define (char-before caps world vid line col)
  (define l (line-at caps world vid line))
  (and l (> col 0) (<= col (string-length l))
       (string-ref l (sub1 col))))

(define (before-insert caps world plan ps)
  (define vid (edit-plan-vid plan))
  (define text (edit-plan-text plan))
  (define mode (mode-of caps world vid))
  (define pairs (pairs-for-mode mode))
  (define pt (edit-plan-point plan))
  (define line (point-line pt))
  (define col (point-column pt))
  (cond
    [(or (not text) (not (= 1 (string-length text))))
     (values plan ps '() #t)]
    [else
     (define c (string-ref text 0))
     (define next (char-after caps world vid line col))
     (cond
       [(and (close? pairs c) (eqv? next c))
        (values (struct-copy edit-plan plan [text ""] [caret-delta 1])
                ps '() #t)]
       [(open? pairs c)
        (define close (close-char pairs c))
        (values (struct-copy edit-plan plan
                             [text (string c close)]
                             [caret-delta -1])
                ps '() #t)]
       [else (values plan ps '() #t)])]))

(define (before-delete caps world plan ps)
  (define vid (edit-plan-vid plan))
  (define kind (edit-plan-kind plan))
  (define mode (mode-of caps world vid))
  (define pairs (pairs-for-mode mode))
  (define pt (edit-plan-point plan))
  (define line (point-line pt))
  (define col (point-column pt))
  (define left (char-before caps world vid line col))
  (define right (char-after caps world vid line col))
  (cond
    [(and left right
          (open? pairs left)
          (eqv? (close-char pairs left) right))
     (values (struct-copy edit-plan plan
                          [delete-plan (if (eq? kind 'backspace)
                                           '(backspace delete)
                                           '(delete backspace))])
             ps '() #t)]
    [else (values plan ps '() #t)]))

(define pair-plugin
  (make-plugin
   #:id 'pair
   #:state #t
   #:hooks
   (list
    (make-hook #:owner 'pair #:id 'auto-pair
               #:operation 'insert #:phase 'transform #:priority 10
               #:fn before-insert)
    (make-hook #:owner 'pair #:id 'delete-pair
               #:operation 'delete #:phase 'transform #:priority 10
               #:fn before-delete))))
