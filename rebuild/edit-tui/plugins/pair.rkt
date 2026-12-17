#lang racket

;;; rebuild/edit-tui/plugins/pair.rkt —— 自动配对插件（完整规则）
;;;
;;; before-insert transform：
;;;   · 输入闭符号且右侧是同一符号 -> 跳过，不重复插入；
;;;   · 输入开符号 -> 自动补闭符号，光标停在中间；
;;;   · 右侧已有闭符号时先判断它是否“属于外层括号”：
;;;     有主则补新闭符号，孤儿闭符号才复用；
;;;   · C 的 < > 只在 #include 指令里配对。
;;;
;;; before-delete transform：
;;;   · 光标在空配对中间/前面的 Backspace/Delete 一次删一对；
;;;   · C #include <> 的空配对同样成对删除。

(require (except-in racket/list range)
         racket/string
         "../api/value.rkt"
         "../api/plugin.rkt"
         "../api/query.rkt"
         (only-in "../lang/racket/base/lex.rkt"
                  tokenize token-kind token-start token-end)
         (only-in "../lang/c/base/lex.rkt"
                  c-tokenize c-token-kind c-token-start c-token-end)
         (only-in "../lang/shared/bracket.rkt"
                  generic-bracket-stack-after-lines))

(provide pair-plugin)

(define default-pair-specs
  (list (cons #\( #\)) (cons #\[ #\]) (cons #\{ #\})
        (cons #\" #\") (cons #\' #\')))

(define pair-specs
  (hash
   'racket (list (cons #\( #\)) (cons #\[ #\]) (cons #\{ #\}) (cons #\" #\"))
   'c default-pair-specs))

(define (pair-specs-for mode)
  (hash-ref pair-specs mode default-pair-specs))

(define (pair-close-char mode c)
  (define p (assv c (pair-specs-for mode)))
  (and p (cdr p)))

(define (pair-open-char? mode c) (and (pair-close-char mode c) #t))
(define (pair-close-char? mode c)
  (and (memv c (map cdr (pair-specs-for mode))) #t))

(define (mode-of world vid)
  (define did (q-view-doc-id world vid))
  (or (and did (q-doc-mode world did)) 'text))

(define (lines-at world vid)
  (define text (q-view-text world vid))
  (and text (string-split text "\n" #:trim? #f)))

(define (line-text-at world vid line)
  (define lines (lines-at world vid))
  (and lines (< line (length lines)) (list-ref lines line)))

(define (line-before-caret world vid pt)
  (define line (line-text-at world vid (point-line pt)))
  (define col (min (point-column pt) (if line (string-length line) 0)))
  (and line (substring line 0 col)))

;; C #include 指令检测：< > 只在 include 行里成对。
(define (include-directive-line? world vid line)
  (define l (line-text-at world vid line))
  (and l (regexp-match? #rx"^[ \t]*#[ \t]*include([ \t]|<)" l)))

(define (include-open-context? world vid pt)
  (regexp-match? #rx"^[ \t]*#[ \t]*include[ \t]*$"
                 (line-before-caret world vid pt)))

(define (include-angle-context? world vid pt)
  (regexp-match? #rx"^[ \t]*#[ \t]*include[ \t]*<[^>]*$"
                 (line-before-caret world vid pt)))

(define (char-after world vid pt)
  (define line (line-text-at world vid (point-line pt)))
  (define col (point-column pt))
  (and line (< col (string-length line)) (string-ref line col)))

(define (char-at world vid line col)
  (define l (line-text-at world vid line))
  (and l (< col (string-length l)) (string-ref l col)))

(define (char-before world vid pt)
  (define line (line-text-at world vid (point-line pt)))
  (define col (point-column pt))
  (and line (> col 0) (<= col (string-length line)) (string-ref line (sub1 col))))

;;; ════════════════ 括号 ownership（右侧闭符号是否已有主人） ════════════════

(define bracket-pairs '((#\( . #\)) (#\[ . #\]) (#\{ . #\})))
(define close->open (map (lambda (p) (cons (cdr p) (car p))) bracket-pairs))
(define (bracket-open? c) (and (assv c bracket-pairs) #t))
(define (bracket-close? c) (and (assv c close->open) #t))
(define (matching-open c) (cdr (assv c close->open)))

(define (text-before-caret world vid pt)
  (define text (q-view-text world vid))
  (define line (point-line pt))
  (define col (point-column pt))
  (and text
       (let ([lines (string-split text "\n" #:trim? #f)])
         (and (< line (length lines))
              (let* ([head (take lines line)]
                     [cur (list-ref lines line)])
                (string-append
                 (if (null? head) "" (string-append (string-join head "\n") "\n"))
                 (substring cur 0 (min col (string-length cur)))))))))

(define (racket-bracket-chars text)
  (define lines (string-split text "\n" #:trim? #f))
  (define token-lines (tokenize text))
  (apply string-append
         (for/list ([line (in-list lines)]
                    [tokens (in-list token-lines)])
           (apply string-append
                  (for/list ([t (in-list tokens)]
                             #:when (eq? (token-kind t) 'paren))
                    (substring line (token-start t)
                               (min (token-end t) (string-length line))))))))

(define (c-bracket-chars text)
  (define lines (string-split text "\n" #:trim? #f))
  (define token-lines (c-tokenize text))
  (apply string-append
         (for/list ([line (in-list lines)]
                    [tokens (in-list token-lines)])
           (apply string-append
                  (for/list ([t (in-list tokens)]
                             #:when (eq? (c-token-kind t) 'punct))
                    (substring line (c-token-start t)
                               (min (c-token-end t) (string-length line))))))))

(define (fold-bracket-chars chars stack)
  (for/fold ([st stack]) ([ch (in-string chars)])
    (cond
      [(bracket-open? ch) (cons ch st)]
      [(bracket-close? ch)
       (if (and (pair? st) (eqv? (car st) (matching-open ch)))
           (cdr st)
           st)]
      [else st])))

(define (bracket-stack-before-caret world vid pt mode)
  (define prefix (text-before-caret world vid pt))
  (and prefix
       (case mode
         [(racket) (fold-bracket-chars (racket-bracket-chars prefix) '())]
         [(c) (fold-bracket-chars (c-bracket-chars prefix) '())]
         [else
          (generic-bracket-stack-after-lines
           (string-split prefix "\n" #:trim? #f))])))

(define (closer-owned? world vid pt mode open)
  (define stack (bracket-stack-before-caret world vid pt mode))
  (and (pair? stack) (eqv? (car stack) open)))

(define (empty-pair-at-caret? world vid pt mode at-left at-right)
  (and at-left at-right
       (pair-open-char? mode at-left)
       (eqv? (pair-close-char mode at-left) at-right)))

;;; ════════════════ hooks ════════════════

(define (before-insert caps world plan ps)
  (define vid (edit-plan-vid plan))
  (define text (edit-plan-text plan))
  (define mode (mode-of world vid))
  (define pt (edit-plan-point plan))
  (define next (char-after world vid pt))
  (cond
    [(or (not text) (not (= 1 (string-length text))))
     (values plan ps '() #t)]
    [else
     (define c (string-ref text 0))
     (cond
       ;; C #include <>：只在 include 上下文配对。
       [(and (eq? mode 'c) (char=? c #\<) (include-open-context? world vid pt))
        (if (eqv? next #\>)
            (values (struct-copy edit-plan plan [text text] [caret-delta 0])
                    ps '() #t)
            (values (struct-copy edit-plan plan
                                 [text "<>"]
                                 [caret-delta -1])
                    ps '() #t))]
       [(and (eq? mode 'c) (char=? c #\>)
             (include-angle-context? world vid pt)
             (eqv? next #\>))
        (values (struct-copy edit-plan plan [text ""] [caret-delta 1])
                ps '() #t)]
       ;; 闭符号跳过。
       [(and (pair-close-char? mode c) (eqv? next c))
        (values (struct-copy edit-plan plan [text ""] [caret-delta 1])
                ps '() #t)]
       [(pair-open-char? mode c)
        (define close (pair-close-char mode c))
        (define reuse?
          (and (eqv? next close)
               (or (eqv? c close)
                   (not (closer-owned? world vid pt mode c)))))
        (if reuse?
            (values (struct-copy edit-plan plan [text text] [caret-delta 0])
                    ps '() #t)
            (values (struct-copy edit-plan plan
                                 [text (string-append text (string close))]
                                 [caret-delta -1])
                    ps '() #t))]
       [else (values plan ps '() #t)])]))

(define (before-delete caps world plan ps)
  (define vid (edit-plan-vid plan))
  (define kind (edit-plan-kind plan))
  (define mode (mode-of world vid))
  (define pt (edit-plan-point plan))
  (define line-no (point-line pt))
  (define col (point-column pt))
  (define line (line-text-at world vid line-no))
  (cond
    [(not line) (values plan ps '() #t)]
    [else
     (define at-left (and (positive? col) (<= col (string-length line))
                          (string-ref line (sub1 col))))
     (define at-right (and (< col (string-length line)) (string-ref line col)))
     (define next-after-right
       (and at-right (< (add1 col) (string-length line))
            (string-ref line (add1 col))))
     (cond
       ;; C include <> 空配对：只在 include 指令行删除。
       [(and (eq? mode 'c) (eq? kind 'backspace)
             (include-directive-line? world vid line-no)
             (eqv? at-left #\<) (eqv? at-right #\>))
        (values (struct-copy edit-plan plan
                             [delete-plan (list 'backspace 'delete)])
                ps '() #t)]
       [(and (eq? mode 'c) (eq? kind 'delete)
             (include-directive-line? world vid line-no)
             (eqv? at-right #\<) (eqv? next-after-right #\>))
        (values (struct-copy edit-plan plan
                             [delete-plan (list 'delete 'delete)])
                ps '() #t)]
       ;; Backspace：光标左边是开符号，右边是配对闭符号。
       [(and (eq? kind 'backspace)
             (empty-pair-at-caret? world vid pt mode at-left at-right))
        (values (struct-copy edit-plan plan
                             [delete-plan (list 'backspace 'delete)])
                ps '() #t)]
       ;; Delete：光标右边是开符号，再右边是配对闭符号。
       [(and (eq? kind 'delete)
             at-right
             (pair-open-char? mode at-right)
             (eqv? (pair-close-char mode at-right) next-after-right))
        (values (struct-copy edit-plan plan
                             [delete-plan (list 'delete 'delete)])
                ps '() #t)]
       [else (values plan ps '() #t)])]))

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
