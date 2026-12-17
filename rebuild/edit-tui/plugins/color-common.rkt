#lang racket

;;; rebuild/edit-tui/plugins/color-common.rkt —— 纯 color / bracket face 合成工具
;;;
;;; 供 racket-color / c-color / bracket-color 共用：
;;;   · role -> face 层（syntax / word / bracket 按固定顺序合成）
;;;   · 光标所在 symbol 的 word-color suppress
;;;   · 光标所在括号 + 严格配对括号的 match role
;;;
;;; 不写 world、不碰 async/IO；输入全部显式。

(require (except-in racket/list range)
         "../api/value.rkt"
         "../api/query.rkt"
         "../lang/shared/edit.rkt"
         "../lang/shared/bracket.rkt")

(provide doc-focus-info
         role->face-layer
         word-range-at
         focus-suppress
         bracket-match-roles
         line->faces
         faces-track
         faces-dirty-lines
         faces-track->rows
         changes->line-edits)

(define (doc-focus-info world did)
  (define vid (q-focus-view-id world))
  (define fdid (and vid (q-view-doc-id world vid)))
  (and (equal? fdid did)
       (let ([line (q-view-point-line world vid)]
             [col (q-view-point-column world vid)])
         (and line col (cons line col)))))

(define (bracket-glyph-role? role)
  (and role (generic-bracket-glyph-bg-role role) #t))

;; 括号字符 / 配对标记：前景用同层提亮色，背景仍用该层深度背景。
(define (role->face-layer role)
  (cond
    [(bracket-glyph-role? role)
     (face role (generic-bracket-glyph-bg-role role) '())]
    [(generic-bracket-role? role) (face #f role '())]
    [else (face role #f '())]))

(define (role-at roles i)
  (and roles
       (< i (vector-length roles))
       (vector-ref roles i)))

;; 光标所在 symbol token 的 [start,end)。word-roles : vector line -> vector role|#f
(define (word-range-at word-roles line col)
  (cond
    [(or (not (exact-nonnegative-integer? line))
         (>= line (vector-length word-roles)))
     #f]
    [else
     (define roles (vector-ref word-roles line))
     (define n (vector-length roles))
     (define idx
       (cond
         [(and (< col n) (vector-ref roles col)) col]
         [(and (> col 0) (<= col n) (vector-ref roles (sub1 col))) (sub1 col)]
         [else #f]))
     (cond
       [(not idx) #f]
       [else
        (define role (vector-ref roles idx))
        (define start
          (let loop ([i idx])
            (if (and (> i 0) (equal? (vector-ref roles (sub1 i)) role))
                (loop (sub1 i))
                i)))
        (define end
          (let loop ([i (add1 idx)])
            (if (and (< i n) (equal? (vector-ref roles i) role))
                (loop (add1 i))
                i)))
        (cons start end)])]))

;; focus 在 doc 内时：返回 (cons line (cons start end)) | #f
(define (focus-suppress word-roles focus)
  (and focus
       (let ([range (word-range-at word-roles (car focus) (cdr focus))])
         (and range (cons (car focus) range)))))

;; 光标在括号上时，返回 match role hash（line . col -> match role）| #f。
;; pairs : hash (line . col) -> (line . col)，只在光标命中括号时使用。
(define (bracket-match-roles bracket-roles focus pairs)
  (and focus pairs
       (let ([bpos (generic-bracket-position-at-focus bracket-roles focus)])
         (and bpos
              (let ([other (hash-ref pairs bpos #f)])
                (and other
                     (generic-bracket-match-roles bracket-roles (list bpos other))))))))

;; 单行合成：bracket 底层 → word → syntax 覆盖。
;; syntax/word/bracket 都可以是 #f（该层不存在）；suppress = (cons line (cons a b)) | #f。
(define (line->faces syntax word bracket suppress match-roles line-no)
  (define n
    (max (if syntax (vector-length syntax) 0)
         (if word (vector-length word) 0)
         (if bracket (vector-length bracket) 0)))
  (define sl (and suppress (car suppress)))
  (define sr (and suppress (cdr suppress)))
  (for/vector ([i (in-range n)])
    (define f #f)
    (define br0 (role-at bracket i))
    (define br (or (and match-roles (hash-ref match-roles (cons line-no i) #f))
                   br0))
    (when br (set! f (compose-face f (role->face-layer br))))
    (define suppressed?
      (and sl (= sl line-no) sr
           (>= i (car sr)) (< i (cdr sr))))
    (define wr (and word (not suppressed?) (role-at word i)))
    (when wr (set! f (compose-face f (role->face-layer wr))))
    (define sr* (and syntax (role-at syntax i)))
    (when sr* (set! f (compose-face f (role->face-layer sr*))))
    f))

(define (faces-track syntax-lines word-lines bracket-lines suppress match-roles)
  (define n
    (max (if syntax-lines (vector-length syntax-lines) 0)
         (if word-lines (vector-length word-lines) 0)
         (if bracket-lines (vector-length bracket-lines) 0)))
  (for/list ([line-no (in-range n)])
    (line->faces (and syntax-lines (vector-ref syntax-lines line-no))
                 (and word-lines (vector-ref word-lines line-no))
                 (and bracket-lines (vector-ref bracket-lines line-no))
                 suppress match-roles line-no)))

(define (faces-dirty-lines syntax-lines word-lines bracket-lines
                          suppress match-roles dirty-lines)
  (for/list ([ln (in-list dirty-lines)])
    (cons ln
          (line->faces (and syntax-lines (vector-ref syntax-lines ln))
                       (and word-lines (vector-ref word-lines ln))
                       (and bracket-lines (vector-ref bracket-lines ln))
                       suppress match-roles ln))))

(define (faces-track->rows track)
  (for/list ([row (in-list track)])
    (cond [(vector? row) (vector->list row)]
          [(list? row) row]
          [else #f])))

(define (changes->line-edits changes)
  (for/list ([ch (in-list changes)])
    (define before (change-before ch))
    (define after (change-after ch))
    (line-edit (point-line (range-start before))
               (point-line (range-end before))
               (point-line (range-start after))
               (point-line (range-end after)))))
