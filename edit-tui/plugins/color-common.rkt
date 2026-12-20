#lang racket

;;; edit-tui/plugins/color-common.rkt —— 纯 color / bracket face 合成工具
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
         "../api/lang/shared.rkt"
         "../api/state-codec.rkt")

(provide color-state?
         color-state-empty
         color-state-ref
         color-state-set
         color-state-remove
         color-entry
         color-entry-version
         color-entry-focus
         color-entry-current?
         doc-focus-info
         racket-doc?
         role->face-layer
         word-range-in-line
         word-range-at
         focus-suppress
         focus-suppress-line
         focus-word-suppress
         bracket-match-roles
         bracket-match-roles/lines
         line->faces
         faces-track
         faces-dirty-lines
         faces-track->rows
         changes->line-edits
         line-edits->data
         data->line-edits
         changes->line-edit-data
         focus-affected-lines
         old-line->new-line
         map-old-lines
         make-face-request
         unpack-face-request
         face-response)

;; 颜色插件的请求状态：
;;   (color-requests (schema . 1) (requests . ((did . (version focus)) ...)))
;; face 结果当前对应哪个 text-version/focus 存在 doc meta 的 face-key，插件从
;; world 读它；这里只记录最近一次请求/已应用到的 doc version 与 focus。
(define (color-entry version focus) (list version focus))
(define (color-entry-version e) (and (pair? e) (car e)))
(define (color-entry-focus e) (and (pair? e) (pair? (cdr e)) (cadr e)))
(define (color-entry-current? e version focus)
  (and (pair? e)
       (equal? (color-entry-version e) version)
       (equal? (color-entry-focus e) focus)))

(define (color-state? ps) (record? ps 'color-requests))
(define (color-state-empty) (make-record 'color-requests (list (cons 'schema 1) (cons 'requests '()))))
(define (color-state-ref ps did)
  (and (color-state? ps)
       (alist-ref (record-ref ps 'requests '()) did #f)))
(define (color-state-set ps did v)
  (define base (if (color-state? ps) ps (color-state-empty)))
  (define reqs (alist-set (record-ref base 'requests '()) did v))
  (make-record 'color-requests (list (cons 'schema 1) (cons 'requests (alist-sorted reqs)))))
(define (color-state-remove ps did)
  (define base (if (color-state? ps) ps (color-state-empty)))
  (define reqs (alist-remove (record-ref base 'requests '()) did))
  (make-record 'color-requests (list (cons 'schema 1) (cons 'requests (alist-sorted reqs)))))

;; 无 resource 的临时文档（scratch / 未命名 buffer）按首行 #lang racket 识别为
;; Racket；有 resource 时 mode 以 resource 为准，不能被内容覆盖。racket-color 与
;; bracket-color 必须共用同一判定，保证同一 doc 只有一个 face writer。
(define (racket-doc? world did)
  (or (eq? (q-doc-mode world did) 'racket)
      (and (not (q-resource-for-doc world did))
           (let ([first (q-doc-line world did 0)])
             (and first
                  (regexp-match? #rx"^[ \t]*#lang[ \t]+racket" first))))))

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

;; 单行 word role 向量中，col 所在词的 [start,end) | #f。
(define (word-range-in-line roles col)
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
     (cons start end)]))

;; 光标所在 symbol token 的 [start,end)。word-roles : vector line -> vector role|#f
(define (word-range-at word-roles line col)
  (cond
    [(or (not (exact-nonnegative-integer? line))
         (>= line (vector-length word-roles)))
     #f]
    [else
     (word-range-in-line (vector-ref word-roles line) col)]))

;; focus 在 doc 内时：返回 (cons line (cons start end)) | #f
(define (focus-suppress word-roles focus)
  (and focus
       (let ([range (word-range-at word-roles (car focus) (cdr focus))])
         (and range (cons (car focus) range)))))

;; 只有焦点所在行的 word role 向量时直接算 suppress。
(define (focus-suppress-line line-word-roles focus)
  (and focus
       (let ([range (word-range-in-line line-word-roles (cdr focus))])
         (and range (cons (car focus) range)))))

(define (list-line-at lines ln)
  (and (exact-nonnegative-integer? ln)
       (< ln (length lines))
       (list-ref lines ln)))

;; 通用 text / C 文档：按行表现算焦点所在词的 suppress。
(define (focus-word-suppress lines focus)
  (and focus
       (let ([line (list-line-at lines (car focus))])
         (and line
              (focus-suppress-line (generic-word-color-line line) focus)))))

;; 光标在括号上时，返回 match role hash（line . col -> match role）| #f。
;; pairs : hash (line . col) -> (line . col)，只在光标命中括号时使用。
(define (bracket-match-roles/lines bracket-roles focus lines)
  (define bpos (generic-bracket-position-at-focus bracket-roles focus))
  (define partner (and bpos (generic-bracket-find-pair lines bracket-roles bpos)))
  (and partner
       (generic-bracket-match-roles bracket-roles (list bpos partner))))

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
    (define br0 (role-at bracket i))
    (define br (or (and match-roles (hash-ref match-roles (cons line-no i) #f))
                   br0))
    (define suppressed?
      (and sl (= sl line-no) sr
           (>= i (car sr)) (< i (cdr sr))))
    (define wr (and word (not suppressed?) (role-at word i)))
    (define sr* (and syntax (role-at syntax i)))
    (compose-face
     (compose-face
      (compose-face #f (and br (role->face-layer br)))
      (and wr (role->face-layer wr)))
     (and sr* (role->face-layer sr*)))))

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

(define (line-edits->data edits)
  (for/list ([e (in-list edits)])
    (list (line-edit-old-start e) (line-edit-old-end e)
          (line-edit-new-start e) (line-edit-new-end e))))

(define (data->line-edits data)
  (for/list ([x (in-list data)])
    (apply line-edit x)))

(define (changes->line-edit-data changes)
  (line-edits->data (changes->line-edits changes)))

;; face 请求只携带键/编辑描述；worker 通过 read-snapshot 直接读目标版本文档：
;;   did base-text-version text-version kind edits-data focus base-key
;; base-key = doc 当前 face-key（(text-version focus) | #f），从 world 读；
;; 和 worker cache 的上一份结果 key 一致才返回 delta，否则回退 full rows。
(define (make-face-request did base-text-version text-version kind edits-data focus base-key)
  (list did base-text-version text-version kind edits-data focus base-key))

;; shell 传给 face service 的输入：(list cached-payload payload)。
(define (unpack-face-request input)
  (define cached (car input))
  (define payload (cadr input))
  (define-values (did base-text-version text-version kind edits-data focus base-key)
    (apply values payload))
  (values cached did base-text-version text-version kind edits-data focus base-key))

;; face service 返回：(list token mode rows new-cache)
;; mode = 'full（rows = 全部行）| 'delta（rows = ((line . row) ...)）
(define (face-response token mode rows cache) (list token mode rows cache))

;; focus 影响到的行：word suppress 行 + bracket match 位置所在行。
(define (focus-affected-lines suppress match-roles)
  (sort
   (remove-duplicates
    (append
     (if suppress (list (car suppress)) '())
     (if (and match-roles (hash? match-roles))
         (for/list ([k (in-hash-keys match-roles)]) (car k))
         '())))
   <))

;; 把旧坐标的行号按 line-edits 映射到新坐标；落在被替换区间内返回 #f
;; （该区域的新行已在 edits->dirty-lines 里）。
(define (old-line->new-line edits line)
  (let loop ([es (sort edits < #:key line-edit-old-start)]
             [shift 0])
    (cond
      [(null? es) (+ line shift)]
      [else
       (define e (car es))
       (define os (line-edit-old-start e))
       (define oe (line-edit-old-end e))
       (cond
         [(< line os) (+ line shift)]
         [(>= line oe)
          (define old-count (- oe os))
          (define new-count (- (line-edit-new-end e) (line-edit-new-start e)))
          (loop (cdr es) (+ shift (- new-count old-count)))]
         [else #f])])))

(define (map-old-lines edits lines)
  (for/list ([l (in-list lines)]
             #:do [(define l* (old-line->new-line edits l))]
             #:when l*)
    l*))
