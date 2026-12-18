#lang racket

;;; edit-tui/lang/shared/bracket.rkt —— 通用括号深度 / 配对（纯）
;;;
;;; 不依赖具体语言 lexer：用一个轻量通用扫描器处理 C 风格注释（//、/* */）
;;; 与字符串 / 字符 / 反引号字面量（含反斜杠转义与行尾续行）。字符串和注释
;;; 内部的括号不改变括号栈，也不产生配对，但仍在当前括号深度背景里。
;;;
;;; 产出与 Racket bracket 相同的语义 role：
;;;   bracket-depth-N          括号内普通内容（背景）
;;;   bracket-depth-N-bracket  括号字符本身（背景 + 提亮前景）
;;;   bracket-depth-N-match    光标括号及其配对括号（更亮前景 + 加粗）
;;;
;;; 支持按行增量更新：generic-bracket-edit*/lines 按 line-edit 只重扫脏行，
;;; 直到词法状态和括号栈都收敛。

(provide (struct-out generic-lex-state)
         (struct-out generic-bracket-state)
         generic-bracket-open-lines
         generic-bracket-edit*/lines
         generic-bracket-pair-map
         generic-bracket-pair-map/lines
         generic-bracket-pair-map/roles
         generic-bracket-find-pair
         generic-bracket-stack-after-lines
         generic-bracket-role-at
         generic-bracket-position-at-focus
         generic-bracket-match-roles
         generic-bracket-role?
         generic-bracket-char-role?
         generic-bracket-match-role-of
         generic-bracket-glyph-bg-role
         generic-bracket-color-count)

(require racket/list
         "edit.rkt")

(define generic-bracket-color-count 8)

(define depth-role-table
  (for/vector ([i (in-range generic-bracket-color-count)])
    (string->symbol (format "bracket-depth-~a" i))))
(define bracket-role-table
  (for/vector ([i (in-range generic-bracket-color-count)])
    (string->symbol (format "bracket-depth-~a-bracket" i))))
(define match-role-table
  (for/vector ([i (in-range generic-bracket-color-count)])
    (string->symbol (format "bracket-depth-~a-match" i))))

(define glyph-bg-role-table
  (for*/hash ([i (in-range generic-bracket-color-count)]
              [r (in-list (list (vector-ref bracket-role-table i)
                                (vector-ref match-role-table i)))])
    (values r (vector-ref depth-role-table i))))
(define bracket-role->match-table
  (for/hash ([i (in-range generic-bracket-color-count)])
    (values (vector-ref bracket-role-table i)
            (vector-ref match-role-table i))))

(define (depth-index level) (modulo (max 0 level) generic-bracket-color-count))
(define (bracket-depth-role level) (vector-ref depth-role-table (depth-index level)))
(define (bracket-bracket-role level) (vector-ref bracket-role-table (depth-index level)))

(define (generic-bracket-role? role)
  (and role
       (let ([s (symbol->string role)])
         (and (string-prefix? s "bracket-depth-") #t))))

(define (generic-bracket-char-role? role)
  (and role (hash-has-key? bracket-role->match-table role) #t))

(define (generic-bracket-match-role-of role)
  (and role (hash-ref bracket-role->match-table role #f)))

(define (generic-bracket-glyph-bg-role role)
  (and role (hash-ref glyph-bg-role-table role #f)))

(define (open-bracket? ch)
  (and (char? ch) (memv ch '(#\( #\[ #\{)) #t))

(define (close-bracket? ch)
  (and (char? ch) (memv ch '(#\) #\] #\})) #t))

(define (matching-close open)
  (case open
    [(#\() #\)]
    [(#\[) #\]]
    [(#\{) #\}]
    [else #f]))

(define (matching-open close)
  (case close
    [(#\)) #\(]
    [(#\]) #\[]
    [(#\}) #\{]
    [else #f]))

(define (bracket-pair? open close)
  (eqv? (matching-close open) close))

(define (paint! roles a b level)
  (when (and (>= level 0) (< a b))
    (define role (bracket-depth-role level))
    (define n (vector-length roles))
    (for ([i (in-range a (min b n))])
      (vector-set! roles i role))))

(define (paint-bracket! roles i level)
  (when (and (>= level 0) (< i (vector-length roles)))
    (vector-set! roles i (bracket-bracket-role level))))

(define (content-level stack) (sub1 (length stack)))

;;; ════════════════ 通用行扫描 ════════════════

;; quote : #f | #\" | #\' | #\`
;; block? : 是否位于 /* ... */ 块注释中。
(struct generic-lex-state (block? quote) #:transparent)
(define empty-generic-lex-state (generic-lex-state #f #f))

(struct generic-bracket-state
  (lex-out-states     ; vector line -> generic-lex-state
   bracket-out-states ; vector line -> 括号栈
   bracket-roles)     ; vector line -> (vector role|#f)
  #:transparent)

(define quote-char? (λ (c) (memv c '(#\" #\' #\`))))

;; → (values lex-state' stack' roles)
(define (scan-generic-line line state stack)
  (define n (string-length line))
  (define roles (make-vector n #f))
  (define out-quote (box (generic-lex-state-quote state)))
  (define (active-quote) (unbox out-quote))
  (define (set-quote! q) (set-box! out-quote q))
  (define (paint-content! a b st) (paint! roles a b (content-level st)))
  (let loop ([i 0]
             [block? (generic-lex-state-block? state)]
             [st stack])
    (cond
      [(>= i n)
       ;; 普通字符串在行尾结束；只有行尾反斜杠才把引号状态带到下一行。
       (define continued?
         (and (active-quote) (positive? n) (char=? (string-ref line (sub1 n)) #\\)))
       (define q* (and continued? (active-quote)))
       (values (generic-lex-state block? q*)
               st
               roles)]
      [block?
       (cond
         [(and (< (add1 i) n)
               (char=? (string-ref line i) #\*)
               (char=? (string-ref line (add1 i)) #\/))
          (paint-content! i (+ i 2) st)
          (loop (+ i 2) #f st)]
         [else
          (paint-content! i (add1 i) st)
          (loop (add1 i) #t st)])]
      [(active-quote)
       (define q (active-quote))
       (define c (string-ref line i))
       (cond
         [(and (char=? c #\\) (< (add1 i) n))
          (paint-content! i (+ i 2) st)
          (loop (+ i 2) #f st)]
         [(char=? c q)
          (paint-content! i (add1 i) st)
          (set-quote! #f)
          (loop (add1 i) #f st)]
         [else
          (paint-content! i (add1 i) st)
          (loop (add1 i) #f st)])]
      [else
       (define c (string-ref line i))
       (cond
         ;; 行注释 / 块注释。
         [(and (char=? c #\/) (< (add1 i) n)
               (char=? (string-ref line (add1 i)) #\/))
          (paint-content! i n st)
          (loop n #f st)]
         [(and (char=? c #\/) (< (add1 i) n)
               (char=? (string-ref line (add1 i)) #\*))
          (paint-content! i (+ i 2) st)
          (loop (+ i 2) #t st)]
         [(quote-char? c)
          (paint-content! i (add1 i) st)
          (set-quote! c)
          (loop (add1 i) #f st)]
         [(open-bracket? c)
          (paint-bracket! roles i (length st))
          (loop (add1 i) #f (cons c st))]
         [(close-bracket? c)
          (define st* (if (and (pair? st) (bracket-pair? (car st) c))
                          (cdr st)
                          st))
          (paint-bracket! roles i (length st*))
          (loop (add1 i) #f st*)]
         [else
          (paint-content! i (add1 i) st)
          (loop (add1 i) #f st)])])))

(define (generic-bracket-open-lines lines)
  (let loop ([lines lines]
             [lex empty-generic-lex-state]
             [stack '()]
             [lex-outs '()]
             [stack-outs '()]
             [roles '()])
    (cond
      [(null? lines)
       (generic-bracket-state (list->vector (reverse lex-outs))
                              (list->vector (reverse stack-outs))
                              (list->vector (reverse roles)))]
      [else
       (define-values (lex* stack* line-roles)
         (scan-generic-line (car lines) lex stack))
       (loop (cdr lines) lex* stack*
             (cons lex* lex-outs)
             (cons stack* stack-outs)
             (cons line-roles roles))])))

(define (generic-bracket-edit*/lines cache lines edits)
  (if (null? edits)
      (values cache '())
      (let* ([linev (if (vector? lines) lines (list->vector lines))]
             [n (vector-length linev)]
             [old-lex (generic-bracket-state-lex-out-states cache)]
             [old-stack (generic-bracket-state-bracket-out-states cache)]
             [old-roles (generic-bracket-state-bracket-roles cache)])
        (define-values (lex0 stack0 roles0)
          (for/fold ([lex old-lex] [st old-stack] [rs old-roles])
                    ([sp (in-list (edit-spans edits))])
            (define count (max 0 (- (cadddr sp) (caddr sp))))
            (values (splice-vector-preserve lex (car sp) (cadr sp) count)
                    (splice-vector-preserve st (car sp) (cadr sp) count)
                    (splice-vector-preserve rs (car sp) (cadr sp) count))))
        (if (or (not (= (vector-length lex0) n))
                (not (= (vector-length stack0) n))
                (not (= (vector-length roles0) n)))
            (values (generic-bracket-open-lines
                     (if (vector? lines) (vector->list lines) lines))
                    'all)
            (let ([dirty (edits->dirty-lines edits n)])
              (if (null? dirty)
                  (values (generic-bracket-state lex0 stack0 roles0) '())
                  (edit-dirty linev n lex0 stack0 roles0 dirty)))))))

(define (edit-dirty lines n lex* stack* roles* dirty)
  (define start (car dirty))
  (define last-dirty (last dirty))
  (let loop ([ln start]
             [incoming (if (and (> start 0)
                                (< (sub1 start) (vector-length lex*)))
                           (vector-ref lex* (sub1 start))
                           empty-generic-lex-state)]
             [incoming-stack (if (and (> start 0)
                                      (< (sub1 start) (vector-length stack*)))
                                 (vector-ref stack* (sub1 start))
                                 '())]
             [touched '()])
    (cond
      [(>= ln n)
       (values (generic-bracket-state lex* stack* roles*)
               (reverse touched))]
      [else
       (define line (vector-ref lines ln))
       (define-values (lex-out stack-out line-roles)
         (scan-generic-line line incoming incoming-stack))
       (define old-lex (vector-ref lex* ln))
       (define old-stack (vector-ref stack* ln))
       (define changed? (not (and (equal? lex-out old-lex)
                                  (equal? stack-out old-stack))))
       (vector-set! lex* ln lex-out)
       (vector-set! stack* ln stack-out)
       (vector-set! roles* ln line-roles)
       (if (and (>= ln last-dirty) (not changed?))
           (values (generic-bracket-state lex* stack* roles*)
                   (reverse (cons ln touched)))
           (loop (add1 ln) lex-out stack-out (cons ln touched)))])))

;;; ════════════════ 配对表 / 光标配对 ════════════════

;; 已扫描 roles -> 严格配对表 (line . col) -> (line . col)。
(define (roles->pair-map lines roles-vec)
  (define pairs (make-hash))
  (define stack '()) ; (listof (cons (cons line col) open-char))
  (for ([line (in-list lines)]
        [ln (in-naturals)])
    (define line-roles
      (and (< ln (vector-length roles-vec)) (vector-ref roles-vec ln)))
    (when line-roles
      (for ([col (in-range (string-length line))])
        (define role (and (< col (vector-length line-roles))
                          (vector-ref line-roles col)))
        (when (generic-bracket-char-role? role)
          (define ch (string-ref line col))
          (cond
            [(open-bracket? ch)
             (set! stack (cons (cons (cons ln col) ch) stack))]
            [(close-bracket? ch)
             (when (and (pair? stack) (bracket-pair? (cdar stack) ch))
               (define open-pos (caar stack))
               (define close-pos (cons ln col))
               (set! stack (cdr stack))
               (hash-set! pairs open-pos close-pos)
               (hash-set! pairs close-pos open-pos))])))))
  pairs)

(define (generic-bracket-pair-map/lines lines)
  (define state (generic-bracket-open-lines lines))
  (roles->pair-map lines (generic-bracket-state-bracket-roles state)))


;; 只有针对 bpos 的配对查找：不构建全文件 pair map。
;; open focus 向后扫到配对 close；close focus 从文首扫到 focus 并维护栈。
(define bracket-char-rx #rx"[]()[{}]")

(define (line-bracket-positions line roles)
  (define n (min (string-length line) (vector-length roles)))
  (for/list ([r (in-list (regexp-match-positions* bracket-char-rx line))]
             #:do [(define c (car r))]
             #:when (and (< c n)
                         (generic-bracket-char-role? (vector-ref roles c))))
    c))

(define (generic-bracket-find-pair lines roles-vec focus)
  (define bpos (generic-bracket-position-at-focus roles-vec focus))
  (cond
    [(not bpos) #f]
    [else
     (define linev (if (vector? lines) lines (list->vector lines)))
     (define n (vector-length linev))
     (define ln (car bpos))
     (define col (cdr bpos))
     (cond
       [(>= ln n) #f]
       [else
        (define line (vector-ref linev ln))
        (cond
          [(>= col (string-length line)) #f]
          [else
           (define ch (string-ref line col))
           (define roles-line
             (and (< ln (vector-length roles-vec)) (vector-ref roles-vec ln)))
           (cond
             [(or (not roles-line)
                  (not (and (< col (vector-length roles-line))
                            (generic-bracket-char-role? (vector-ref roles-line col)))))
              #f]
             [(open-bracket? ch)
              ;; 从 focus 后开始向前找配对 close
              (let loop-lines ([l ln] [start-col (add1 col)] [stack (list ch)])
                (cond
                  [(>= l n) #f]
                  [else
                   (define line* (vector-ref linev l))
                   (define rl (and (< l (vector-length roles-vec))
                                   (vector-ref roles-vec l)))
                   (define positions (if rl (line-bracket-positions line* rl) '()))
                   (define res
                     (let loop-pos ([ps positions] [st stack] [found #f])
                       (cond
                         [(or found (null? ps)) (cons st found)]
                         [else
                          (define c (car ps))
                          (cond
                            [(and (= l ln) (<= c col))
                             (loop-pos (cdr ps) st #f)]
                            [else
                             (define chr (string-ref line* c))
                             (cond
                               [(open-bracket? chr)
                                (loop-pos (cdr ps) (cons chr st) #f)]
                               [(close-bracket? chr)
                                (cond
                                  [(and (pair? st) (bracket-pair? (car st) chr))
                                   (define st* (cdr st))
                                   (if (null? st*)
                                       (cons st (cons l c))
                                       (loop-pos (cdr ps) st* #f))]
                                  [else (loop-pos (cdr ps) st #f)])]
                               [else (loop-pos (cdr ps) st #f)])])])))
                   (define st* (car res))
                   (define found (cdr res))
                   (if found found (loop-lines (add1 l) 0 st*))]))]
             [(close-bracket? ch)
              ;; 从文首扫到 focus；严格栈匹配
              (let loop-lines ([l 0] [stack '()])
                (cond
                  [(> l ln) #f]
                  [else
                   (define line* (vector-ref linev l))
                   (define rl (and (< l (vector-length roles-vec))
                                   (vector-ref roles-vec l)))
                   (define positions (if rl (line-bracket-positions line* rl) '()))
                   (define res
                     (let loop-pos ([ps positions] [st stack])
                       (cond
                         [(null? ps)
                          (if (= l ln) (cons st #f) (cons st 'next-line))]
                         [else
                          (define c (car ps))
                          (cond
                            [(and (= l ln) (> c col))
                             (cons st #f)]
                            [else
                             (define pos (cons l c))
                             (define chr (string-ref line* c))
                             (cond
                               [(open-bracket? chr)
                                (loop-pos (cdr ps) (cons (cons pos chr) st))]
                               [(close-bracket? chr)
                                (define matched?
                                  (and (pair? st) (bracket-pair? (cdar st) chr)))
                                (define st* (if matched? (cdr st) st))
                                (cond
                                  [(and (= l ln) (= c col))
                                   (cons st (and matched? (caar st)))]
                                  [else (loop-pos (cdr ps) st*)])]
                               [else (loop-pos (cdr ps) st)])])])))
                   (define st* (car res))
                   (define found (cdr res))
                   (cond
                     [(equal? found 'next-line) (loop-lines (add1 l) st*)]
                     [else found])]))]
             [else #f])])])]))

(define (generic-bracket-pair-map/roles lines roles-vec)
  (roles->pair-map lines roles-vec))

(define (generic-bracket-pair-map text)
  (generic-bracket-pair-map/lines (split-lines text)))

;; 扫描若干行后的括号栈（按顺序扫描，字符串 / 注释内括号不计入）。
(define (generic-bracket-stack-after-lines lines)
  (define state (generic-bracket-open-lines lines))
  (define st (generic-bracket-state-bracket-out-states state))
  (if (zero? (vector-length st))
      '()
      (vector-ref st (sub1 (vector-length st)))))

(define (generic-bracket-role-at roles line col)
  (cond
    [(or (not (exact-nonnegative-integer? line))
         (>= line (vector-length roles))
         (not (exact-nonnegative-integer? col)))
     #f]
    [else
     (define line-roles (vector-ref roles line))
     (and (< col (vector-length line-roles))
          (vector-ref line-roles col))]))

;; focus = (cons line col) | #f
(define (generic-bracket-position-at-focus roles focus)
  (and focus
       (let ([line (car focus)] [col (cdr focus)])
         (cond
           [(generic-bracket-char-role? (generic-bracket-role-at roles line col))
            (cons line col)]
           [(and (> col 0)
                 (generic-bracket-char-role?
                  (generic-bracket-role-at roles line (sub1 col))))
            (cons line (sub1 col))]
           [else #f]))))

;; positions : (listof (cons line col)) -> hash (line . col) -> match role
(define (generic-bracket-match-roles roles positions)
  (and positions
       (for/fold ([h (hash)]) ([pos (in-list positions)])
         (define role (generic-bracket-role-at roles (car pos) (cdr pos)))
         (define match (and (generic-bracket-char-role? role)
                            (generic-bracket-match-role-of role)))
         (if match (hash-set h pos match) h))))
