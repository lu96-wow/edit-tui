#lang racket

;;; edit-tui/model/doc.rkt —— 不可变 document
;;;
;;; role:
;;;   user       : 用户文件（可编辑、有历史、有 resource）
;;;   derived    : 插件拥有的派生文本（按 meta policy 编辑；无 resource / history）
;;;   projection : 宿主/插件 UI 投影（只经投影写入口改；无历史）
;;;   system     : 只读静态文档（例如 help）
;;;
;;; 数据形状：
;;;   text-track : track（行 = string），持久化分块行序列
;;;   face-track : #f（全默认）| track（行 = face vector | #f）
;;;   rev        : 任意内容 / face / 元数据变化的 CAS 版本（store 分配）
;;;   text-rev   : 文本轨变化时推进（语法 / workspace 缓存键）
;;;   face-rev   : face 轨变化时推进（渲染缓存键）
;;;   history    : snapshot 只引用 track，共享未变块。

(require (except-in racket/list range)
         racket/string
         "../core/api.rkt"
         "../../core/text/base/track.rkt"
         "text.rkt")

(provide (struct-out history)
         (struct-out doc)
         snapshot?
         make-snapshot
         snapshot-text
         snapshot-face
         snapshot-lines
         snapshot-faces
         make-doc
         make-history
         doc-text-track
         text-track-lines
         doc-face-track
         doc-lines
         doc-faces
         doc-text
         doc-line
         doc-line-length
         doc-version
         doc-content-version
         doc-face-version
         face-at
         faces-clear
         faces-set-line
         faces-set-range
         faces-set-all
         faces-apply-rows
         faces-apply-row-changes
         snapshot-of
         doc-edit-content
         doc-edit-track
         doc-edit-track-with-lines
         doc-edit-track-with-spans
         doc-set-projection-content
         doc-set-faces
         doc-with-version
         doc-with-rev
         doc-set-readonly
         doc-meta-ref
         doc-face-key
         doc-with-face-key
         doc-history-enabled?
         doc-can-undo?
         doc-can-redo?
         doc-undo
         doc-redo
         doc-history-clear
         doc-history-set-enabled)

(struct snapshot (text face) #:transparent)
(struct history (past future limit enabled?) #:transparent)
(struct doc
  (id role name
   text-track
   face-track
   rev
   text-rev
   face-rev
   history
   readonly?
   meta)
  #:transparent)

(define (make-history [limit 1000] [enabled? #t])
  (history '() '() limit (and enabled? #t)))

;;; ════════════════ track / row helpers ════════════════

(define (ensure-lines lines)
  (if (null? lines) '("") lines))

(define (lines->track lines)
  (track-of-list (ensure-lines lines)))

(define (track->string t)
  (string-join (track->list t) "\n"))

(define (normalize-face-row line row)
  (define n (string-length (or line "")))
  (cond
    [(not row) #f]
    [(vector? row)
     (if (= (vector-length row) n)
         row
         (let ([v (make-vector n #f)])
           (for ([i (in-range (min n (vector-length row)))])
             (vector-set! v i (vector-ref row i)))
           v))]
    [(list? row)
     (let ([v (make-vector n #f)])
       (for ([i (in-range (min n (length row)))])
         (vector-set! v i (list-ref row i)))
       v)]
    [else
     (if (zero? n) #f (make-vector n row))]))

(define (copy-face-row-to-len row len)
  ;; 复制旧 face row 到指定长度，不足部分填 #f；非 vector 视为全默认。
  (define v (make-vector len #f))
  (when (vector? row)
    (for ([j (in-range (min len (vector-length row)))])
      (vector-set! v j (vector-ref row j))))
  v)

(define (normalize-face-rows lines rows)
  (for/list ([line (in-list lines)] [row (in-list rows)])
    (normalize-face-row line row)))

(define (rows->face-track lines rows)
  (define rows* (normalize-face-rows lines rows))
  (if (andmap not rows*) #f (track-of-list rows*)))

(define (face-track->rows ft lines)
  (cond
    [(not ft) (make-list (length lines) #f)]
    [else
     (define n (min (length lines) (track-length ft)))
     (append (for/list ([i (in-range n)]) (track-ref ft i))
             (make-list (max 0 (- (length lines) n)) #f))]))

(define (make-snapshot lines faces)
  (snapshot (lines->track lines)
            (rows->face-track (ensure-lines lines) (or faces '()))))

(define (snapshot-lines s) (track->list (snapshot-text s)))
(define (snapshot-faces s)
  (define lines (snapshot-lines s))
  (face-track->rows (snapshot-face s) lines))

;;; ════════════════ 构造 ════════════════

(define (make-doc id role name text
                  #:faces [faces #f]
                  #:version [version 0]
                  #:history [history (make-history 1000 (eq? role 'user))]
                  #:readonly? [readonly? (eq? role 'system)]
                  #:meta [meta '()])
  (define lines (ensure-lines (if (list? text) text (lines-of text))))
  (define text-track (lines->track lines))
  (define face-track
    (cond
      [(not faces) #f]
      [(track? faces) faces]
      [else (rows->face-track lines faces)]))
  (doc id role name text-track face-track
       version version version history (and readonly? #t) meta))

;; 兼容现有调用：返回行表 / 行数 / 版本。
(define (text-track-lines t) (track->list t))
(define (doc-lines d) (text-track-lines (doc-text-track d)))
(define (doc-faces d)
  (face-track->rows (doc-face-track d) (doc-lines d)))
(define (doc-text d) (track->string (doc-text-track d)))
(define (doc-line d n)
  (define t (doc-text-track d))
  (and (exact-nonnegative-integer? n) (< n (track-length t))
       (track-ref t n)))
(define (doc-line-length d n)
  (define l (doc-line d n))
  (if l (string-length l) 0))
(define (doc-version d) (doc-rev d))
(define (doc-content-version d) (doc-text-rev d))
(define (doc-face-version d) (doc-face-rev d))

(define (face-at d line col)
  (define ft (doc-face-track d))
  (and ft
       (exact-nonnegative-integer? line)
       (exact-nonnegative-integer? col)
       (< line (track-length ft))
       (let ([row (track-ref ft line)])
         (and (vector? row)
              (< col (vector-length row))
              (vector-ref row col)))))

;;; ════════════════ face 写入（返回新 doc 值） ════════════════

(define (faces-clear d)
  (if (not (doc-face-track d))
      d
      (struct-copy doc d [face-track #f])))

(define (doc-row-at d line)
  (face-row-at-track (doc-face-track d) line))

(define (faces-set-line d line row)
  (define lines (doc-lines d))
  (cond
    [(or (not (exact-nonnegative-integer? line))
         (>= line (length lines)))
     d]
    [else
     (define line-text (list-ref lines line))
     (define r (normalize-face-row line-text row))
     (define old (doc-row-at d line))
     (cond
       [(equal? old r) d]
       [else
        (define ft
          (if (doc-face-track d)
              (track-rewrite (doc-face-track d) line (lambda (_) r))
              (let ([t (track-of-list (make-list (length lines) #f))])
                (track-rewrite t line (lambda (_) r)))))
        (define ft* (if (andmap not (track->list ft)) #f ft))
        (struct-copy doc d [face-track ft*])])]))

(define (faces-set-range d r val)
  (define lines (doc-lines d))
  (define r* (range-normalize r))
  (define l0 (point-line (range-start r*)))
  (define c0 (point-column (range-start r*)))
  (define l1 (point-line (range-end r*)))
  (define c1 (point-column (range-end r*)))
  (define lines* lines)
  (define rows
    (for/list ([old (in-list (face-track->rows (doc-face-track d) lines*))]
               [line (in-list lines*)]
               [i (in-naturals)])
      (cond
        [(< i l0) old]
        [(> i l1) old]
        [else
         (define n (string-length line))
         (define a (if (= i l0) (min c0 n) 0))
         (define b (if (= i l1) (min c1 n) n))
         (define v (copy-face-row-to-len old n))
         (for ([j (in-range a b)])
           (vector-set! v j val))
         v])))
  (define new-ft (rows->face-track lines* rows))
  (if (equal? (face-track->rows (doc-face-track d) lines*)
              (face-track->rows new-ft lines*))
      d
      (struct-copy doc d [face-track new-ft])))

(define (normalize-face-rows/padded lines rows)
  (define rowv (list->vector rows))
  (define n (length lines))
  (for/list ([i (in-range n)])
    (define line (list-ref lines i))
    (define row (and (< i (vector-length rowv)) (vector-ref rowv i)))
    (normalize-face-row line row)))

(define (faces-set-all d rows)
  (define lines (doc-lines d))
  (define rows* (normalize-face-rows/padded lines rows))
  (define old-rows (face-track->rows (doc-face-track d) lines))
  (if (equal? old-rows rows*)
      d
      (struct-copy doc d [face-track (if (andmap not rows*) #f (track-of-list rows*))])))

;; face-result 写回：只重写与当前 doc face track 不同的行，保持其它行结构共享。
(define (faces-apply-rows d rows)
  (define lines (doc-lines d))
  (define n (length lines))
  (define incoming (normalize-face-rows/padded lines rows))
  (cond
    [(andmap not incoming)
     (if (not (doc-face-track d))
         d
         (struct-copy doc d [face-track #f]))]
    [else
     (define old-ft (doc-face-track d))
     (cond
       [(or (not old-ft) (not (= (track-length old-ft) n)))
        (struct-copy doc d [face-track (track-of-list incoming)])]
       [else
        (define changed
          (for/list ([i (in-range n)]
                     #:when (not (equal? (track-ref old-ft i)
                                         (list-ref incoming i))))
            i))
        (cond
          [(null? changed) d]
          [else
           (define ft*
             (for/fold ([ft old-ft]) ([i (in-list changed)])
               (define row (list-ref incoming i))
               (track-rewrite ft i (lambda (_) row))))
           (struct-copy doc d [face-track ft*])])])]))

;; face-result delta 写回：changes = ((line . row) ...)，只碰这些行；
;; 不再遍历全文/全字符做 diff。
(define (apply-face-row-change ft p)
  (define ln (car p))
  (define row (cdr p))
  (if (equal? (track-ref ft ln) row)
      ft
      (track-rewrite ft ln (lambda (_) row))))

(define (face-row-change-has-face? p)
  (define row (cdr p))
  (and row (for/or ([x row]) x) #t))

(define (faces-apply-row-changes d changes)
  (define n (track-length (doc-text-track d)))
  (define normalized
    (for/list ([ch (in-list changes)]
               #:when (and (pair? ch)
                           (exact-nonnegative-integer? (car ch))
                           (< (car ch) n)))
      (define ln (car ch))
      (define line (or (doc-line d ln) ""))
      (cons ln (normalize-face-row line (cdr ch)))))
  (cond
    [(null? normalized) d]
    [else
     (define any-face?
       (for/or ([p (in-list normalized)]) (face-row-change-has-face? p)))
     (define old-ft (doc-face-track d))
     (cond
       [(not old-ft)
        (if (not any-face?)
            d
            (let ([base (track-of-list (make-list n #f))])
              (define ft*
                (for/fold ([ft base]) ([p (in-list normalized)])
                  (apply-face-row-change ft p)))
              (struct-copy doc d [face-track ft*])))]
       [(not (= (track-length old-ft) n))
        (struct-copy doc d
                     [face-track
                      (track-of-list
                       (for/list ([i (in-range n)])
                         (define p (assq i normalized))
                         (if p (cdr p) #f)))])]
       [else
        (define ft*
          (for/fold ([ft old-ft]) ([p (in-list normalized)])
            (apply-face-row-change ft p)))
        (if (eq? ft* old-ft)
            d
            (struct-copy doc d [face-track ft*]))])]))

(define (snapshot-of d)
  (snapshot (doc-text-track d) (doc-face-track d)))

;;; ════════════════ 文本编辑 ════════════════

(define (common-prefix+suffix old-lines new-lines)
  (define ov (list->vector old-lines))
  (define nv (list->vector new-lines))
  (define ol (vector-length ov))
  (define nl (vector-length nv))
  (define max-p (min ol nl))
  (define p
    (let loop ([i 0])
      (cond [(>= i max-p) i]
            [(equal? (vector-ref ov i) (vector-ref nv i)) (loop (add1 i))]
            [else i])))
  (define max-s (- max-p p))
  (define s
    (let loop ([i 0])
      (cond [(>= i max-s) i]
            [(equal? (vector-ref ov (- ol 1 i))
                     (vector-ref nv (- nl 1 i)))
             (loop (add1 i))]
            [else i])))
  (values p s ol nl))

(define (faces-after-text-change old-face-track old-lines new-lines)
  (cond
    [(not old-face-track) #f]
    [else
     (define-values (p s ol nl) (common-prefix+suffix old-lines new-lines))
     (define prefix (track-take old-face-track p))
     (define middle (track-of-list (make-list (max 0 (- nl p s)) #f)))
     (define suffix (track-take (track-drop old-face-track (- ol s)) s))
     (define ft (track-append (track-append prefix middle) suffix))
     (if (andmap not (track->list ft)) #f ft)]))

;;; ════════════════ face track 随文本编辑搬运（保留未改字符的 face） ════════════════

(define (face-row-all-default? row)
  (or (not row)
      (not (vector? row))
      (for/and ([v (in-vector row)]) (not v))))

(define (face-row-or-default row len)
  (if (face-row-all-default? row)
      #f
      (let ([v (make-vector len #f)])
        (for ([i (in-range (min len (vector-length row)))])
          (vector-set! v i (vector-ref row i)))
        (if (for/and ([x (in-vector v)]) (not x)) #f v))))

(define (copy-face-segment! dst dst-start src src-start len)
  (when (and (vector? dst) (vector? src) (> len 0))
    (for ([i (in-range len)])
      (define j (+ src-start i))
      (when (< j (vector-length src))
        (vector-set! dst (+ dst-start i) (vector-ref src j))))))

(define (face-row-at-track ft i)
  (and ft
       (exact-nonnegative-integer? i)
       (< i (track-length ft))
       (track-ref ft i)))

(define (face-rows-default len)
  (if (zero? len) #f (make-vector len #f)))

;; 把单次 span 施加到 face track：区间内新字符默认 #f，边界外保留旧 face。
(define (apply-face-span ft old-lines a b text)
  (cond
    [(not ft) #f]
    [else
     (define pa (offset->point old-lines a))
     (define pb (offset->point old-lines b))
     (define l0 (point-line pa))
     (define c0 (point-column pa))
     (define l1 (point-line pb))
     (define c1 (point-column pb))
     (define start-row (face-row-at-track ft l0))
     (define end-row (face-row-at-track ft l1))
     (define old-end-len
       (let ([l (and (< l1 (length old-lines)) (list-ref old-lines l1))])
         (if l (string-length l) 0)))
     (define end-len
       (if (vector? end-row) (vector-length end-row) old-end-len))
     (define suffix-len (max 0 (- end-len c1)))
     (define parts (lines-of text))
     (define n (length parts))
     (define new-rows
       (cond
         [(= n 1)
          (define part (car parts))
          (define len (+ c0 (string-length part) suffix-len))
          (define v (make-vector len #f))
          (copy-face-segment! v 0 start-row 0 c0)
          (copy-face-segment! v (+ c0 (string-length part)) end-row c1 suffix-len)
          (list (if (face-row-all-default? v) #f v))]
         [else
          (define chars (list->vector parts))
          (define rows
            (for/list ([i (in-range n)])
              (define part (vector-ref chars i))
              (define plen (string-length part))
              (cond
                [(= i 0)
                 (define v (make-vector (+ c0 plen) #f))
                 (copy-face-segment! v 0 start-row 0 c0)
                 (if (face-row-all-default? v) #f v)]
                [(= i (sub1 n))
                 (define v (make-vector (+ plen suffix-len) #f))
                 (copy-face-segment! v plen end-row c1 suffix-len)
                 (if (face-row-all-default? v) #f v)]
                [else
                 (face-rows-default plen)])))
          rows]))
     (track-splice ft l0 (add1 l1) new-rows)]))

(define (apply-spans-to-face-track ft old-lines spans)
  ;; spans : 已排序且不重叠的 (a b text mode)，旧坐标；倒序施加保持旧坐标有效。
  (if (not ft)
      #f
      (for/fold ([track ft]) ([sp (in-list (reverse spans))])
        (apply-face-span track old-lines (car sp) (cadr sp) (caddr sp)))))

(define (doc-edit-with-track/lines d new-text-track old-lines new-lines
                                    #:spans [spans #f])
  (define old-text-track (doc-text-track d))
  (cond
    [(eq? old-text-track new-text-track) d]
    [else
     (define new-face-track
       (if spans
           (apply-spans-to-face-track (doc-face-track d) old-lines spans)
           (faces-after-text-change (doc-face-track d) old-lines new-lines)))
     (define h (doc-history d))
     (define h*
       (cond
         [(not (doc-history-enabled? d)) h]
         [(and (history-enabled? h)
               (eq? (doc-role d) 'user))
          (history (cons (snapshot-of d) (history-past h))
                   '()
                   (history-limit h)
                   (history-enabled? h))]
         [else h]))
     (struct-copy doc d
                  [text-track new-text-track]
                  [face-track new-face-track]
                  [history h*])]))

(define (doc-edit-with-track d new-text-track)
  (doc-edit-with-track/lines d new-text-track
                             (track->list (doc-text-track d))
                             (track->list new-text-track)))

(define (doc-edit-track d new-text-track)
  (doc-edit-with-track d new-text-track))

(define (doc-edit-track-with-lines d new-text-track old-lines new-lines)
  (doc-edit-with-track/lines d new-text-track old-lines new-lines))

(define (doc-edit-track-with-spans d new-text-track old-lines new-lines spans)
  (doc-edit-with-track/lines d new-text-track old-lines new-lines #:spans spans))

;; 兼容旧调用：提交新行表；内部换成 track。
(define (doc-edit-content d new-lines)
  (doc-edit-with-track d (lines->track new-lines)))

;; 投影/派生内容写：不记用户历史；内容完全一致时返回原 doc。
(define (doc-set-projection-content d lines faces)
  (define lines* (ensure-lines lines))
  (define old-lines (doc-lines d))
  (define old-rows (face-track->rows (doc-face-track d) old-lines))
  (define new-rows
    (if faces
        (normalize-face-rows lines* faces)
        (make-list (length lines*) #f)))
  (cond
    [(and (equal? old-lines lines*) (equal? old-rows new-rows)) d]
    [else
     (struct-copy doc d
                  [text-track (lines->track lines*)]
                  [face-track (if (andmap not new-rows)
                                  #f
                                  (track-of-list new-rows))])]))

(define (doc-set-faces d faces)
  (faces-set-all d faces))

(define (doc-with-version d v)
  (struct-copy doc d [rev v]))

(define (doc-with-rev d rev text-rev face-rev)
  (struct-copy doc d [rev rev] [text-rev text-rev] [face-rev face-rev]))

(define (doc-set-readonly d flag)
  (if (eq? (and (doc-readonly? d) #t) (and flag #t))
      d
      (struct-copy doc d [readonly? (and flag #t)])))

(define (doc-meta-ref d key [default #f])
  (cond
    [(assq key (doc-meta d)) => cdr]
    [else default]))

;; 当前 face-track 对应的纯版本键：(text-version focus) | #f。
;; 放在 doc meta 中，使“face 对应当前哪个版本”成为世界状态本身；
;; 插件直接读这个版本键，不需要自己的 applied-token 回执。
(define (doc-face-key d) (doc-meta-ref d 'face-key #f))
(define (doc-with-face-key d key)
  (define old (doc-meta d))
  (define rest (for/list ([kv (in-list old)]
                          #:unless (and (pair? kv) (eq? (car kv) 'face-key)))
                 kv))
  (define new (if key (cons (cons 'face-key key) rest) rest))
  (if (equal? old new)
      d
      (struct-copy doc d [meta new])))

(define (doc-history-enabled? d)
  (and (history-enabled? (doc-history d)) #t))

(define (doc-can-undo? d)
  (define h (doc-history d))
  (and (history-enabled? h) (pair? (history-past h))))

(define (doc-can-redo? d)
  (define h (doc-history d))
  (and (history-enabled? h) (pair? (history-future h))))

(define (snapshot->doc d snap)
  (struct-copy doc d
               [text-track (snapshot-text snap)]
               [face-track (snapshot-face snap)]))

(define (doc-undo d)
  (define h (doc-history d))
  (cond
    [(not (doc-can-undo? d)) (values d #f)]
    [else
     (define past (history-past h))
     (define cur (snapshot-of d))
     (define d* (snapshot->doc d (car past)))
     (define h* (history (cdr past) (cons cur (history-future h))
                         (history-limit h) (history-enabled? h)))
     (values (struct-copy doc d* [history h*]) #t)]))

(define (doc-redo d)
  (define h (doc-history d))
  (cond
    [(not (doc-can-redo? d)) (values d #f)]
    [else
     (define future (history-future h))
     (define cur (snapshot-of d))
     (define d* (snapshot->doc d (car future)))
     (define h* (history (cons cur (history-past h)) (cdr future)
                         (history-limit h) (history-enabled? h)))
     (values (struct-copy doc d* [history h*]) #t)]))

(define (doc-history-clear d)
  (define h (doc-history d))
  (if (and (null? (history-past h)) (null? (history-future h)))
      d
      (struct-copy doc d [history (history '() '()
                                          (history-limit h)
                                          (history-enabled? h))])))

(define (doc-history-set-enabled d on?)
  (struct-copy doc d
               [history (struct-copy history (doc-history d)
                                     [enabled? (and on? #t)])]))
