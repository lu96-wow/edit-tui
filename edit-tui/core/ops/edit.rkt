#lang racket

;;; edit-tui/ops/edit.rkt —— 纯编辑 / view 操作（raw，不跑 hook）
;;;
;;; 所有函数接收 world，返回 (values world' changes) 或 (values world' '())。
;;; changes 是 core change 列表（old 坐标，before/after 都指向新旧文本区间）。

(require (except-in racket/list range)
         racket/match
         "../api.rkt"
         "../../../core/api/track.rkt"
         "../model/text.rkt"
         "../model/doc.rkt"
         "../model/view.rkt"
         "../model/store.rkt"
         "../model/world.rkt"
         "../model/query.rkt")

(provide world-raw-view-action!
         world-raw-insert!
         world-raw-paste!
         world-raw-backspace!
         world-raw-delete!
         world-raw-kill-line!
         world-raw-replace-range!
         world-raw-replace-lines!
         world-raw-replace-text!
         world-raw-move!
         world-raw-set-point!
         world-raw-select!
         world-raw-scroll!
         world-raw-ensure!
         world-raw-undo!
         world-raw-redo!
         world-single-undo-step!
         text-diff-changes)

(define (text-diff-changes old-lines new-lines)
  (define a (string-of old-lines))
  (define b (string-of new-lines))
  (define n (min (string-length a) (string-length b)))
  (define cp
    (let loop ([i 0])
      (cond [(>= i n) i]
            [(char=? (string-ref a i) (string-ref b i)) (loop (add1 i))]
            [else i])))
  (define maxs (- (min (string-length a) (string-length b)) cp))
  (define cs
    (let loop ([i 0])
      (cond [(>= i maxs) i]
            [(char=? (string-ref a (- (string-length a) 1 i))
                     (string-ref b (- (string-length b) 1 i)))
             (loop (add1 i))]
            [else i])))
  (define old-end (- (string-length a) cs))
  (define new-end (- (string-length b) cs))
  (cond
    [(and (= cp old-end) (= cp new-end)) '()]
    [else
     (list (change (range (offset->point old-lines cp)
                          (offset->point old-lines old-end))
                   (range (offset->point new-lines cp)
                          (offset->point new-lines new-end))))]))

(define (editable-text? doc)
  (and (not (doc-readonly? doc))
       (case (doc-role doc)
         [(user) #t]
         [(derived) (eq? (doc-meta-ref doc 'policy 'intent) 'intent)]
         [else #f])))

(define (history-editable? doc)
  (and (not (doc-readonly? doc)) (eq? (doc-role doc) 'user)))

;; 根据 selections 计算 spans：list of (list old-start old-end new-text caret-mode)
;; caret-mode : 'after-end | 'after-start
(define (typing-spans lines sels text)
  (define nss (selections-normalize (clamp-selections lines sels)))
  (for/list ([s (in-list (selections-items nss))])
    (define-values (a b) (selection-range s))
    (define oa (point->offset lines a))
    (define ob (point->offset lines b))
    (list oa ob text 'after-end)))

(define (backspace-spans lines sels)
  (define nss (selections-normalize (clamp-selections lines sels)))
  (for/list ([s (in-list (selections-items nss))])
    (define-values (a b) (selection-range s))
    (define oa (point->offset lines a))
    (define ob (point->offset lines b))
    (cond
      [(< oa ob) (list oa ob "" 'after-start)]
      [else
       (define prev (if (positive? oa) (offset->point lines (sub1 oa)) a))
       (define pa (point->offset lines prev))
       (if (= pa oa) #f (list pa oa "" 'after-start))])))

(define (delete-spans lines sels)
  (define nss (selections-normalize (clamp-selections lines sels)))
  (define total (string-length (string-of lines)))
  (for/list ([s (in-list (selections-items nss))])
    (define-values (a b) (selection-range s))
    (define oa (point->offset lines a))
    (define ob (point->offset lines b))
    (cond
      [(< oa ob) (list oa ob "" 'after-start)]
      [else
       (define next (if (< ob total) (offset->point lines (add1 ob)) b))
       (define nb (point->offset lines next))
       (if (= nb ob) #f (list ob nb "" 'after-start))])))

;; 直接按旧行表 + spans 生成新行表，避免对整篇字符串做 string-split。
(define (apply-spans-to-lines lines clean)
  (define oldv (list->vector lines))
  (define n (vector-length oldv))
  (define (copy-chunk li ci pa-line pa-col buf out)
    ;; 把旧光标 (li,ci) 到 pa 之间的内容复制到 buf / 已输出行。
    (let loop ([li li] [ci ci] [buf buf] [out out])
      (cond
        [(< li pa-line)
         (define line (vector-ref oldv li))
         (define buf* (string-append buf (substring line ci)))
         (loop (add1 li) 0 "" (cons buf* out))]
        [else
         (define line (if (< li n) (vector-ref oldv li) ""))
         (define c (min pa-col (string-length line)))
         (values li c (string-append buf (substring line ci c)) out)])))
  (define-values (li ci buf out)
    (for/fold ([li 0] [ci 0] [buf ""] [out '()])
              ([sp (in-list clean)])
      (match-define (list a b text _mode) sp)
      (define pa (offset->point lines a))
      (define pb (offset->point lines b))
      (define-values (li1 ci1 buf1 out1)
        (copy-chunk li ci (point-line pa) (point-column pa) buf out))
      ;; 插入 text（可能含换行）：按换行拆成输出行。
      (define parts
        (let ([raw (string-split text "\n" #:trim? #f)])
          (if (null? raw) '("") raw)))
      (define-values (buf2 out2)
        (for/fold ([b (string-append buf1 (car parts))] [o out1])
                  ([seg (in-list (cdr parts))])
          (values seg (cons b o))))
      ;; 跳过被替换的旧区间，保留当前 buf（跨行替换会合并行）。
      (define-values (li2 ci2)
        (cond
          [(< li1 (point-line pb)) (values (point-line pb) (point-column pb))]
          [else (values li1 (point-column pb))]))
      (values li2 ci2 buf2 out2)))
  ;; 收尾：复制旧光标之后的内容。
  (define tail
    (cond
      [(< li n)
       (define line (vector-ref oldv li))
       (define c (min ci (string-length line)))
       (cons (string-append buf (substring line c))
             (for/list ([i (in-range (add1 li) n)]) (vector-ref oldv i)))]
      [else
       ;; 光标已到末尾（常见于文末删除/插入）：最后一行可能为空。
       (list buf)]))
  (define out-lines (append (reverse out) tail))
  (if (null? out-lines) '("") out-lines))

(define (clean-spans spans)
  (define real (filter values spans))
  (define sorted (sort real < #:key car))
  (define-values (clean _last-end)
    (for/fold ([acc '()] [last-end -1]) ([sp (in-list sorted)])
      (match-define (list a b text mode) sp)
      (cond
        [(< a last-end) (values acc last-end)]
        [(and (= a b) (string=? text "")) (values acc last-end)]
        [else (values (append acc (list sp)) b)])))
  clean)

;; 应用 spans -> (values new-lines changes new-selections)
(define (apply-spans lines spans)
  (define clean (clean-spans spans))
  (define new-lines (apply-spans-to-lines lines clean))
  (define-values (changes carets _delta)
    (for/fold ([acc-ch '()] [cs '()] [delta 0])
              ([sp (in-list clean)])
      (match-define (list a b text mode) sp)
      (define newlen (string-length text))
      (define after-start (+ a delta))
      (define after-end (+ after-start newlen))
      (define one-ch
        (if (and (= a b) (zero? newlen))
            '()
            (list (change (range (offset->point lines a)
                                 (offset->point lines b))
                          (range (offset->point new-lines after-start)
                                 (offset->point new-lines after-end))))))
      (define caret-off (if (eq? mode 'after-end) after-end after-start))
      (define caret-pt (offset->point new-lines caret-off))
      (values (append acc-ch one-ch)
              (append cs (list caret-pt))
              (+ delta (- newlen (- b a))))))
  (define sels
    (cond
      [(null? clean) #f]
      [(null? carets) (selections-one (caret (offset->point new-lines 0)))]
      [else (selections-of (for/list ([p (in-list carets)]) (caret p)) 0)]))
  (values new-lines changes sels))

;; 按新旧行表的公共前缀/后缀，把变化区间 splice 到持久化 track，保留未变块。
(define (track-with-new-lines old-track old-lines new-lines)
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
  (cond
    [(and (= p ol) (= p nl)) old-track]
    [else
     (define middle (for/list ([i (in-range p (- nl s))])
                      (vector-ref nv i)))
     (track-splice old-track p (- ol s) middle)]))

(define (apply-spans-doc d spans)
  (define lines (doc-lines d))
  (define clean (clean-spans spans))
  (define-values (new-lines changes new-sels) (apply-spans lines spans))
  (define d*
    (if (equal? lines new-lines)
        d
        (let ([new-track (track-with-new-lines (doc-text-track d) lines new-lines)])
          (doc-edit-track-with-spans d new-track lines new-lines clean))))
  (values d* changes new-sels))

;; 把一次 surface 操作里的多个 raw 提交合并成一个 undo step。
(define (world-single-undo-step! w did pre-doc)
  (define d0 (q-doc w did))
  (cond
    [(or (not d0) (not (eq? (doc-role d0) 'user)) (not (doc-history-enabled? d0)))
     w]
    [else
     (define hpre (doc-history pre-doc))
     (define hpost (doc-history d0))
     (define h* (history (cons (snapshot-of pre-doc) (history-past hpre))
                         '() (history-limit hpost) (history-enabled? hpost)))
     (define-values (st* ignored-undo)
       (store-update-doc (world-store w) did
                         (lambda (_) (struct-copy doc d0 [history h*]))))
     (world-with-store w st*)]))

(define (update-view-selections st vid sels)
  (define-values (st* _v)
    (store-update-view st vid (lambda (v)
                                (struct-copy view v [selections sels]))))
  st*)

(define (clamp-all-views st did)
  (define doc (store-doc st did))
  (cond
    [(not doc) st]
    [else
     (for/fold ([s st]) ([vid (in-list (store-view-ids-for-doc st did))])
       (let-values ([(s* _) (store-update-view s vid (lambda (v)
                                                       (view-clamp (doc-lines doc) v)))])
         s*))]))

(define (apply-doc-and-views w vid transform)
  ;; transform : doc -> (values doc' changes new-sels) ; new-sels | #f 保持原选择
  (define sid (q-view-doc-id w vid))
  (define old-doc (and sid (q-doc w sid)))
  (cond
    [(not old-doc) (values w '())]
    [else
     (define-values (new-doc changes new-sels) (transform old-doc))
     (cond
       [(not new-doc) (values w '())]
       [else
        (define-values (st* doc*) (store-update-doc (world-store w) sid (lambda (_) new-doc)))
        (define w1 (world-with-store w st*))
        (define st2
          (cond
            [(not new-sels) (world-store w1)]
            [else
             (clamp-all-views
              (update-view-selections (world-store w1) vid
                                      (clamp-selections (doc-lines doc*) new-sels))
              sid)]))
        (define-values (st3 _)
          (store-update-view st2 vid (lambda (v) (view-ensure (doc-lines doc*) v))))
        (values (world-with-store w1 st3) changes)])]))

(define (world-raw-insert! w vid text)
  (define did (q-view-doc-id w vid))
  (define doc (and did (q-doc w did)))
  (cond
    [(or (not doc) (not (editable-text? doc))) (values w '())]
    [else
     (apply-doc-and-views
      w vid
      (lambda (d)
        (define lines (doc-lines d))
        (define sels (or (q-view-selections w vid)
                         (selections-one (caret (point 0 0)))))
        (define spans (typing-spans lines sels text))
        (define-values (d* changes new-sels) (apply-spans-doc d spans))
        (values d* changes new-sels)))]))

(define (world-raw-paste! w vid text)
  (world-raw-insert! w vid text))

(define (world-raw-backspace! w vid)
  (define did (q-view-doc-id w vid))
  (define doc (and did (q-doc w did)))
  (cond
    [(or (not doc) (not (editable-text? doc))) (values w '())]
    [else
     (apply-doc-and-views
      w vid
      (lambda (d)
        (define lines (doc-lines d))
        (define sels (q-view-selections w vid))
        (define spans (backspace-spans lines sels))
        (define-values (d* changes new-sels) (apply-spans-doc d spans))
        (values d* changes new-sels)))]))

(define (world-raw-delete! w vid)
  (define did (q-view-doc-id w vid))
  (define doc (and did (q-doc w did)))
  (cond
    [(or (not doc) (not (editable-text? doc))) (values w '())]
    [else
     (apply-doc-and-views
      w vid
      (lambda (d)
        (define lines (doc-lines d))
        (define sels (q-view-selections w vid))
        (define spans (delete-spans lines sels))
        (define-values (d* changes new-sels) (apply-spans-doc d spans))
        (values d* changes new-sels)))]))

(define (world-raw-kill-line! w vid)
  (define did (q-view-doc-id w vid))
  (define doc (and did (q-doc w did)))
  (cond
    [(or (not doc) (not (editable-text? doc))) (values w '())]
    [else
     (apply-doc-and-views
      w vid
      (lambda (d)
        (define lines (doc-lines d))
        (define p (or (q-view-point w vid) (point 0 0)))
        (define line (point-line p))
        (define col (point-column p))
        (define cur (or (line-ref lines line) ""))
        (define len (string-length cur))
        (define-values (a b)
          (cond
            [(< col len) (values (point->offset lines (point line col))
                                 (point->offset lines (point line len)))]
            [(< (add1 line) (length lines))
             (values (point->offset lines (point line col))
                     (point->offset lines (point (add1 line) 0)))]
            [else (values #f #f)]))
        (cond
          [(not a) (values d '() (q-view-selections w vid))]
          [else
           (define sp (list a b "" 'after-start))
           (define-values (new-lines changes new-sels) (apply-spans lines (list sp)))
           (values (doc-edit-content d new-lines) changes new-sels)])))]))

(define (world-raw-replace-range! w vid r text)
  (define did (q-view-doc-id w vid))
  (define doc (and did (q-doc w did)))
  (cond
    [(or (not doc) (not (eq? (doc-role doc) 'user)) (doc-readonly? doc))
     (values w '())]
    [else
     (define r* (range-normalize r))
     (apply-doc-and-views
      w vid
      (lambda (d)
        (define lines (doc-lines d))
        (define oa (point->offset lines (range-start r*)))
        (define ob (point->offset lines (range-end r*)))
        (define spans (list (list oa ob text 'after-end)))
        (define-values (d* changes new-sels) (apply-spans-doc d spans))
        (values d* changes new-sels)))]))

(define (world-raw-replace-text! w vid text)
  (define did (q-view-doc-id w vid))
  (define doc (and did (q-doc w did)))
  (cond
    [(or (not doc) (not (eq? (doc-role doc) 'user)) (doc-readonly? doc))
     (values w '())]
    [else
     (define old (doc-text doc))
     (cond
       [(string=? old text) (values w '())]
       [else
        (define old-lines (doc-lines doc))
        (define new-lines (lines-of text))
        (define diff (text-diff-changes old-lines new-lines))
        (cond
          [(null? diff) (values w '())]
          [else
           (define ch (car diff))
           (define old-text (string-of old-lines))
           (define new-text (string-of new-lines))
           (define before (change-before ch))
           (define after (change-after ch))
           (define a (point->offset old-lines (range-start before)))
           (define b (point->offset old-lines (range-end before)))
           (define na (point->offset new-lines (range-start after)))
           (define nb (point->offset new-lines (range-end after)))
           (define inserted (substring new-text na nb))
           (world-raw-replace-range! w vid (range (offset->point old-lines a)
                                                  (offset->point old-lines b))
                                     inserted)])])]))

(define (world-raw-replace-lines! w vid start-line end-line lines)
  (define did (q-view-doc-id w vid))
  (define doc (and did (q-doc w did)))
  (cond
    [(or (not doc) (not (eq? (doc-role doc) 'user)) (doc-readonly? doc))
     (values w '())]
    [else
     (define old-lines (doc-lines doc))
     (define n (length old-lines))
     (cond
       [(or (not (exact-nonnegative-integer? start-line))
            (not (exact-nonnegative-integer? end-line))
            (> start-line end-line)
            (> end-line n))
        (values w '())]
       [else
        (define new-lines
          (append (take old-lines start-line)
                  lines
                  (drop old-lines end-line)))
        (world-raw-replace-text! w vid (string-of new-lines))])]))

;;; ════════════════ nav / selection / viewport ════════════════

(define (point-left* lines p)
  (define off (point->offset lines p))
  (offset->point lines (max 0 (sub1 off))))

(define (point-right* lines p)
  (define off (point->offset lines p))
  (define total (string-length (string-of lines)))
  (offset->point lines (min total (add1 off))))

(define (point-up* lines p)
  (define l (max 0 (sub1 (point-line p))))
  (clamp-point lines (point l (point-column p))))

(define (point-down* lines p)
  (define l (min (sub1 (length lines)) (add1 (point-line p))))
  (clamp-point lines (point l (point-column p))))

(define (point-home* lines p)
  (point (point-line p) 0))

(define (point-end* lines p)
  (point (point-line p) (line-length lines (point-line p))))

;;; 光标移动走 doc track 的按行访问（O(1) 行定位 / O(行宽) 列移动），
;;; 不再为了上下左右移动把整篇文档 track->list 展开。
(define (doc-line-count* doc)
  (max 1 (track-length (doc-text-track doc))))

(define (doc-clamp-point* doc p)
  (define n (doc-line-count* doc))
  (define l (max 0 (min (point-line p) (sub1 n))))
  (define len (doc-line-length doc l))
  (point l (max 0 (min (point-column p) len))))

(define (doc-clamp-selections* doc sels)
  (selections-clamp sels
                    (doc-line-count* doc)
                    (lambda (ln) (doc-line-length doc ln))))

(define (doc-point-left* doc p)
  (define l (point-line p))
  (define c (point-column p))
  (cond
    [(> c 0) (point l (sub1 c))]
    [(> l 0)
     (define pl (sub1 l))
     (point pl (doc-line-length doc pl))]
    [else (point 0 0)]))

(define (doc-point-right* doc p)
  (define l (point-line p))
  (define c (point-column p))
  (define len (doc-line-length doc l))
  (cond
    [(< c len) (point l (add1 c))]
    [(< (add1 l) (doc-line-count* doc)) (point (add1 l) 0)]
    [else (point l len)]))

(define (doc-point-up* doc p)
  (define l (max 0 (sub1 (point-line p))))
  (doc-clamp-point* doc (point l (point-column p))))

(define (doc-point-down* doc p)
  (define l (min (sub1 (doc-line-count* doc)) (add1 (point-line p))))
  (doc-clamp-point* doc (point l (point-column p))))

(define (doc-nav-point doc dir extend?)
  (define n (doc-line-count* doc))
  (define (f p)
    (define l (max 0 (min (point-line p) (sub1 n))))
    (case dir
      [(left) (doc-point-left* doc (point l (point-column p)))]
      [(right) (doc-point-right* doc (point l (point-column p)))]
      [(up) (doc-point-up* doc (point l (point-column p)))]
      [(down) (doc-point-down* doc (point l (point-column p)))]
      [(home) (point l 0)]
      [(end) (point l (doc-line-length doc l))]
      [else (error 'nav-point "未知方向：~a" dir)]))
  (if extend?
      (lambda (s) (selection (selection-anchor s) (f (selection-head s))))
      (lambda (s) (caret (f (selection-head s))))))

(define (doc-view-ensure* doc v)
  (define vp (view-viewport v))
  (define p (doc-clamp-point* doc (view-point v)))
  (define line (point-line p))
  (define col (point-column p))
  (define h (max 1 (viewport-height vp)))
  (define w (max 1 (viewport-width vp)))
  (define top0 (min (viewport-top-line vp) line))
  (define top
    (cond
      [(< line top0) line]
      [(>= line (+ top0 h)) (max 0 (- line (sub1 h)))]
      [else top0]))
  (define left
    (cond
      [(< col (viewport-left-column vp)) col]
      [(>= col (+ (viewport-left-column vp) w))
       (max 0 (- col (sub1 w)))]
      [else (viewport-left-column vp)]))
  (struct-copy view v
               [viewport (struct-copy viewport vp
                                      [top-line top]
                                      [left-column left])]))

(define (move-primary w vid dir extend? page-lines)
  (define did (q-view-doc-id w vid))
  (define doc (and did (q-doc w did)))
  (cond
    [(not doc) (values w '())]
    [else
     (define sels0 (or (q-view-selections w vid)
                       (selections-one (caret (point 0 0)))))
     (define sels (doc-clamp-selections* doc sels0))
     (define sels*
       (cond
         [(eq? dir 'page-up)
          (selections-go sels
                         (lambda (p)
                           (let loop ([p p] [n (max 1 (sub1 page-lines))])
                             (if (<= n 0) p (loop (doc-point-up* doc p) (sub1 n))))))]
         [(eq? dir 'page-down)
          (selections-go sels
                         (lambda (p)
                           (let loop ([p p] [n (max 1 (sub1 page-lines))])
                             (if (<= n 0) p (loop (doc-point-down* doc p) (sub1 n))))))]
         [else (selections-map sels (doc-nav-point doc dir extend?))]))
     (define sels** (doc-clamp-selections* doc sels*))
     (define st* (update-view-selections (world-store w) vid sels**))
     (define w1 (world-with-store w st*))
     (define v1 (q-view w1 vid))
     (define w2
       (if v1
           (let-values ([(st2 _) (store-update-view (world-store w1) vid
                                                     (lambda (v) (doc-view-ensure* doc v)))])
             (world-with-store w1 st2))
           w1))
     (values w2 '())]))

(define (world-raw-move! w vid dir [extend? #f] [page-lines 1])
  (move-primary w vid dir extend? page-lines))

(define (world-raw-set-point! w vid line col [extend? #f])
  (define did (q-view-doc-id w vid))
  (define doc (and did (q-doc w did)))
  (cond
    [(not doc) (values w '())]
    [else
     (define p (doc-clamp-point* doc (point line col)))
     (define old-sels (or (q-view-selections w vid)
                          (selections-one (caret p))))
     (define new-sels
       (if extend?
           (selections-one
            (selection (selection-anchor (selections-primary old-sels)) p))
           (selections-one (caret p))))
     (define st* (update-view-selections (world-store w) vid new-sels))
     (values (world-with-store w st*) '())]))

(define (world-raw-select! w vid sels)
  (define did (q-view-doc-id w vid))
  (define doc (and did (q-doc w did)))
  (cond
    [(not doc) (values w '())]
    [else
     (define st* (update-view-selections (world-store w) vid
                                         (doc-clamp-selections* doc sels)))
     (values (world-with-store w st*) '())]))

(define (scroll-view-by! w vid line-count delta)
  (let-values ([(st* _)
                (store-update-view
                 (world-store w) vid
                 (lambda (v*)
                   (define vp (view-viewport v*))
                   (define max-top
                     (max 0 (- line-count (viewport-height vp))))
                   (define top
                     (max 0 (min max-top (+ (viewport-top-line vp) delta))))
                   (struct-copy view v*
                                [viewport
                                 (struct-copy viewport vp [top-line top])])))])
    (values (world-with-store w st*) '())))

(define (world-raw-scroll! w vid which)
  (define did (q-view-doc-id w vid))
  (define doc (and did (q-doc w did)))
  (cond
    [(not doc) (values w '())]
    [else
     (define line-count (doc-line-count* doc))
     (cond
       [(number? which)
        (scroll-view-by! w vid line-count which)]
       [(memq which '(page-up page-down))
        (define v (q-view w vid))
        (move-primary w vid which #f (viewport-height (view-viewport v)))]
       [else
        (scroll-view-by! w vid line-count 0)])]))

(define (world-raw-ensure! w vid)
  (define did (q-view-doc-id w vid))
  (define doc (and did (q-doc w did)))
  (cond
    [(not doc) (values w '())]
    [else
     (let-values ([(st* _) (store-update-view (world-store w) vid
                                               (lambda (v) (doc-view-ensure* doc v)))])
       (values (world-with-store w st*) '()))]))

;; undo / redo 共用：切换文档版本、生成 diff changes、clamp 所有 view。
(define (apply-history-step! w vid step)
  (define did (q-view-doc-id w vid))
  (define doc (and did (q-doc w did)))
  (cond
    [(or (not doc) (not (history-editable? doc))) (values w '())]
    [else
     (define before (doc-lines doc))
     (define-values (d* ok?) (step doc))
     (cond
       [(not ok?) (values w '())]
       [else
        (define-values (st* doc**) (store-update-doc (world-store w) did (lambda (_) d*)))
        (define w1 (world-with-store w st*))
        (define changes (text-diff-changes before (doc-lines doc**)))
        (define st2 (clamp-all-views (world-store w1) did))
        (values (world-with-store w1 st2) changes)])]))

(define (world-raw-undo! w vid)
  (apply-history-step! w vid doc-undo))

(define (world-raw-redo! w vid)
  (apply-history-step! w vid doc-redo))

;;; ════════════════ tagged action ════════════════

(define (world-raw-view-action! w action)
  ;; action : (insert vid text) | (paste vid text) | (backspace vid) ...
  (match action
    [(list 'insert vid text) (world-raw-insert! w vid text)]
    [(list 'paste vid text) (world-raw-paste! w vid text)]
    [(list 'backspace vid) (world-raw-backspace! w vid)]
    [(list 'delete vid) (world-raw-delete! w vid)]
    [(list 'kill-line vid) (world-raw-kill-line! w vid)]
    [(list 'replace-range vid r text) (world-raw-replace-range! w vid r text)]
    [(list 'replace-lines vid a b lines) (world-raw-replace-lines! w vid a b lines)]
    [(list 'replace-text vid text) (world-raw-replace-text! w vid text)]
    [(list 'nav vid dir) (world-raw-move! w vid dir #f (q-view-height w vid))]
    [(list 'nav vid dir extend?) (world-raw-move! w vid dir extend? (q-view-height w vid))]
    [(list 'point vid line col) (world-raw-set-point! w vid line col #f)]
    [(list 'point vid line col extend?) (world-raw-set-point! w vid line col extend?)]
    [(list 'select vid sels) (world-raw-select! w vid sels)]
    [(list 'scroll vid which) (world-raw-scroll! w vid which)]
    [(list 'ensure vid) (world-raw-ensure! w vid)]
    [(list 'undo vid) (world-raw-undo! w vid)]
    [(list 'redo vid) (world-raw-redo! w vid)]
    [else (values w '())]))
