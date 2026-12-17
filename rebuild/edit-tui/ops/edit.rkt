#lang racket

;;; rebuild/edit-tui/ops/edit.rkt —— 纯编辑 / view 操作（raw，不跑 hook）
;;;
;;; 所有函数接收 world，返回 (values world' changes) 或 (values world' '())。
;;; changes 是 core change 列表（old 坐标，before/after 都指向新旧文本区间）。

(require (except-in racket/list range)
         racket/match
         "../core/api.rkt"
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

;; 应用 spans -> (values new-lines changes new-selections)
(define (apply-spans lines spans)
  (define real (filter values spans))
  (define sorted (sort real < #:key car))
  ;; 过滤重叠/空操作
  (define-values (clean _last-end)
    (for/fold ([acc '()] [last-end -1]) ([sp (in-list sorted)])
      (match-define (list a b text mode) sp)
      (cond
        [(< a last-end) (values acc last-end)]
        [(and (= a b) (string=? text "")) (values acc last-end)]
        [else (values (append acc (list sp)) b)])))
  (define new-lines
    (for/fold ([ls lines]) ([sp (in-list (reverse clean))])
      (match-define (list a b text _mode) sp)
      (lines-replace-offsets ls a b text)))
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
        (define-values (new-lines changes new-sels) (apply-spans lines spans))
        (values (doc-edit-content d new-lines) changes new-sels)))]))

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
        (define-values (new-lines changes new-sels) (apply-spans lines spans))
        (values (doc-edit-content d new-lines) changes new-sels)))]))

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
        (define-values (new-lines changes new-sels) (apply-spans lines spans))
        (values (doc-edit-content d new-lines) changes new-sels)))]))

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
        (define-values (new-lines changes new-sels) (apply-spans lines spans))
        (values (doc-edit-content d new-lines) changes new-sels)))]))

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

(define (nav-point lines dir extend?)
  (define f
    (case dir
      [(left) (lambda (x) (point-left* lines x))]
      [(right) (lambda (x) (point-right* lines x))]
      [(up) (lambda (x) (point-up* lines x))]
      [(down) (lambda (x) (point-down* lines x))]
      [(home) (lambda (x) (point-home* lines x))]
      [(end) (lambda (x) (point-end* lines x))]
      [else (error 'nav-point "未知方向：~a" dir)]))
  (if extend?
      (lambda (s) (selection (selection-anchor s) (f (selection-head s))))
      (lambda (s) (caret (f (selection-head s))))))

(define (move-primary w vid dir extend? page-lines)
  (define did (q-view-doc-id w vid))
  (define doc (and did (q-doc w did)))
  (cond
    [(not doc) (values w '())]
    [else
     (define lines (doc-lines doc))
     (define sels0 (or (q-view-selections w vid)
                       (selections-one (caret (point 0 0)))))
     (define sels (clamp-selections lines sels0))
     (define sels*
       (if (eq? dir 'page-up)
           (selections-go sels
                          (lambda (p)
                            (let loop ([p p] [n (max 1 (sub1 page-lines))])
                              (if (<= n 0) p (loop (point-up* lines p) (sub1 n))))))
           (if (eq? dir 'page-down)
               (selections-go sels
                              (lambda (p)
                                (let loop ([p p] [n (max 1 (sub1 page-lines))])
                                  (if (<= n 0) p (loop (point-down* lines p) (sub1 n))))))
               (selections-map sels (nav-point lines dir extend?)))))
     (define sels** (clamp-selections lines sels*))
     (define st* (update-view-selections (world-store w) vid sels**))
     (define w1 (world-with-store w st*))
     (define v1 (q-view w1 vid))
     (define w2
       (if v1
           (let-values ([(st2 _) (store-update-view (world-store w1) vid
                                                     (lambda (v) (view-ensure lines v)))])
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
     (define lines (doc-lines doc))
     (define p (clamp-point lines (point line col)))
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
                                         (clamp-selections (doc-lines doc) sels)))
     (values (world-with-store w st*) '())]))

(define (world-raw-scroll! w vid which)
  (define did (q-view-doc-id w vid))
  (define doc (and did (q-doc w did)))
  (cond
    [(not doc) (values w '())]
    [else
     (define lines (doc-lines doc))
     (define v (q-view w vid))
     (cond
       [(and (number? which))
        (let-values ([(st* _)
                      (store-update-view
                       (world-store w) vid
                       (lambda (v*)
                         (define vp (view-viewport v*))
                         (struct-copy view v*
                                      [viewport (struct-copy viewport vp
                                                             [top-line
                                                              (max 0 (min (max 0 (- (length lines)
                                                                                  (viewport-height vp)))
                                                                          (+ (viewport-top-line vp) which)))])])))])
          (values (world-with-store w st*) '()))]
       [(memq which '(page-up page-down))
        (move-primary w vid which #f (viewport-height (view-viewport v)))]
       [else
        (let-values ([(st* _)
                      (store-update-view
                       (world-store w) vid
                       (lambda (v*)
                         (define vp (view-viewport v*))
                         (struct-copy view v*
                                      [viewport (struct-copy viewport vp
                                                             [top-line
                                                              (max 0 (min (max 0 (- (length lines)
                                                                                  (viewport-height vp)))
                                                                          (+ (viewport-top-line vp)
                                                                             (if (number? which) which 0))))])])))])
          (values (world-with-store w st*) '()))])]))

(define (world-raw-ensure! w vid)
  (define did (q-view-doc-id w vid))
  (define doc (and did (q-doc w did)))
  (cond
    [(not doc) (values w '())]
    [else
     (define lines (doc-lines doc))
     (let-values ([(st* _) (store-update-view (world-store w) vid
                                               (lambda (v) (view-ensure lines v)))])
       (values (world-with-store w st*) '()))]))

(define (world-raw-undo! w vid)
  (define did (q-view-doc-id w vid))
  (define doc (and did (q-doc w did)))
  (cond
    [(or (not doc) (not (history-editable? doc))) (values w '())]
    [else
     (define before (doc-lines doc))
     (define-values (d* ok?) (doc-undo doc))
     (cond
       [(not ok?) (values w '())]
       [else
        (define-values (st* doc**) (store-update-doc (world-store w) did (lambda (_) d*)))
        (define w1 (world-with-store w st*))
        (define changes (text-diff-changes before (doc-lines doc**)))
        (define st2 (clamp-all-views (world-store w1) did))
        (values (world-with-store w1 st2) changes)])]))

(define (world-raw-redo! w vid)
  (define did (q-view-doc-id w vid))
  (define doc (and did (q-doc w did)))
  (cond
    [(or (not doc) (not (history-editable? doc))) (values w '())]
    [else
     (define before (doc-lines doc))
     (define-values (d* ok?) (doc-redo doc))
     (cond
       [(not ok?) (values w '())]
       [else
        (define-values (st* doc**) (store-update-doc (world-store w) did (lambda (_) d*)))
        (define w1 (world-with-store w st*))
        (define changes (text-diff-changes before (doc-lines doc**)))
        (define st2 (clamp-all-views (world-store w1) did))
        (values (world-with-store w1 st2) changes)])]))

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
