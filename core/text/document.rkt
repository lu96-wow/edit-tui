#lang racket

(require "base/track.rkt" "base/line.rkt" "base/edit.rkt"
         "base/point.rkt" "base/range.rkt" "base/change.rkt")

;;; document.rkt —— 文档 = 不可变文本 ⊕ face 属性轨
;;;
;;;     (struct document (text face-box revision-box))
;;;
;;; text         : track（行 = string）。文本编辑会产生新的 document。
;;; face-box     : box，内容是 face 轨或 #f（#f = 整轨全默认，惰性不分配）。
;;; revision-box : box，内容是一个 gensym token；任何影响渲染的写路径换新 token。
;;;
;;; face 属性轨与文本同形（行 = vector，格 = face / #f）。文本编辑时同一个 row edit
;;; 同时作用在文本轨和 face 轨上，因此两条轨始终按字符对齐；粘贴的新格用 sticky
;;; 决定继承左邻 / 右邻 / 默认值。
;;;
;;; 写回分两类：
;;;   · 文本编辑   document-edit-tracks → 新 document（进 history）
;;;   · face 写入  document-face-fill / document-set-face! → 就地改 box，不记步
;;;
;;; 整 buffer 只读由 buffer-readonly-flag 负责，不在字符级建 readonly 属性轨。

(provide
 ;; ---------- 类型 ----------
 document?                        ; any → bool

 ;; ---------- 构造 ----------
 document-open                    ; string [chunk-lines] → document

 ;; ---------- 读 / 校验 ----------
 document-text                    ; document → 文本轨
 document-face                    ; document → face 轨 | #f
 document-revision                ; document → 渲染缓存 revision token
 document->string                 ; document → 全文
 document-lines                   ; document → (listof string)
 document-range-text              ; document range → 区间文本
 document-change-text             ; document change → 变更插入文本
 document-face-at                 ; document line col → face | #f
 document-face-row                ; document line → face 行向量
 document-face-range?             ; document l0 c0 l1 c1 → bool
 document-aligned?                ; document → bool

 ;; ---------- 写：face（就地改 box，不进 history） ----------
 document-set-face!               ; document face-track|#f → document
 document-face-fill               ; document l0 c0 l1 c1 face → document
 document-face-fill-batch         ; document fills → document
 document-face-fill-range-batch   ; document runs → document

 ;; ---------- 写：文本轨 ----------
 document-edit-tracks             ; document edit → document
 document-insert                  ; document line col text [sticky] [default] → (values doc change)
 document-delete                  ; document l0 c0 l1 c1 → (values doc change)
 document-replace                 ; document l0 c0 l1 c1 text [sticky] [default] → (values doc change)

 ;; ---------- 复制（纯文本） ----------
 document-copy)                   ; document l0 c0 l1 c1 → string

;;; ---------- 数据 ----------

(struct document (text face-box revision-box) #:transparent)
;; text         : track（行 = string）
;; face-box     : box（track-of-vector | #f）
;; revision-box : box（gensym token）

;;; ---------- 读 ----------

(define (document-face bd) (unbox (document-face-box bd)))

;; 渲染相关状态一变（文本 / face）就换新 token。
(define (document-revision bd) (unbox (document-revision-box bd)))
(define (touch! bd)
  (set-box! (document-revision-box bd) (gensym))
  bd)

;; 写 face：O(1) box swap，不换 document，不碰 history。返回同一个 document 便于串接。
(define (document-set-face! bd v)
  (set-box! (document-face-box bd) v)
  (touch! bd))

;;; ---------- 构造 ----------

(define (document-open s [chunk-lines default-chunk-lines])
  (document (track-of-list (string->lines s) chunk-lines)
            (box #f)
            (box (gensym))))

(define (document->string bd) (lines->string (track->list (document-text bd))))

;; 行表：不 join 成整串。大文档下比 document->string 快一个量级，
;; 给已经按行消费的调用方（高亮 / 语言分析）用。
(define (document-lines bd) (track->list (document-text bd)))

;;; ---------- 文本编辑 ----------

;; face 轨为 #f（全默认）时保持 #f —— 插/删的都是默认格，封闭。
(define (edit-attr a ed) (and a (ed a)))

;; 文本编辑：face 轨按同一个编辑搬运；产物是**新的 document**。
(define (document-edit-tracks bd ed)
  (define new (ed (document-text bd)))
  (document new
            (box (edit-attr (document-face bd) ed))
            (box (gensym))))

;;; ---------- face 属性轨 ----------

;; 与文本同形、值全为 default 的属性轨。
(define (attr-track-for text default)
  (track-of-list (for/list ([l (in-list (track->list text))])
                   (make-vector (string-length l) default))
                 (track-max text)))

;; 首次编辑 face 时按当前文本行长 materialize 出真轨。
(define (face-edit bd ed)
  (set-box! (document-face-box bd)
            (ed (or (document-face bd) (attr-track-for (document-text bd) #f))))
  (touch! bd))

;; fills : (listof (list l0 c0 l1 c1 val))。同一批里重叠处后者覆盖前者。
;; 空表 = 不改（返回同一个 document）。
(define (fills->edit fills)
  (lambda (t)
    (for/fold ([t t]) ([f (in-list fills)])
      (match-define (list l0 c0 l1 c1 v) f)
      ((edit-fill l0 c0 l1 c1 v) t))))

;; runs : (listof (list range val))。range 先规范化，再折成坐标。
(define (ranges->fills runs)
  (for/list ([run (in-list runs)])
    (match-define (list r v) run)
    (define r* (range-normalize r))
    (list (point-line (range-start r*)) (point-column (range-start r*))
          (point-line (range-end r*))   (point-column (range-end r*))
          v)))

(define (document-face-fill bd l0 c0 l1 c1 face)
  (face-edit bd (edit-fill l0 c0 l1 c1 face)))

(define (document-face-fill-batch bd fills)
  (if (null? fills) bd (face-edit bd (fills->edit fills))))

(define (document-face-fill-range-batch bd runs)
  (document-face-fill-batch bd (ranges->fills runs)))

;;; ---------- 查询（face） ----------

;; 格：整轨 #f（全默认）→ #f；否则取该格（越界 → #f）。
(define (document-attr-at t line col)
  (and t (let ([l (track-ref t line)]) (and (< col (line-length l)) (line-ref l col)))))

;; 区间 [l0,c0)..(l1,c1) 内是否有非默认的属性格。整轨 #f → 无。
(define (document-attr-range? t l0 c0 l1 c1)
  (and t
       (for/or ([i (in-range l0 (add1 l1))])
         (define l (track-ref t i))
         (define a (if (= i l0) c0 0))
         (define b (if (= i l1) c1 (line-length l)))
         (for/or ([j (in-range a b)]) (and (line-ref l j) #t)))))

;; 行视图：真轨按行号取；整轨 #f → 默认向量（避免无意义的全默认轨物化）。
(define (document-attr-line a text-line line)
  (if a (track-ref a line) (make-vector (string-length text-line) #f)))

(define (document-face-at bd line col) (document-attr-at (document-face bd) line col))
(define (document-face-row bd line)
  (document-attr-line (document-face bd) (track-ref (document-text bd) line) line))
(define (document-face-range? bd l0 c0 l1 c1)
  (document-attr-range? (document-face bd) l0 c0 l1 c1))

;;; ---------- 文本编辑 API ----------

(define (document-replace* bd l0 c0 l1 c1 text sticky default)
  (if (and (= l0 l1) (= c0 c1) (string=? text ""))
      (values bd #f)                                  ; 空编辑 = 无变更
      (let ()
        (define sp (span (point l0 c0) (point l1 c1) text))
        (define ch (span->change sp))
        (values (document-edit-tracks bd (span->edit sp sticky default))
                ch))))

(define (document-replace bd l0 c0 l1 c1 text [sticky 'none] [default #f])
  (document-replace* bd l0 c0 l1 c1 text sticky default))

(define (document-insert bd line col text [sticky 'none] [default #f])
  (document-replace bd line col line col text sticky default))

(define (document-delete bd l0 c0 l1 c1)
  (document-replace bd l0 c0 l1 c1 ""))

;;; ---------- 取文本（按区间） ----------

(define (document-range-text bd r)
  (define r* (range-normalize r))
  (lines->string (range-lines (document-text bd)
                              (point-line (range-start r*)) (point-column (range-start r*))
                              (point-line (range-end r*))   (point-column (range-end r*)))))

;; 取一次变更插入的文本 = 新文档在 change.after 区间上的切片。
(define (document-change-text bd ch)
  (document-range-text bd (change-after ch)))

;;; ---------- 区间取行 / 复制 ----------

;; 从一个文档区间 [l0,c0)..(l1,c1) 抽出某条轨的行片段。
(define (range-lines t l0 c0 l1 c1)
  (define (row i) (track-ref t i))
  (cond
    [(= l0 l1) (list (line-slice (row l0) c0 c1))]
    [else (append (list (line-slice (row l0) c0 (line-length (row l0))))
                  (for/list ([i (in-range (add1 l0) l1)]) (row i))
                  (list (line-slice (row l1) 0 c1)))]))

;; 复制 = 取纯文本（属性不随剪贴板走；粘贴 = 普通文本插入，走 face 轨 sticky）。
(define (document-copy bd l0 c0 l1 c1)
  (document-range-text bd (range-of (point l0 c0) (point l1 c1))))

;;; ---------- 校验 ----------

(define (document-aligned? bd)
  (define rows (track->list (document-text bd)))
  (define a (document-face bd))
  (or (not a)
      (let ([arows (track->list a)])
        (and (= (length rows) (length arows))
             (for/and ([l rows] [arow arows]) (= (string-length l) (line-length arow)))))))
