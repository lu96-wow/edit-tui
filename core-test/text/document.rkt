#lang racket

;; 由 core/text/document.rkt 的测试外移而来（core/ 只留实现）。
(require rackunit
       "../../core/text/document.rkt"
       "../../core/text/base/track.rkt"
       "../../core/text/base/line.rkt"
       "../../core/text/base/edit.rkt"
       "../../core/text/base/point.rkt"
       "../../core/text/base/range.rkt"
       "../../core/text/base/change.rkt")

(define bd (document-open "abc\ndef"))

(check-equal? (document->string bd) "abc\ndef")
;; face 轨惰性：未编辑文档的 face 轨是 #f（整轨全默认）
(check-false (document-face bd))
(check-equal? (document-face-row bd 0) (vector #f #f #f))   ; 行视图自动补默认
;; 文本编辑对“全默认”封闭：文本改了，face 轨仍是 #f
(define bdt (document-edit-tracks bd (edit-insert-text 0 1 "X" 'left 'none)))
(check-equal? (document->string bdt) "aXbc\ndef")
(check-false (document-face bdt))
(check-true (document-aligned? bdt))
(check-true (document-aligned? bd))

;; 只改高亮
(define bd1 (document-face-fill bd 0 0 0 3 'keyword))
(check-equal? (track-ref (document-face bd1) 0) (vector 'keyword 'keyword 'keyword))
(check-equal? (document->string bd1) "abc\ndef")            ; 文本不动

;; 高亮读取
(check-equal? (document-face-at bd1 0 0) 'keyword)
(check-false (document-face-at bd1 1 0))
(check-false (document-face-at bd1 0 9))
(check-true (document-face-range? bd1 0 0 0 3))
(check-false (document-face-range? bd1 1 0 1 3))

;; 文本编辑：扇出到 face，且保持对齐
(define bd3 (document-edit-tracks bd1 (edit-insert-text 0 1 "X" 'left 'none)))
(check-equal? (document->string bd3) "aXbc\ndef")
(check-equal? (track-ref (document-face bd3) 0) (vector 'keyword 'keyword 'keyword 'keyword))
(check-true (document-aligned? bd3))

;; 多行粘贴：两条轨行划分一致
(define bd4 (document-edit-tracks bd3 (edit-range 0 1 0 1 "P\nQ" 'none #f)))
(check-equal? (document->string bd4) "aP\nQXbc\ndef")
(check-true (document-aligned? bd4))
(check-equal? (track-length (document-face bd4)) 3)

;; 文本插入 / 删除：返回 (values doc change)
(check-equal? (let-values ([(d ch) (document-insert bd1 0 0 "X")])
                (list (document->string d) (change-kind ch)
                      (change-post-range ch) (document-change-text d ch)))
              (list "Xabc\ndef" 'insert (range (point 0 0) (point 0 1)) "X"))
(check-equal? (let-values ([(d ch) (document-delete bd1 0 0 0 1)])
                (list (document->string d) (change-kind ch)))
              (list "bc\ndef" 'delete))

;; --- 空编辑 = 无变更：change = #f ---
(define-values (bd-noop ch-noop) (document-insert bd 0 0 ""))
(check-false ch-noop)
(check-eq? bd-noop bd)

;; --- 取文本（按区间 / 按变更） ---
(define bdr (document-open "abc\ndef\nghi"))
(check-equal? (document-range-text bdr (range-of (point 0 1) (point 0 3))) "bc")
(check-equal? (document-range-text bdr (range-of (point 0 1) (point 2 1))) "bc\ndef\ng")
(check-equal? (document-range-text bdr (range-of (point 1 0) (point 1 0))) "")

;; --- 复制（纯文本）/ 粘贴（纯文本插入） ---
(define cd0 (document-open "abc\ndef\nghi"))
(define cd1 (document-face-fill cd0 0 1 0 3 'kw))

;; 复制就是取文本（属性不随剪贴板走）
(check-equal? (document-copy cd1 0 1 0 3) "bc")
(check-equal? (document-copy cd1 0 1 1 2) "bc\nde")

;; 粘贴 = 纯文本插入；粘入不带属性，已有高亮随编辑搬运
(define-values (cd3 ch3) (document-insert cd1 2 3 "bc"))
(check-equal? (document->string cd3) "abc\ndef\nghibc")
(check-equal? (track-ref (document-face cd3) 2) (vector #f #f #f #f #f))  ; 粘入无高亮
(check-true (document-aligned? cd3))
(check-equal? (change-post-range ch3) (range-of (point 2 3) (point 2 5)))
(check-equal? (document-change-text cd3 ch3) "bc")

;; 跨行插入
(check-equal? (document->string (let-values ([(d _ch) (document-insert cd1 0 0 "bc\nde")]) d))
              "bc\ndeabc\ndef\nghi")

;; 多行插入的 change：after 跨行，文本可取回
(define-values (ml ch-ml) (document-insert (document-open "abc") 0 1 "XY\nZ"))
(check-equal? (document->string ml) "aXY\nZbc")
(check-equal? (change-post-range ch-ml) (range-of (point 0 1) (point 1 1)))
(check-equal? (document-change-text ml ch-ml) "XY\nZ")

;; 惰性：纯文本插入 #f 文档 → face 轨保持 #f
(define lz (document-open "abc"))
(define-values (lz1 _lz1ch) (document-insert lz 0 1 "XY"))
(check-equal? (document->string lz1) "aXYbc")
(check-false (document-face lz1))
(check-true (document-aligned? lz1))

;; 已有高亮时插入：高亮随编辑搬运
(define hl0 (document-face-fill (document-open "abc") 0 1 0 3 'kw))   ; "bc" 高亮
(define-values (hl1 _hl1ch) (document-insert hl0 0 0 "X"))     ; "Xabc"
(check-equal? (document->string hl1) "Xabc")
(check-equal? (document-face-row hl1 0) (vector #f #f 'kw 'kw))       ; 高亮右移一格
(check-true (document-aligned? hl1))

(displayln "document.rkt: all tests passed")
