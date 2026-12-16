#lang racket

;; 由 core/text/command.rkt 的测试外移而来（core/ 只留实现）。
(require rackunit
       "../../core/text/command.rkt"
       "../../core/text/document.rkt"
       "../../core/text/base/point.rkt"
       "../../core/text/base/selection.rkt"
       "../../core/text/base/edit.rkt"
       "../../core/text/base/track.rkt")

(define (carets items) (selections-of items 0))

;; 多光标打字：每个光标处插入 X，光标前进
(define doc (document-open "abc\ndef"))
(define ss (carets (list (caret (point 0 1)) (caret (point 1 1)))))
(define-values (d1 s1 ch1) (command-type doc ss "X"))
(check-equal? (document->string d1) "aXbc\ndXef")
(check-equal? (selections-items s1) (list (caret (point 0 2)) (caret (point 1 2))))
(check-equal? (length ch1) 2)

;; 多光标退格
(define-values (d2 s2 _ch2) (command-backspace d1 s1))
(check-equal? (document->string d2) "abc\ndef")
(check-equal? (selections-items s2) (list (caret (point 0 1)) (caret (point 1 1))))

;; 多光标前向删除
(define-values (d3 s3 _ch3) (command-delete d2 s2))
(check-equal? (document->string d3) "ac\ndf")
(check-equal? (selections-items s3) (list (caret (point 0 1)) (caret (point 1 1))))

;; 选区（非空）替换
(define sel (selections-of (list (selection (point 0 0) (point 0 2))
                                 (selection (point 1 1) (point 1 3))) 0))
(check-equal? (document->string (let-values ([(dz _sz _ch) (command-type doc sel "Z")]) dz))
              "Zc\ndZ")
;; 删整段选区
(check-equal? (document->string (let-values ([(dd _sd _ch) (command-delete doc sel)]) dd))
              "c\nd")
(check-equal? (selections-items (let-values ([(dd sd _ch) (command-delete doc sel)]) sd))
              (list (caret (point 0 0)) (caret (point 1 1))))

;; 多光标 + 跨行/宽字符：上/下导航后再打字（简单覆盖）
(define doc2 (document-open "中a\nbc"))
(define-values (d6 s6 _ch6) (command-type doc2 (carets (list (caret (point 0 2)) (caret (point 1 2)))) "!"))
(check-equal? (document->string d6) "中a!\nbc!")

;; 回归：多光标 + 多字符插入，右侧插入不得把左侧光标多推
(define doc3 (document-open "abcdefgh"))
(define-values (d7 s7 _ch7) (command-type doc3 (carets (list (caret (point 0 1)) (caret (point 0 3)))) "XXXXX"))
(check-equal? (document->string d7) "aXXXXXbcXXXXXdefgh")
(check-equal? (selections-items s7) (list (caret (point 0 6)) (caret (point 0 13))))

;; ---------- 粘贴（纯文本、多光标） ----------
(define pd (document-open "ab\ncd"))
(define pss (carets (list (caret (point 0 1)) (caret (point 1 1)))))
(define-values (pd1 ps1 _pch1) (command-paste pd pss "H\ni"))
(check-equal? (document->string pd1) "aH\nib\ncH\nid")
(check-equal? (selections-items ps1) (list (caret (point 1 1)) (caret (point 3 1))))
;; 空文本可粘：什么都不插
(define-values (pd0 ps0 _pch0) (command-paste pd pss ""))
(check-equal? (document->string pd0) "ab\ncd")

;; ---------- 边界：文首退格 / 文末删除 = 无操作（changes 空） ----------
(check-equal? (let-values ([(d s ch) (command-backspace (document-open "abc")
                                                       (carets (list (caret (point 0 0)))))])
                (list (document->string d) ch))
              (list "abc" '()))
(check-equal? (let-values ([(d s ch) (command-delete (document-open "abc")
                                                      (carets (list (caret (point 0 3)))))])
                (list (document->string d) ch))
              (list "abc" '()))

;; ---------- 重叠选区先归一：同点两光标只插一次 ----------
(check-equal? (document->string
               (let-values ([(d _s _ch)
                             (command-type (document-open "abc")
                                           (carets (list (caret (point 0 1)) (caret (point 0 1))))
                                           "X")])
                 d))
              "aXbc")

(displayln "command.rkt: all tests passed")
