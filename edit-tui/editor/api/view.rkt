#lang racket

;;; edit-tui/editor/api/view.rkt —— view 写回：UI 投影 / viewport / face track
;;;
;;; 只写 view 属性，不改变用户文本；用户编辑必须走 api/edit.rkt。

(require "../context.rkt"
         "../engine/read.rkt"
         "../engine/ui-write.rkt"
         "../engine/viewport-write.rkt")

(provide
 ;; 通用 viewport 写
 editor-set-view-anchor-point!
 editor-toggle-line-numbers!
 ;; UI view 写回（status / docs / completion 等普通 view）
 editor-set-view-content!
 editor-set-view-cursor!
 editor-set-view-face-track!
 editor-set-view-face-lines!
 editor-set-view-lines!)

(define (editor-set-view-content! ed vid lines faces
                                  #:readonly-prefix [readonly-prefix 0]
                                  #:prefix-face [prefix-face #f])
  (engine-set-view-content! (editor-engine ed) vid lines faces
                            #:readonly-prefix readonly-prefix
                            #:prefix-face prefix-face))
(define (editor-set-view-cursor! ed vid line #:column [column 0])
  (engine-set-view-cursor! (editor-engine ed) vid line #:column column))

(define (editor-set-view-anchor-point! ed vid p)
  (engine-set-view-anchor-point! (editor-engine ed) vid p))

;; 行号是 buffer 级显示开关：同步该 doc 的所有 view（含克隆 view）。
(define (editor-toggle-line-numbers! ed vid)
  (define engine (editor-engine ed))
  (define doc-id (engine-view-doc-id engine vid))
  (define vids (or (and doc-id (engine-view-ids-for-doc engine doc-id))
                   (list vid)))
  (define on? (not (and (engine-view-line-numbers? engine vid) #t)))
  (for ([v (in-list vids)])
    (engine-set-view-line-numbers! engine v on?))
  (and on? #t))
(define (editor-set-view-face-track! ed vid face-track
                                     #:key [key #f]
                                     #:base-version [base-version #f])
  (engine-set-view-face-track! (editor-engine ed) vid face-track
                               #:key key
                               #:base-version base-version))
(define (editor-set-view-face-lines! ed vid face-lines
                                     #:key [key #f]
                                     #:base-version [base-version #f])
  (engine-set-view-face-lines! (editor-engine ed) vid face-lines
                               #:key key
                               #:base-version base-version))
(define (editor-set-view-lines! ed vid lines faces line
                                #:column [column 0]
                                #:readonly-prefix [readonly-prefix 0]
                                #:prefix-face [prefix-face #f])
  (engine-set-view-lines! (editor-engine ed) vid lines faces line
                          #:column column
                          #:readonly-prefix readonly-prefix
                          #:prefix-face prefix-face))
