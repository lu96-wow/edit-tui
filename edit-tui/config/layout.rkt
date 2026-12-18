#lang racket

;;; edit-tui/config/layout.rkt —— 默认 pane kind 规则（纯数据）
;;;
;;; 保持与旧 edit-tui/config/layout/default.rkt 一致：
;;;   editor   可 split / close / focus，最小 1x1
;;;   sidebar  可 hide / focus，min-w 8
;;;   status   不可 focus / hide / delete，最小 1x1
;;;   docs/errors 可 hide / focus，不可 delete，最小 1x3

(require "../core/layout/api.rkt")

(provide default-layout-config)

(define default-layout-config
  (make-layout-config
   #:rules
   (hash
    'editor (make-pane-rule #:splittable? #t #:hideable? #f #:deletable? #t
                            #:focusable? #t #:min-w 1 #:max-w #f
                            #:min-h 1 #:max-h #f)
    'sidebar (make-pane-rule #:splittable? #f #:hideable? #t #:deletable? #f
                             #:focusable? #t #:min-w 8 #:max-w #f
                             #:min-h 1 #:max-h #f)
    'status (make-pane-rule #:splittable? #f #:hideable? #f #:deletable? #f
                            #:focusable? #f #:min-w 1 #:max-w #f
                            #:min-h 1 #:max-h #f)
    'docs (make-pane-rule #:splittable? #f #:hideable? #t #:deletable? #f
                          #:focusable? #t #:min-w 1 #:max-w #f
                          #:min-h 3 #:max-h #f)
    'errors (make-pane-rule #:splittable? #f #:hideable? #t #:deletable? #f
                            #:focusable? #t #:min-w 1 #:max-w #f
                            #:min-h 3 #:max-h #f))))
