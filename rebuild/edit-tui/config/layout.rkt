#lang racket

;;; rebuild/edit-tui/config/layout.rkt —— 默认 pane kind 规则（纯数据）

(require "../core/layout/api.rkt")

(provide default-layout-config)

(define default-layout-config
  (make-layout-config
   #:rules
   (hash
    'editor (make-pane-rule #:splittable? #t #:hideable? #f #:deletable? #t
                            #:focusable? #t #:min-w 10 #:min-h 1)
    'sidebar (make-pane-rule #:splittable? #f #:hideable? #t #:deletable? #f
                             #:focusable? #t #:min-w 4 #:min-h 1)
    'status (make-pane-rule #:splittable? #f #:hideable? #f #:deletable? #f
                            #:focusable? #t #:min-w 4 #:min-h 1)
    'docs (make-pane-rule #:splittable? #f #:hideable? #t #:deletable? #t
                          #:focusable? #t #:min-w 8 #:min-h 1)
    'errors (make-pane-rule #:splittable? #f #:hideable? #t #:deletable? #t
                            #:focusable? #t #:min-w 8 #:min-h 1))))
