#lang racket

;;; api/doc.rkt —— doc/view 生命周期、projection / derived / face 写回

(require "../ops/projection.rkt"
         "../model/doc.rkt"
         "../model/view.rkt"
         "../model/store.rkt")

(provide (all-from-out "../ops/projection.rkt"
                       "../model/doc.rkt"
                       "../model/view.rkt"
                       "../model/store.rkt"))
