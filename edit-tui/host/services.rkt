#lang racket

;;; edit-tui/host/services.rkt —— host 额外提供的通用 services
;;;
;;; 具体插件的 service 由插件自己声明并通过 program 装配；
;;; host 只保留与插件无关的通用能力扩展点。

(provide host-extra-services)

(define (host-extra-services) '())
