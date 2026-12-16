#lang racket

(require "plugin.rkt"
         "contributions.rkt")

;;; edit-tui/editor/context.rkt —— editor 实例
;;;
;;; editor 只保存一次装配后不再变化的 wiring：
;;;   engine         : 可变 core buffer / view 的唯一拥有者
;;;   registry       : hook registry（不可变）
;;;   contributions  : contribution registry（不可变）
;;;   plugins        : 插件描述列表（不可变）
;;;
;;; host 侧的 service / 派生缓存放在 editor-host：
;;;   timer-service  : host 注入的 timer runtime
;;;   command-table-cache : scope -> command-table（按不可变 registry 派生）
;;;   workspace      : 语言分析快照（插件只读，host/workspace 同步）
;;;   sources        : source-store（buffer > disk，host/source 同步）
;;;
;;; State 不放在这里：State 是纯值，由 host 在每帧传入操作面。

(provide editor?
         make-editor
         editor-engine
         editor-registry
         editor-contributions
         editor-plugins

         ;; host-owned runtime / caches
         editor-timer-service
         set-editor-timer-service!
         editor-command-table-cache
         editor-workspace
         set-editor-workspace!
         editor-sources
         set-editor-sources!)

(struct editor-services
  (timer-service
   command-table-cache
   workspace
   sources)
  #:mutable
  #:transparent)

(struct editor
  (engine
   registry
   contributions
   plugins
   host)
  #:transparent)

(define (make-editor #:engine engine
                     #:registry registry
                     #:plugins [plugins '()]
                     #:contributions [contributions
                                     (make-contribution-registry
                                      (plugins->contributions plugins))]
                     #:timer-service [timer-service #f]
                     #:workspace [workspace #f]
                     #:sources [sources #f])
  (editor engine registry contributions plugins
          (editor-services timer-service (make-hash) workspace sources)))

(define (editor-timer-service ed)
  (editor-services-timer-service (editor-host ed)))
(define (set-editor-timer-service! ed svc)
  (set-editor-services-timer-service! (editor-host ed) svc))

(define (editor-command-table-cache ed)
  (editor-services-command-table-cache (editor-host ed)))

(define (editor-workspace ed)
  (editor-services-workspace (editor-host ed)))
(define (set-editor-workspace! ed ws)
  (set-editor-services-workspace! (editor-host ed) ws))

(define (editor-sources ed)
  (editor-services-sources (editor-host ed)))
(define (set-editor-sources! ed sources)
  (set-editor-services-sources! (editor-host ed) sources))
