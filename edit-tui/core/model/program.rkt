#lang racket

;;; edit-tui/model/program.rkt —— 不可变程序装配（插件 / hook / 命令 / 服务）
;;;
;;; 插件命令表在装配时编译成纯 descriptor：
;;;   (plugin-cmd owner idx)
;;;   (guarded owner idx)
;;;   (mode-command owner mode-id)
;;;   (mode-exit)
;;; handler / guard / mode table 存在 program；world 和 session 只存纯 descriptor。
;;; 所有 command-table 的 value 统一是 entries 列表：((owner . desc) ...)。

(require (except-in racket/list range)
         "../api.rkt"
         "../job/api.rkt"
         "../../config/layout.rkt"
         "./plugin.rkt"
         "./world.rkt")

(provide (struct-out command-impl)
         (struct-out program)
         (struct-out caps)
         make-program
         make-caps
         program-initial-plugin-states
         program-hooks
         program-command-table
         program-mode-table
         program-command-impl
         program-action-handler
         program-input-handler
         program-display-scopes
         program-doc-binding
         program-theme
         program-i18n
         program-named-descriptor
         program-host-command-tables
         program-service-registry)

(struct command-impl (kind run guard) #:transparent)
(struct program
  (plugins all-hooks hook-table command-tables mode-tables command-impls
   action-handlers view-scopes display-scopes layout-config services service-registry
   extra-services input-handlers theme host-command-tables
   named-descriptors i18n)
  #:transparent)
(struct caps (program) #:transparent)
(define (make-caps p) (caps p))

(define (program-initial-plugin-states p)
  (plugins->states (program-plugins p)))

(define (program-hooks p operation phase)
  (hash-ref (program-hook-table p) (cons operation phase) '()))

(define (program-command-table p scope)
  (hash-ref (program-command-tables p) scope command-table-empty))

(define (program-mode-table p owner mode-id)
  (hash-ref (program-mode-tables p) (cons owner mode-id) #f))

(define (program-command-impl p owner id)
  (hash-ref (program-command-impls p) (cons owner id) #f))

(define (program-named-descriptor p owner id)
  (hash-ref (program-named-descriptors p) (cons owner id) #f))

(define (program-action-handler p kind)
  (hash-ref (program-action-handlers p) kind #f))

(define (program-input-handler p kind)
  (hash-ref (program-input-handlers p) kind #f))
;; 按插件装配顺序寻找能解释 did 的 doc-binding；回调异常视为无绑定。
(define (program-doc-binding p world did)
  (for/or ([pl (in-list (program-plugins p))])
    (define fn (plugin-spec-doc-binding pl))
    (and fn
         (let ([owner (plugin-spec-id pl)])
           (with-handlers ([exn:fail? (lambda (_) #f)])
             (fn world (world-plugin-state world owner) did))))))

;;; ════════════════ 编译命令表 ════════════════

(define (entry-descriptor? x)
  (and (pair? x) (symbol? (car x))
       (memq (car x) '(plugin-cmd guarded mode-command mode-exit)) #t))

(define (add-entries table keys entries)
  (define-values (st old) (command-table-lookup table keys))
  (define old-entries
    (cond
      [(eq? st 'command) (if (and (list? old) (andmap pair? old)) old '())]
      [else '()]))
  (command-table-add table keys (append old-entries entries)))

(define (compile-one owner value impls mode-tables idx)
  ;; -> (values desc impls' mode-tables' idx')
  (cond
    [(procedure? value)
     (define id idx)
     (define key (cons owner id))
     (values (list 'plugin-cmd owner id)
             (hash-set impls key (command-impl 'plain value #f))
             mode-tables (add1 id))]
    [(guarded-command? value)
     (define id idx)
     (define key (cons owner id))
     (values (list 'guarded owner id)
             (hash-set impls key
                       (command-impl 'guarded (guarded-command-run value)
                                     (guarded-command-when-fn value)))
             mode-tables (add1 id))]
    [(mode-command? value)
     (define mid (mode-command-id value))
     (define-values (tbl* impls* mt* idx*)
       (compile-command-table owner (mode-command-table value)
                              impls mode-tables idx))
     (values (list 'mode-command owner mid)
             impls*
             (hash-set mt* (cons owner mid) tbl*)
             idx*)]
    [(mode-exit-command? value)
     (values '(mode-exit) impls mode-tables idx)]
    [(entry-descriptor? value)
     (values value impls mode-tables idx)]
    [else
     (raise-argument-error 'compile-one
                           "procedure? / guarded-command? / mode-command? / mode-exit-command?"
                           value)]))

(define (compile-command-table owner table impls mode-tables idx)
  (define-values (out impls* mt* idx*)
    (for/fold ([out command-table-empty] [impls impls]
               [mt mode-tables] [idx idx])
              ([b (in-list (command-table-bindings table))])
      (define keys (car b))
      (define value (cadr b))
      (define-values (desc i* m* x*)
        (compile-one owner value impls mt idx))
      (values (add-entries out keys (list (cons owner desc)))
              i* m* x*)))
  (values out impls* mt* idx*))

;;; ════════════════ hook 排序 ════════════════

(define (sort-hooks hooks)
  (define indexed
    (for/list ([h (in-list hooks)] [i (in-naturals)])
      (cons i h)))
  (map cdr
       (sort indexed
             (lambda (a b)
               (define ha (cdr a)) (define hb (cdr b))
               (cond
                 [(< (hook-priority ha) (hook-priority hb)) #t]
                 [(> (hook-priority ha) (hook-priority hb)) #f]
                 [else (< (car a) (car b))])))))

(define (hooks->table hooks)
  (for/fold ([h (hash)]) ([h* (in-list (sort-hooks hooks))])
    (define k (cons (hook-operation h*) (hook-phase h*)))
    (hash-update h k (lambda (old) (append old (list h*))) '())))

;;; ════════════════ make-program ════════════════

(define (make-program #:plugins [plugins '()]
                      #:layout-config [layout-config default-layout-config]
                      #:services [extra-services '()]
                      #:host-command-tables [host-command-tables #f]
                      #:keymap-command-tables [keymap-command-tables #f]
                      #:keymap-mode-tables [keymap-mode-tables #f]
                      #:i18n [i18n #f])
  (define impls (hash))
  (define named-descriptors (hash))
  (define mode-tables (hash))
  (define command-tables (hash))
  (define idx 0)
  (define (set-named-descriptor! owner id desc)
    (set! named-descriptors (hash-set named-descriptors (cons owner id) desc)))
  (define (compile-named-command owner id value)
    (cond
      [(procedure? value)
       (set! impls (hash-set impls (cons owner id)
                              (command-impl 'plain value #f)))
       (set-named-descriptor! owner id (list 'plugin-cmd owner id))]
      [(guarded-command? value)
       (set! impls (hash-set impls (cons owner id)
                              (command-impl 'guarded
                                            (guarded-command-run value)
                                            (guarded-command-when-fn value))))
       (set-named-descriptor! owner id (list 'guarded owner id))]
      [(mode-exit-command? value)
       (set-named-descriptor! owner id '(mode-exit))]
      [(mode-command? value)
       (define-values (desc i* m* x*)
         (compile-one owner value impls mode-tables idx))
       (set! impls i*) (set! mode-tables m*) (set! idx x*)
       (set-named-descriptor! owner id desc)]
      [else
       (error 'make-program
              "named-command 必须是 procedure/guarded/mode-command/mode-exit：~a/~a"
              owner id)]))
  (for ([p (in-list plugins)])
    (define owner (plugin-spec-id p))
    (for ([kv (in-list (plugin-spec-named-commands p))])
      (compile-named-command owner (car kv) (cdr kv))))
  ;; 合并 rebuild 装配从 config/keymap 生成的有效插件命令表 / 模式表。
  (when keymap-command-tables
    (for ([(scope tbl) (in-hash keymap-command-tables)])
      (define old (hash-ref command-tables scope command-table-empty))
      (define merged
        (for/fold ([t old]) ([b (in-list (command-table-bindings tbl))])
          (add-entries t (car b) (cadr b))))
      (set! command-tables (hash-set command-tables scope merged))))
  (when keymap-mode-tables
    (for ([(key tbl) (in-hash keymap-mode-tables)])
      (set! mode-tables (hash-set mode-tables key tbl))))
  (define all-hooks (plugins->hooks plugins))
  (define action-handlers
    (for/fold ([h (hash)]) ([a (in-list (plugins->action-handlers plugins))])
      (hash-set h (car a) (cons (cadr a) (caddr a)))))
  (define input-handlers
    (for/fold ([h (hash)]) ([a (in-list (plugins->input-handlers plugins))])
      (hash-set h (car a) (cons (cadr a) (caddr a)))))
  (define all-services (append (plugins->services plugins) extra-services))
  ;; job service 名称必须全局唯一：冲突在程序装配时报错，而不是静默覆盖。
  (define service-owners
    (append
     (for*/list ([p (in-list plugins)]
                 [svc (in-list (plugin-spec-services p))])
       (cons (service-name svc) (plugin-spec-id p)))
     (for/list ([svc (in-list extra-services)])
       (cons (service-name svc) 'host))))
  (for/fold ([seen (hash)]) ([kv (in-list service-owners)])
    (define kind (car kv))
    (define owner (cdr kv))
    (cond
      [(hash-has-key? seen kind)
       (error 'make-program "job service 冲突：~a（owners: ~a）"
              kind (list (hash-ref seen kind) owner))]
      [else (hash-set seen kind owner)]))
  (program plugins all-hooks (hooks->table all-hooks)
           command-tables mode-tables impls
           action-handlers (plugins->view-scopes plugins)
           (plugins->display-scopes plugins)
           layout-config all-services (make-service-registry all-services)
           extra-services input-handlers
           (plugins->theme plugins)
           host-command-tables
           named-descriptors
           i18n))
