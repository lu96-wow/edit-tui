#lang racket

;;; rebuild/edit-tui/model/plugin.rkt —— 插件 / hook 纯描述
;;;
;;; 插件不在注册表里“发现”，只是一个纯 spec 值：
;;;   id / initial state / hooks / commands / sync / overlay / key-owner /
;;;   job service / job-result / timer / action handlers。
;;;
;;; 回调统一是纯函数：
;;;   sync/command/action/timer/job : (caps world ps input)
;;;                                  -> (values world' ps' effects)
;;;   before hook                   : (caps world plan ps)
;;;                                  -> (values plan' ps' effects allow?)
;;;   after hook                    : (caps world change-ctx ps)
;;;                                  -> (values world' ps' effects)
;;;   overlay                       : (world ps) -> (listof overlay)
;;;   key-owner                     : (world ps) -> scope | #f
;;;   service                       : payload -> result

(require "../core/api.rkt")

(provide (struct-out hook)
         (struct-out guarded-command)
         (struct-out command-group)
         (struct-out plugin-spec)
         make-hook
         make-guarded-command
         make-plugin
         plugin-command-groups
         plugins->hooks
         plugins->states
         plugins->view-scopes
         plugins->action-handlers
         plugins->services)

(struct hook
  (owner id operation phase priority fn)
  #:transparent)

(define (make-hook #:owner owner #:id id
                   #:operation operation #:phase phase
                   #:priority [priority 0] #:fn fn)
  (unless (symbol? owner) (raise-argument-error 'make-hook "symbol?" owner))
  (unless (symbol? id) (raise-argument-error 'make-hook "symbol?" id))
  (unless (memq phase '(validate transform derive observe))
    (raise-argument-error 'make-hook "(or/c 'validate 'transform 'derive 'observe)" phase))
  (hook owner id operation phase priority fn))

(struct guarded-command (when-fn run) #:transparent)
(define (make-guarded-command #:when when-fn #:run run)
  (guarded-command when-fn run))

(struct command-group (scope table) #:transparent)

(struct plugin-spec
  (id state hooks commands command-scope view-scopes
      sync overlays key-owner action-handlers services
      handle-job handle-timer handle-face)
  #:transparent)

(define (command-table-or-groups? x)
  (or (command-table? x)
      (and (list? x) (andmap command-group? x))))

(define (make-plugin #:id id
                     #:state [state #f]
                     #:hooks [hooks '()]
                     #:commands [commands #f]
                     #:command-scope [command-scope 'global]
                     #:view-scopes [view-scopes (hash)]
                     #:sync [sync #f]
                     #:overlays [overlays #f]
                     #:key-owner [key-owner #f]
                     #:actions [actions '()]
                     #:services [services '()]
                     #:handle-job [handle-job #f]
                     #:handle-timer [handle-timer #f]
                     #:handle-face [handle-face #f])
  (unless (symbol? id) (raise-argument-error 'make-plugin "symbol?" id))
  (unless (symbol? command-scope) (raise-argument-error 'make-plugin "symbol?" command-scope))
  (when (and commands (not (command-table-or-groups? commands)))
    (raise-argument-error 'make-plugin "commands 要是 #f / command-table / command-group 列表" commands))
  (unless (hash? view-scopes) (raise-argument-error 'make-plugin "hash?" view-scopes))
  (for ([h (in-list hooks)])
    (unless (eq? (hook-owner h) id)
      (error 'make-plugin "hook owner ~a 必须等于 plugin id ~a" (hook-owner h) id)))
  (plugin-spec id state hooks commands command-scope view-scopes
               sync overlays key-owner actions services handle-job handle-timer
               handle-face))

(define (plugin-command-groups p)
  (define c (plugin-spec-commands p))
  (cond
    [(command-table? c) (list (command-group (plugin-spec-command-scope p) c))]
    [(list? c) c]
    [else '()]))

(define (plugins->hooks plugins)
  (append* (for/list ([p (in-list plugins)]) (plugin-spec-hooks p))))

(define (plugins->states plugins)
  (for/fold ([h (hash)]) ([p (in-list plugins)])
    (hash-set h (plugin-spec-id p) (plugin-spec-state p))))

(define (plugins->view-scopes plugins)
  (for/fold ([h (hash)]) ([p (in-list plugins)])
    (for/fold ([h h]) ([(k v) (in-hash (plugin-spec-view-scopes p))])
      (hash-set h k v))))

(define (plugins->action-handlers plugins)
  (for/fold ([al '()]) ([p (in-list plugins)])
    (define id (plugin-spec-id p))
    (append al (for/list ([a (in-list (plugin-spec-action-handlers p))])
                 (list (car a) id (cdr a))))))

(define (plugins->services plugins)
  (append* (for/list ([p (in-list plugins)])
             (plugin-spec-services p))))
