#lang racket

;;; edit-tui/model/plugin.rkt —— 插件 / hook 纯描述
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

(require "../api.rkt")

(provide (struct-out hook)
         (struct-out doc-binding)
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
         plugins->display-scopes
         plugins->action-handlers
         plugins->services
         plugins->input-handlers
         plugins->theme
         plugins->help-lines)

(struct hook
  (owner id operation phase priority fn)
  #:transparent)

;; 插件为派生文档提供的独立扩展绑定：把 mirror / proxy 文档映射到源文档，
;; 并提供双向词翻译。completion / docs 只依赖这个通用绑定，不写死具体插件。
(struct doc-binding
  (source-doc-id         ; 用于分析 / 文档查询的源文档 id
   mode                  ; 该绑定下的有效语言 mode
   word->source          ; mirror word -> source word
   word->mirror)         ; source word -> mirror word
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
  (id state hooks commands command-scope view-scopes display-scopes
      sync overlays key-owner doc-binding action-handlers services
      handle-job handle-timer handle-face
      input-handlers theme help-lines)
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
                     #:display-scopes [display-scopes '()]
                     #:sync [sync #f]
                     #:overlays [overlays #f]
                     #:key-owner [key-owner #f]
                     #:doc-binding [doc-binding #f]
                     #:actions [actions '()]
                     #:services [services '()]
                     #:handle-job [handle-job #f]
                     #:handle-timer [handle-timer #f]
                     #:handle-face [handle-face #f]
                     #:input-handlers [input-handlers '()]
                     #:theme [theme '()]
                     #:help-lines [help-lines '()])
  (unless (symbol? id) (raise-argument-error 'make-plugin "symbol?" id))
  (unless (symbol? command-scope) (raise-argument-error 'make-plugin "symbol?" command-scope))
  (when (and commands (not (command-table-or-groups? commands)))
    (raise-argument-error 'make-plugin "commands 要是 #f / command-table / command-group 列表" commands))
  (unless (hash? view-scopes) (raise-argument-error 'make-plugin "hash?" view-scopes))
  (unless (and (list? display-scopes)
               (andmap (lambda (x) (and (list? x) (= (length x) 2))) display-scopes))
    (raise-argument-error 'make-plugin
                          "(listof (list key scope))"
                          display-scopes))
  (for ([h (in-list hooks)])
    (unless (eq? (hook-owner h) id)
      (error 'make-plugin "hook owner ~a 必须等于 plugin id ~a" (hook-owner h) id)))
  (plugin-spec id state hooks commands command-scope view-scopes display-scopes
               sync overlays key-owner doc-binding actions services
               handle-job handle-timer handle-face input-handlers theme help-lines))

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

(define (plugins->display-scopes plugins)
  ;; -> (list (list owner key scope))
  (append*
   (for/list ([p (in-list plugins)])
     (define id (plugin-spec-id p))
     (for/list ([kv (in-list (plugin-spec-display-scopes p))])
       (list id (car kv) (cadr kv))))))

(define (plugins->action-handlers plugins)
  (for/fold ([al '()]) ([p (in-list plugins)])
    (define id (plugin-spec-id p))
    (append al (for/list ([a (in-list (plugin-spec-action-handlers p))])
                 (list (car a) id (cdr a))))))

(define (plugins->services plugins)
  (append* (for/list ([p (in-list plugins)])
             (plugin-spec-services p))))

(define (plugins->input-handlers plugins)
  (for/fold ([al '()]) ([p (in-list plugins)])
    (define id (plugin-spec-id p))
    (append al (for/list ([kv (in-list (plugin-spec-input-handlers p))])
                 (list (car kv) id (cdr kv))))))

(define (plugins->theme plugins)
  (append* (for/list ([p (in-list plugins)])
             (plugin-spec-theme p))))

(define (plugins->help-lines plugins)
  (append* (for/list ([p (in-list plugins)])
             (plugin-spec-help-lines p))))
