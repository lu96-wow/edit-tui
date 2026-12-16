#lang racket

;;; edit-tui/host/input/dispatch.rkt —— key token -> command
;;;
;;; 输入层只做四件事：
;;;   1. 根据 focus 选有序 scope；
;;;   2. 把每层 scope 的 plugin 命令表 + host 内置表拼成表列表；
;;;   3. 处理 pending 多键序列，并记住 pending 属于哪组 scope；
;;;   4. 执行命令，或回落到 self-insert / flash。
;;;
;;; input / placement 仍是独占模式：它们直接替换整组表，不叠加 global。

(require racket/match
         racket/string
         "../../core/command/api.rkt"
         "../../editor/host-api.rkt"
         "../../editor/error.rkt"
         "../../features/input/api.rkt"
         "../../features/placement/api.rkt"
         "../../features/find/api.rkt"
         "../../features/replace/api.rkt"
         "../prompt.rkt"
         "../keymap.rkt"
         "../help.rkt"
         "scope.rkt")

(provide dispatch-key)

;;; ════════════════ 表 ════════════════

;; host 表也统一成 leaf = ((owner . command) ...)；owner #f = host 命令。
(define (tag-host-command-table table)
  (command-table-from-bindings
   (for/list ([b (in-list (command-table-bindings table))])
     (list (car b) (list (cons #f (cadr b)))))))

(define input-command-table* (tag-host-command-table editor-input-command-table))
(define placement-command-table* (tag-host-command-table placement-command-table))

(define tagged-host-tables
  (for/hash ([scope (in-list '(global editor filetree resources docs))])
    (values scope (tag-host-command-table (host-command-table-for-scope scope)))))

(define (host-table-for-scope scope)
  (hash-ref tagged-host-tables scope
            (λ () (tag-host-command-table command-table-empty))))

(define (focus-resource ed state)
  (and (eq? (editor-focus-pane-kind state) 'editor)
       (editor-resource-for-view ed state (editor-focus-view-id state))))

(define (pane-tables ed scope)
  (list (editor-command-table ed scope)
        (host-table-for-scope scope)))

(define (editor-tables ed resource)
  (define mode (and resource (resource-mode resource)))
  (define stack (and resource (resource-command-stack resource)))
  (append
   ;; mode-specific plugin 命令优先于通用 editor 命令。
   (if mode (list (editor-command-table ed mode)) '())
   (list (editor-command-table ed 'editor))
   ;; resource 自己的 stack 替换 host editor 表；没有 stack 时用默认 editor 表。
   (if stack
       (for/list ([t (in-list (command-table-stack-tables stack))])
         (tag-host-command-table t))
       (list (host-table-for-scope 'editor)))))

(define (command-context ed state)
  (define focus (focus-command-scope state))
  (define owner (active-key-owner ed state))
  (define resource (and (eq? focus 'editor) (focus-resource ed state)))
  (list owner focus
        (and resource (resource-id resource))
        (and resource (resource-mode resource))))

(define (normal-command-tables ed state context)
  (match-define (list owner focus _resource-id _mode) context)
  (define resource (and (eq? focus 'editor) (focus-resource ed state)))
  (define base
    (if (eq? focus 'editor)
        (editor-tables ed resource)
        (pane-tables ed focus)))
  (append
   ;; overlay owner（completion）叠在 focus 之上；unbound 仍会落到 focus。
   (if (and owner (not (memq owner (list focus 'global))))
       (pane-tables ed owner)
       '())
   base
   (if (eq? focus 'global)
       '()
       (pane-tables ed 'global))))

;;; ════════════════ 命令执行 ════════════════

(define (need-view state)
  (editor-focus-view-id state))

(define (editor-focused? state)
  (eq? (editor-focus-pane-kind state) 'editor))

(define (flash state text)
  (values (state-with-flash state text) '()))

(define (plugin-ps state owner)
  (and owner (state-plugin-state state owner)))

(define (write-command-ps state owner ps)
  (if owner (state-set-plugin-state state owner ps) state))

(define (plugin-command-failure state owner e)
  (state-record-exception
   (state-with-flash
    state (format "plugin ~a command failed: ~a" owner (exn-message e)))
   'error 'command owner 'plugin-command e))

(define (run-command ed state vid owner value)
  (define ps (plugin-ps state owner))
  (cond
    ;; 插件 commands 是普通过程：(ed state ps -> values state' ps' actions)
    ;; host 旧命令（input / placement）仍是 (ed state)；它们 owner = #f。
    [(plugin-command? value)
     (unless owner
       (error 'run-command "plugin-command 缺少 owner：~a" value))
     (with-handlers ([exn:fail?
                      (λ (e)
                        (values (plugin-command-failure state owner e) '()))])
       (define-values (state* ps* actions*)
         ((plugin-command-fn value) ed state ps))
       (values (write-command-ps state* owner ps*) actions*))]
    [(procedure? value)
     ;; 宿主遗留命令（input / placement）仍然是 raw procedure，owner = #f。
     (if owner
         (error 'run-command "raw plugin command 未包装：~a" value)
         (value ed state))]
    [(guarded-command? value)
     (with-handlers ([exn:fail?
                      (λ (e)
                        (values (state-record-exception
                                 (state-with-flash
                                  state
                                  (format "command failed: ~a" (exn-message e)))
                                 'error 'command owner 'guarded-command e)
                                '()))])
       (define-values (state* ps* actions*)
         ((guarded-command-run value) ed state ps))
       (values (write-command-ps state* owner ps*) actions*))]
    [(mode-command? value)
     (values (state-with-flash
              (state-with-command-mode state value)
              (format "~a mode: C-b exits" (mode-command-id value)))
             '())]
    [(mode-exit-command? value)
     (values (state-with-flash (state-clear-command-mode state) "mode exited")
             '())]
    [(insert-command? value)
     (cond
       [(not vid) (flash state "insert: no focused editor view")]
       [(not (editor-focused? state)) (flash state "insert: focus is not editor")]
       [else (editor-insert! ed state vid (insert-command-text value))])]
    [(delete-command? value)
     (cond
       [(not vid) (flash state "delete: no focused editor view")]
       [(not (editor-focused? state)) (flash state "delete: focus is not editor")]
       [else (editor-delete! ed state vid (delete-command-kind value))])]
    [(move-command? value)
     (if vid
         (editor-move! ed state vid
                       (move-command-dir value)
                       (move-command-extend? value))
         (flash state "move: no focused editor view"))]
    [(scroll-command? value)
     (if vid
         (editor-scroll! ed state vid (scroll-command-which value))
         (flash state "scroll: no focused editor view"))]
    [(undo-command? value)
     (cond
       [(or (not vid) (not (editor-focused? state)))
        (flash state "undo: focus is not editor")]
       [else (editor-undo! ed state vid)])]
    [(redo-command? value)
     (cond
       [(or (not vid) (not (editor-focused? state)))
        (flash state "redo: focus is not editor")]
       [else (editor-redo! ed state vid)])]
    [(kill-line-command? value)
     (cond
       [(or (not vid) (not (editor-focused? state)))
        (flash state "kill-line: focus is not editor")]
       [else (editor-kill-line! ed state vid)])]
    [(find-command? value) (find-open-prompt! state)]
    [(find-next-command? value) (find-next! ed state)]
    [(find-prev-command? value) (find-prev! ed state)]
    [(replace-selection-command? value)
     (replace-open-prompt! ed state (replace-selection-command-mode value))]
    [(save-command? value)
     (editor-save-command ed state)]
    [(quit-command? value)
     (editor-request-quit
      ed (state-with-save-session state (quit-command-save-session? value)))]
    [(toggle-errors-command? value)
     (editor-toggle-pane! ed state 'errors)]
    [(clear-errors-command? value)
     (values (state-clear-errors state) '())]
    [(help-command? value) (editor-open-help! ed state)]
    [(toggle-line-numbers-command? value)
     (cond
       [(or (not vid) (not (editor-focused? state)))
        (flash state "line numbers: focus is not editor")]
       [else
        (define on? (editor-toggle-line-numbers! ed vid))
        (values (state-with-flash
                 state
                 (if on? "line numbers: on" "line numbers: off"))
                '())])]
    [(switch-area-command? value)
     (values (editor-switch-area state (switch-area-command-area-id value))
             '())]
    [else
     (values (state-with-flash state (format "not a command: ~a" value))
             '())]))

;;; ════════════════ lookup ════════════════

(define (command-entry-allowed? entry ed state)
  (define owner (car entry))
  (define value (cdr entry))
  (or (not (guarded-command? value))
      (with-handlers ([exn:fail? (λ (_e) #f)])
        ((guarded-command-when-fn value) ed state (plugin-ps state owner)))))

(define (leaf-allowed? value ed state)
  (cond
    [(and (list? value) (andmap pair? value))
     (for/or ([e (in-list value)])
       (command-entry-allowed? e ed state))]
    [else #t]))

;; 前缀只有在“至少一个后续命令当前可执行”时才遮蔽后面的表。
;; 否则一个所有 guard 都失败的前缀会永久挡住 host 的同键命令。
(define (prefix-has-allowed? table prefix ed state)
  (define n (length prefix))
  (for/or ([b (in-list (command-table-bindings table))])
    (define seq (car b))
    (and (>= (length seq) n)
         (equal? prefix (for/list ([i (in-range n)]) (list-ref seq i)))
         (leaf-allowed? (cadr b) ed state))))

(define (lookup-command tables seq ed state)
  (let loop ([ts tables])
    (cond
      [(null? ts) (values 'unbound #f #f)]
      [else
       (define-values (status entries) (command-table-lookup (car ts) seq))
       (case status
         [(command)
          (define hit
            (for/first ([e (in-list entries)]
                        #:when (command-entry-allowed? e ed state))
              e))
          (if hit
              (values 'command (cdr hit) (car hit))
              (loop (cdr ts)))]
         [(prefix)
          (if (prefix-has-allowed? (car ts) seq ed state)
              (values 'prefix #f #f)
              (loop (cdr ts)))]
         [else (loop (cdr ts))])])))

;;; ════════════════ step ════════════════

(define (dispatch-key ed state tok)
  (define state0 (state-clear-flash state))
  (define scopes (command-context ed state0))
  (define pending0 (state-pending state0))
  (define pending-scope0 (state-pending-scope state0))
  ;; focus / mode 改变的瞬间，前缀不再属于当前 scope：直接丢弃。
  (define state1
    (if (and (pair? pending0)
             (not (equal? pending-scope0 scopes)))
        (state-clear-pending state0)
        state0))
  (define pending (state-pending state1))
  (define seq (append pending (list tok)))
  (define mode (state-command-mode state1))
  (define tables
    (cond
      [(editor-input-active? state1) (list input-command-table*)]
      [(editor-placement-active? state1) (list placement-command-table*)]
      [mode (list (mode-command-table mode))]
      [else (normal-command-tables ed state1 scopes)]))
  (let-values ([(status value owner) (lookup-command tables seq ed state1)])
    (case status
      [(command)
       (run-command ed (state-clear-pending state1)
                    (need-view state1) owner value)]
      [(prefix)
       (values (state-with-pending-scope
                (state-with-pending state1 seq) scopes)
               '())]
      [else
       (define s1 (state-clear-pending state1))
       (define text (key-text tok))
       (define vid (need-view s1))
       (cond
         [mode
          (values (state-with-flash
                   s1
                   (format "~a mode: C-b exits" (mode-command-id mode)))
                  '())]
         [(and text (null? pending) (editor-input-active? s1))
          (editor-input-self-insert s1 tok)]
         [(and text (null? pending) vid (editor-focused? s1))
          (editor-insert! ed s1 vid text)]
         [(and text (null? pending) (not vid))
          (values (state-with-flash s1 "insert: no focused editor view") '())]
         [(and text (null? pending) (not (editor-focused? s1)))
          (values (state-with-flash s1 "insert: focus is not editor") '())]
         [else
          (values (state-with-flash
                   s1
                   (format "unbound: ~a"
                           (string-join (map key->string seq) " ")))
                  '())])])))
