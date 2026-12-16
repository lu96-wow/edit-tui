#lang racket

;;; edit-tui/plugins/docs/plugin.rkt —— docs 面板 + 异步文档服务

(require racket/match
         racket/string
         (only-in setup/dirs get-doc-search-dirs)
         "../../core/command/api.rkt"
         "../../editor/api/plugin.rkt"
         "../../editor/api/read.rkt"
         "../../editor/api/state.rkt"
         "../../editor/api/view.rkt"
         "../../editor/api/layout.rkt"
         "../../editor/api/runtime.rkt"
         "../../editor/api/edit.rkt"
         "../../lang/racket/api.rkt"
         (only-in "../../lang/c/api.rkt"
                  c-docs-lines c-identifier-at)
         "model.rkt"
         "bracket-word.rkt"
         "api.rkt")

(provide make-docs-plugin)

;; binding 的 car 是路径时表示名字来自本地文件；此时没有 xref 文档可查，
;; 本地定义由 workspace / 当前 buffer 提供。
(define (local-binding? binding)
  (and binding
       (let ([m (car binding)]) (or (path? m) (string? m)))))

;; Termux 的 PREFIX 明确带 com.termux；Linux 上不会触发 Termux 提示。
(define (termux?)
  (define p (getenv "PREFIX"))
  (and p (string-contains? p "com.termux")))

;; 只在这个标识符确实查不到文档时拼诊断，避免正常 Linux 环境多出提示。
(define (doc-env-diagnostic-lines)
  (define dirs
    (with-handlers ([exn:fail? (λ (_) '())])
      (get-doc-search-dirs)))
  (define (has-blueboxes? d)
    (with-handlers ([exn:fail? (λ (_) #f)])
      (file-exists? (build-path d "blueboxes.rktd"))))
  (append
   (list "Racket 文档目录：")
   (if (null? dirs)
       (list "  （空）")
       (for/list ([d (in-list dirs)])
         (format "  ~a ~a" d (if (directory-exists? d) "存在" "缺失"))))
   (list (format "blueboxes.rktd：~a"
                 (if (for/or ([d (in-list dirs)]) (has-blueboxes? d))
                     "存在"
                     "缺失")))
   (if (termux?)
       (list "Termux：确认 Racket 包装了文档；C 文档需要 man + man-pages。")
       '())
   (list "若文档目录存在但索引缺失：raco setup --doc-index --pkgs <pkg>")))

(define (missing-docs-lines ctx binding mods)
  (cond
    [(and binding (local-binding? binding))
     (list "── 文档 ──"
           "这是本地文件里的定义；没有可查询的库文档。")]
    [(not ctx)
     (list "── 文档 ──"
           "无法解析当前文件的 #lang / require 上下文。")]
    [(null? mods)
     (list "── 文档 ──"
           "没有找到可查询的模块（缺少 #lang / require）。")]
    [else
     (append
      (list "── 文档 ──"
            "没有找到这个标识符的库文档。")
      (doc-env-diagnostic-lines))]))

;; 查文档用的候选模块：binding 指出的模块排最前，其余来自 #lang + require。
;; 启发式反查可能漏判（binding = #f），此时让 docs-for 逐个模块试，
;; 不能直接放弃库文档。
(define (doc-modules ctx binding)
  (define base-dir (completion-context-base-dir ctx))
  (define parsed
    (with-handlers ([exn:fail? (λ (_) '())])
      (requires-of-forms (completion-context-lang ctx)
                         (completion-context-forms ctx)
                         #:base-dir base-dir)))
  (define mods (if (null? parsed) '(racket/base) parsed))
  (cond
    [(not binding) mods]
    [else
     (define bm (car binding))
     (cons bm (remove bm mods))]))

(define (docs-service payload)
  (match-define (list name path text open ws id mode) payload)
  (if (eq? mode 'c)
      (c-docs-lines name #:text text)
      (let* ([ctx (and text
                       (make-completion-context path text
                                                #:open open
                                                #:workspace ws
                                                #:id id))]
             [binding
              (and ctx
                   (with-handlers ([exn:fail? (λ (_) #f)])
                     (spec-binding-of name
                                      (completion-context-specs ctx)
                                      (completion-context-base-dir ctx)
                                      (completion-context-open ctx))))]
             ;; prefix-in / rename-in 后文档要用**原名**查；本地定义也是按原名
             ;; 写在源文件里的。
             [lookup-name (if binding (format "~a" (cadr binding)) name)]
             [local (docs-local-snippet text lookup-name ws id mode)]
             [mods (cond
                     [(not ctx) '()]
                     [(local-binding? binding) '()]
                     [else (doc-modules ctx binding)])]
             [d (and (pair? mods)
                     (with-handlers ([exn:fail? (λ (_) #f)])
                       (docs-for lookup-name #:modules mods)))])
        (append
         (list (format "~a" name))
         (if local
             (cons "── 本地定义 ──"
                   (string-split local "\n" #:trim? #f))
             '())
         (if d
             (cons "── 文档 ──"
                   (string-split (string-trim (doc->text d)) "\n"))
             (missing-docs-lines ctx binding mods))))))

(define (handle-docs-job ed state ps ev)
  (define (finish ps*)
    (values state (docs-state-apply-pending-auto-lock ps*) '()))
  (cond
    [(not (eq? (job-result-event-kind ev) 'docs)) (values state ps '())]
    [(not (docs-state? ps)) (values state ps '())]
    [else
     (define result (job-result-event-result ev))
     (cond
       [(not (equal? (docs-state-request-id ps) (job-result-event-id ev)))
        (values state ps '())]
       ;; 查询失败：已有内容时保持原内容，不把当前文档替换成错误/缺失信息。
       [(job-error? result)
        (finish (docs-state-fail-query ps))]
       [(not (and (list? result) (andmap string? result)))
        (finish (docs-state-fail-query ps))]
       [(docs-result-missing? result)
        (finish (docs-state-fail-query ps result))]
       [else
        (define prev-lines
          (if (docs-state-pending-display? ps)
              (docs-state-pending-prev-lines ps)
              (docs-state-lines ps)))
        (cond
          ;; 结果与之前内容一致：不重复入队，不刷新内容，也不重置滚动位置。
          [(equal? result prev-lines)
           (finish (docs-state-restore-pending ps))]
          [else
           (define display? (docs-state-pending-show-result? ps))
           (define ps* (docs-state-apply-pending-auto-lock
                        (docs-history-add ps result display?)))
           (when display?
             (editor-set-view-cursor! ed (docs-state-view ps*) 0 #:column 0)
             (editor-ensure! ed state (docs-state-view ps*)))
           (values state ps* '())])])]))

;; C-d f 的自动锁定跟随编辑器光标：光标离开括号范围后解锁。
;; 焦点在 docs / 其它面板时不把焦点 view 当成编辑器光标，保持锁定。
(define (prune-auto-locks ed state ps)
  (cond
    [(not (docs-state? ps)) ps]
    [(not (eq? (editor-focus-pane-kind state) 'editor)) ps]
    [else
     (define vid (editor-focus-view-id state))
     (define did (and vid (editor-view-doc-id ed vid)))
     (define line (and vid (editor-view-point-line ed vid)))
     (define col (and vid (editor-view-point-column ed vid)))
     (docs-state-prune-auto-locks ps vid did line col)]))

(define (sync-docs! ed state ps)
  (define ps0 (prune-auto-locks ed state ps))
  (cond
    [(not (docs-state? ps0)) (values state ps0)]
    [(not (docs-visible? state ps0)) (values state ps0)]
    [(= (docs-state-synced-rev ps0) (docs-state-content-rev ps0))
     ;; 内容没变：直接跳过 set-view-content，避免每帧重复比较 / 刷新。
     (values state ps0)]
    [else
     (editor-set-view-content! ed
                              (docs-state-view ps0)
                              (docs-state-lines ps0)
                              (docs-state-faces ps0))
     (values state
             (struct-copy docs-state ps0
                          [synced-rev (docs-state-content-rev ps0)]))]))

(define (toggle-command ed state ps)
  (define-values (state* actions) (editor-toggle-pane! ed state 'docs))
  (values state* ps actions))

(define (show-identifier-command ed state ps)
  (docs-lookup-current-word! ed state ps))

;; C-d f：查询当前最内层括号里的第一个词，并锁定 docs；锁定绑定到该括号范围，
;; 光标移出范围后自动取消。
(define (bracket-word-command ed state ps)
  (define vid (editor-focus-view-id state))
  (define did (and vid (editor-view-doc-id ed vid)))
  (define text (and vid (editor-view-text ed vid)))
  (define line (and vid (editor-view-point-line ed vid)))
  (define col (and vid (editor-view-point-column ed vid)))
  (define mode (or (and did (state-doc-mode state did)) 'text))
  (define hit (and text line col (bracket-word-at text mode line col)))
  (cond
    [(not hit)
     (values (state-with-flash state "docs: no bracket word") ps '())]
    [(not (docs-visible? state ps))
     (values (state-with-flash state "docs: hidden") ps '())]
    [else
     (define word (bracket-word-word hit))
     (define-values (state1 ps1 actions)
       (docs-show-name! ed state ps word #:force? #t))
     (define lock (docs-auto-lock vid did
                                  (bracket-word-open hit)
                                  (bracket-word-close hit)))
     (values state1 (docs-state-set-pending-auto-lock ps1 lock) actions)]))

(define (step-docs-command ed state ps step)
  (cond
    [(not (docs-state? ps)) (values state ps '())]
    [(not (docs-current-entry ps))
     (values (state-with-flash state "docs: no doc history") ps '())]
    [else
     (define-values (ps* changed?) (docs-history-step ps step))
     (cond
       [changed?
        (define vid (docs-state-view ps*))
        (editor-set-view-cursor! ed vid 0 #:column 0)
        (editor-ensure! ed state vid)
        (values state ps* '())]
       [else
        (values (state-with-flash
                 state
                 (if (negative? step) "docs: first doc" "docs: last doc"))
                ps
                '())])]))

(define (prev-docs-command ed state ps)
  (step-docs-command ed state ps -1))

(define (next-docs-command ed state ps)
  (step-docs-command ed state ps 1))

(define (lock-docs-command ed state ps)
  (cond
    [(not (docs-state? ps)) (values state ps '())]
    [else
     (define-values (ps* ok? locked?) (docs-history-toggle-lock ps))
     (cond
       [(not ok?)
        (values (state-with-flash state "docs: no doc to lock") ps '())]
       [else
        (values (state-with-flash
                 state
                 (if locked? "docs: locked" "docs: unlocked"))
                ps*
                '())])]))

(define (make-docs-plugin #:view vid #:pane-id [pane-id 'docs])
  (make-plugin
   #:id 'docs
   #:state (empty-docs-state vid pane-id)
   #:view-scopes (hash vid 'docs)
   #:sync sync-docs!
   #:services (list (service 'docs docs-service))
   #:handle-job handle-docs-job
   #:commands
   (keys
    [(key 'x 'ctrl) (key 'd) toggle-command]
    [(key 'd 'alt) show-identifier-command]
    [(key 'd 'ctrl) (key 'left) prev-docs-command]
    [(key 'd 'ctrl) (key 'right) next-docs-command]
    [(key 'd 'ctrl) (key 'l) lock-docs-command]
    [(key 'd 'ctrl) (key 'w) show-identifier-command]
    [(key 'd 'ctrl) (key 'f) bracket-word-command])))
