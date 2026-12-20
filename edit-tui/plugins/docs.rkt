#lang racket

;;; edit-tui/plugins/docs.rkt —— docs 面板 + 异步文档服务
;;;
;;; 职责：
;;;   · docs 面板状态机（FIFO 历史、锁定 / 自动锁定、失败回退）在 docs-model.rkt；
;;;   · 本文件只做 world / plugin-state / job 协议适配；
;;;   · 本地定义优先（workspace 跨 buffer + 当前 buffer），库文档 / C man 放 worker；
;;;   · 插件状态以 S-expr 存入 world，不持有 struct 身份或隐藏缓存。

(require (except-in racket/list range)
         racket/string
         (only-in setup/dirs get-doc-search-dirs)
         "../api/value.rkt"
         "../api/plugin.rkt"
         "../api/query.rkt"
         "../api/display.rkt"
         "../api/layout.rkt"
         "../api/session.rkt"
         "../api/edit.rkt"
         "../api/runtime.rkt"
         "docs-model.rkt"
         "docs-bracket.rkt"
         "../config/doc/theme.rkt"
         "../rebuild/messages/plugin.rkt"
         "../rebuild/messages/core.rkt"
         "../rebuild/messages/catalogs.rkt"
         (only-in "../api/lang/racket.rkt"
                  make-completion-context
                  completion-context-specs completion-context-base-dir
                  completion-context-open completion-context-lang completion-context-forms
                  completion-context-path completion-context-workspace completion-context-id
                  requires-of-forms spec-binding-of
                  docs-for doc->text
                  local-def workspace-local-def workspace-doc
                  identifier-at)
         (only-in "../api/lang/c.rkt"
                  c-local-def c-identifier-at c-docs-lines
                  c-lib-entry-for c-lib-entry-header
                  c-lib-entry-signature c-lib-entry-summary))

(define docs-buffer-name "*docs*")
(define docs-empty-text (hash-ref (catalog-for-locale "en") 'docs.empty-text))

(provide make-docs-plugin
         docs-service
         docs-pane-visible?
         docs-request-for-name)

;;; ════════════════ plugin state codec ════════════════

(define (decode-ps ps) (docs-sexpr->state ps))
(define (encode-ps st) (docs-state->sexpr st))

(define (docs-pane-visible? world ps)
  (define st (decode-ps ps))
  (and st (world-pane-visible? world (docs-state-pane-id st))))

(define (docs-request-for-name world name)
  (for/first ([j (in-list (job-pending (q-jobs world)))]
              #:when (and (eq? (job-kind j) 'docs)
                          (equal? (job-tag j) (list 'docs name))))
    j))

;;; ════════════════ 标识符 / 括号词 / 本地定义 ════════════════

(define (identifier-at-mode text line col mode)
  (cond
    [(not (and text line col)) #f]
    [(eq? mode 'c) (c-identifier-at text line col)]
    [else (with-handlers ([exn:fail? (lambda (_) #f)])
            (identifier-at text line col))]))

(define (snippet->lines snippet)
  (if snippet
      (string-split snippet "\n" #:trim? #f)
      '()))

(define (docs-local-snippet text name [ws #f] [id #f] [mode 'racket])
  (case mode
    [(c) (and text (c-local-def text name))]
    [else
     (define hit (and ws id (workspace-local-def ws id name)))
     (or (and hit (cdr hit))
         (and text (local-def text name)))]))

(define (local-preview-lines caps text name ws id mode)
  (define snippet (docs-local-snippet text name ws id mode))
  (cond
    [snippet
     (append (list (format "~a" name)
                   (tr caps 'docs.local-def-header))
             (snippet->lines snippet))]
    [else (list (format "~a" name)
                (tr caps 'docs.doc-header)
                (tr caps 'docs.loading-text))]))

;;; ════════════════ docs service（在 shell worker 中执行） ════════════════

(define (local-binding? binding)
  (and binding
       (let ([m (car binding)]) (or (path? m) (string? m)))))

(define (termux?)
  (define p (getenv "PREFIX"))
  (and p (string-contains? p "com.termux")))

(define (doc-env-diagnostic-lines i18n)
  (define (t key . args)
    (apply tr-i18n i18n key args))
  (define dirs
    (with-handlers ([exn:fail? (lambda (_) '())])
      (get-doc-search-dirs)))
  (define (has-blueboxes? d)
    (with-handlers ([exn:fail? (lambda (_) #f)])
      (file-exists? (build-path d "blueboxes.rktd"))))
  (define exists-text (t 'docs.env.exists))
  (define missing-text (t 'docs.env.missing))
  (append
   (list (t 'docs.env.header))
   (if (null? dirs)
       (list (t 'docs.env.empty))
       (for/list ([d (in-list dirs)])
         (t 'docs.env.dir-line d
            (if (directory-exists? d) exists-text missing-text))))
   (list (t 'docs.env.blueboxes
            (if (for/or ([d (in-list dirs)]) (has-blueboxes? d))
                exists-text
                missing-text)))
   (if (termux?)
       (list (t 'docs.env.termux))
       '())
   (list (t 'docs.env.index-hint))))

(define (missing-docs-lines i18n ctx binding mods)
  (define (t key . args)
    (apply tr-i18n i18n key args))
  (cond
    [(and binding (local-binding? binding))
     (list (t 'docs.doc-header)
           (t 'docs.missing.local))]
    [(not ctx)
     (list (t 'docs.doc-header)
           (t 'docs.missing.context))]
    [(null? mods)
     (list (t 'docs.doc-header)
           (t 'docs.missing.modules))]
    [else
     (append
      (list (t 'docs.doc-header)
            (t 'docs.missing.identifier))
      (doc-env-diagnostic-lines i18n))]))

(define (doc-modules ctx binding)
  (define base-dir (completion-context-base-dir ctx))
  (define parsed
    (with-handlers ([exn:fail? (lambda (_) '())])
      (requires-of-forms (completion-context-lang ctx)
                         (completion-context-forms ctx)
                         #:base-dir base-dir)))
  (define mods (if (null? parsed) '(racket/base) parsed))
  (cond
    [(not binding) mods]
    [else
     (define bm (car binding))
     (cons bm (remove bm mods))]))

(define (docs-service snapshot payload [cache #f])
  (define-values (name path did version mode)
    (apply values (if (>= (length payload) 6) (take payload 5) payload)))
  (define locale (and (>= (length payload) 6) (list-ref payload 5)))
  (define i18n (make-i18n-for-locale (or locale "en")))
  (define doc (q-doc snapshot did))
  (define text (and doc (doc-text doc)))
  (define open (q-open-texts snapshot))
  (define ws (q-workspace snapshot))
  (cond
    [(and doc (not (equal? (q-doc-content-version snapshot did) version)))
     (job-error "docs: doc version mismatch")]
    [(eq? mode 'c)
     (c-docs-lines name #:text text #:cache cache)]
    [else
     (define ctx
       (and text
            (make-completion-context path text
                                     #:open (open-texts->hash open)
                                     #:workspace ws
                                     #:id did)))
     (define binding
       (and ctx
            (with-handlers ([exn:fail? (lambda (_) #f)])
              (spec-binding-of name
                               (completion-context-specs ctx)
                               (completion-context-base-dir ctx)
                               (completion-context-open ctx)
                               cache))))
     (define lookup-name (if binding (format "~a" (cadr binding)) name))
     (define local (docs-local-snippet text lookup-name ws did mode))
     (define mods
       (cond
         [(not ctx) '()]
         [(local-binding? binding) '()]
         [else (doc-modules ctx binding)]))
     (define d
       (and (pair? mods)
            (with-handlers ([exn:fail? (lambda (_) #f)])
              (docs-for lookup-name #:modules mods #:cache cache))))
     (append
      (list (format "~a" name))
      (if local
          (cons (tr-i18n i18n 'docs.local-def-header)
                (snippet->lines local))
          '())
      (if d
          (cons (tr-i18n i18n 'docs.doc-header)
                (string-split (string-trim (doc->text d)) "
"))
          (missing-docs-lines i18n ctx binding mods)))]))

(define docs-service-obj (service 'docs docs-service))

;;; ════════════════ world 更新辅助 ════════════════

(define (flash w text) (flash-world w text))

;; 当前焦点文档信息。若命中 doc-binding（例如翻译 mirror），文本提取仍用
;; 焦点视图（mirror），但文档查询复用绑定指向的源文档 / mode / 资源。
;; -> (values vid focus-did focus-text binding doc-did doc-text path mode ws open)
(define (focus-doc-info caps world)
  (define vid (q-focus-view-id world))
  (define focus-did (and vid (q-view-doc-id world vid)))
  (define focus-doc (and focus-did (q-doc world focus-did)))
  (define binding
    (and focus-did (program-doc-binding (caps-program caps) world focus-did)))
  (define doc-did (if binding (doc-binding-source-doc-id binding) focus-did))
  (define doc (and doc-did (q-doc world doc-did)))
  (define res (and doc-did (q-resource-for-doc world doc-did)))
  (define mode (if binding
                   (doc-binding-mode binding)
                   (or (and res (resource-mode res)) 'text)))
  (values vid focus-did
          (and focus-doc (doc-text focus-doc))
          binding
          doc-did
          (and doc (doc-text doc))
          (and res (resource-path res))
          mode
          (q-workspace world)
          (q-open-texts world)))

(define (docs-view-id world)
  (q-display-view-id-for world 'docs 'main))

(define (reset-docs-cursor! caps world st)
  (define-values (world* disp)
    (display-ensure! world 'docs 'main #:name docs-buffer-name))
  (define vid (q-display-view-id world* (q-display-id-for world* 'docs 'main)))
  (cond
    [(not vid) (values world* '())]
    [else
     (define-values (w1 _) (display-set-cursor! world* disp 0 #:column 0))
     (surface-ensure! caps w1 vid)]))

;;; ════════════════ 查询（本地预览 + 提交 job） ════════════════

(define (show-name caps world ps name #:force? [force? #f] #:follow? [follow? #f])
  (define st-raw (decode-ps ps))
  (cond
    [(not st-raw) (values world ps '())]
    [else
     ;; 先按当前光标位置清理已离开括号范围的自动锁定，保证“状态栏显示已解锁”
     ;; 与 docs/show 使用的锁定状态一致。
     (define st0 (prune-auto-locks world st-raw))
     (define ps0 (if (equal? st0 st-raw) ps (encode-ps st0)))
     (cond
       [(not (world-pane-visible? world (docs-state-pane-id st0)))
        (values world ps0 '())]
       [else
        (define-values (vid _focus-did _focus-text binding did text path mode ws open)
          (focus-doc-info caps world))
        ;; 翻译词 -> 原词：mirror 里的词先通过 doc-binding 映射回源词，
        ;; 再直接用源文档做本地预览 / 异步查询。
        (define source-name
          (if binding
              ((doc-binding-word->source binding) name)
              name))
        (define source-name-string (format "~a" source-name))
        ;; 同一个名字已经有一个查询在跑：复用那个 request，不再重复提交
        ;;（completion 的本地首屏和完整 job 经常先后请求同一个候选）。
        ;; 必须比较 in-flight request-name，而不是当前显示的 name；锁定/后台
        ;; 查询期间两者可以不同。
        (define req-name
          (or (docs-state-request-name st0)
              (and (docs-state-request-id st0) (docs-state-name st0))))
        (define request-mode
          (cond [force? 'manual]
                [follow? 'follow]
                [else 'auto]))
        (define same-name-in-flight?
          (and (not force?)
               (docs-state-request-id st0)
               req-name
               (string=? (format "~a" req-name) source-name-string)))
        (cond
          [same-name-in-flight?
           ;; 普通自动查询在途中升级为补全联动（例如刚打开菜单后候选未变）：
           ;; 复用原 job，只把结果处理策略提升为 follow。
           (define st-upgraded
             (if (and follow? (eq? (docs-state-request-mode st0) 'auto))
                 (struct-copy docs-state st0 [request-mode 'follow])
                 st0))
           (values world (if (eq? st-upgraded st0) ps0 (encode-ps st-upgraded)) '())]
          [else
           (define cur (docs-current-entry st0))
           (define block-display?
             (and (not force?) cur (docs-entry-locked? cur)))
           (define same-name-content?
             (and (not block-display?)
                  (let ([cur-name (docs-state-name st0)])
                    (and cur-name
                         (string=? (format "~a" cur-name) source-name-string)
                         (not (equal? (docs-state-lines st0)
                                      (list (tr caps 'docs.empty-text))))))))
           (define st1
             (cond
               [block-display? (docs-state-clear-pending st0)]
               [same-name-content? (docs-state-pending-silent st0)]
               [else
                (docs-state-set-preview
                 st0 (local-preview-lines caps text source-name ws did mode))]))
           (define-values (w-cursor fx-cursor)
             (if (docs-state-pending-display? st1)
                 (reset-docs-cursor! caps world st1)
                 (values world '())))
           (cond
             [(not text)
              (define st*
                (if block-display?
                    st1
                    (docs-state-fail-query
                     st1
                     (list source-name
                           (tr caps 'docs.doc-header)
                           (tr caps 'docs.query.failed-text)))))
              (values w-cursor (encode-ps st*) fx-cursor)]
             [else
              ;; 结果到达时再按当时的锁定状态决定是否显示；这里只记录本次查询
              ;; 是否属于“自动联动”，避免查询期间解锁/加锁后仍按旧状态处理。
              (define payload (list source-name path did
                                    (q-doc-content-version world did)
                                    mode
                                    (caps-locale caps)))
              (define-values (w1 fx1 job)
                (submit-job! caps w-cursor 'docs payload (list 'docs source-name)))
              (values w1
                      (encode-ps
                       (struct-copy docs-state st1
                                    [request-id (job-id job)]
                                    [request-name source-name-string]
                                    [request-mode request-mode]))
                      (append fx-cursor fx1))])])])]))

;;; ════════════════ 命令 ════════════════

(define (toggle-pane-command caps world ps)
  (define st (decode-ps ps))
  (define pane-id (if st (docs-state-pane-id st) 'docs))
  (define-values (w fx) (world-toggle-pane! caps world pane-id))
  (values w ps fx))

(define (lookup-current-command caps world ps)
  (define-values (vid _focus-did focus-text _binding _did _text _path mode _ws _open)
    (focus-doc-info caps world))
  (define line (and vid (q-view-point-line world vid)))
  (define col (and vid (q-view-point-column world vid)))
  (define name (and focus-text line col
                    (identifier-at-mode focus-text line col mode)))
  (if name
      (show-name caps world ps name #:force? #t)
      (values (flash world (tr caps 'docs.flash.no-identifier)) ps '())))

(define (bracket-word-command caps world ps)
  (define st (decode-ps ps))
  (cond
    [(not st) (values world ps '())]
    [else
     (define-values (vid focus-did focus-text _binding _did _text _path mode _ws _open)
       (focus-doc-info caps world))
     (define line (and vid (q-view-point-line world vid)))
     (define col (and vid (q-view-point-column world vid)))
     (define hit (and focus-text line col
                      (bracket-word-at focus-text mode line col)))
     (cond
       [(not hit)
        (values (flash world (tr caps 'docs.flash.no-bracket-word)) ps '())]
       [(not (world-pane-visible? world (docs-state-pane-id st)))
        (values (flash world (tr caps 'docs.flash.hidden)) ps '())]
       [else
        (define word (bracket-word-word hit))
        (define-values (w1 ps1 fx1)
          (show-name caps world ps word #:force? #t))
        (define st1 (decode-ps ps1))
        ;; 自动锁定仍绑定焦点视图 / mirror 文档的坐标范围。
        (define lock (docs-auto-lock vid focus-did
                                     (bracket-word-open hit)
                                     (bracket-word-close hit)))
        (values w1 (encode-ps (docs-state-set-pending-auto-lock st1 lock)) fx1)])]))

(define (step-docs-command caps world ps step)
  (define st (decode-ps ps))
  (cond
    [(not st) (values world ps '())]
    [(not (docs-current-entry st))
     (values (flash world (tr caps 'docs.flash.no-history)) ps '())]
    [else
     (define-values (st* changed?) (docs-history-step st step))
     (cond
       [changed?
        (define-values (w1 fx1) (reset-docs-cursor! caps world st*))
        (values w1 (encode-ps st*) fx1)]
       [else
        (values (flash world
                       (if (negative? step)
                           (tr caps 'docs.flash.first)
                           (tr caps 'docs.flash.last)))
                ps '())])]))

(define (lock-docs-command caps world ps)
  (define st (decode-ps ps))
  (cond
    [(not st) (values world ps '())]
    [else
     (define-values (st* ok? locked?) (docs-history-toggle-lock st))
     (cond
       [(not ok?)
        (values (flash world (tr caps 'docs.flash.no-lock)) ps '())]
       [else
        (values (flash world
                       (if locked?
                           (tr caps 'docs.flash.locked)
                           (tr caps 'docs.flash.unlocked)))
                (encode-ps st*)
                '())])]))

;;; ════════════════ job handler ════════════════

(define (finish-ps st) (encode-ps (docs-state-apply-pending-auto-lock st)))

;; 查询失败/无文档：
;;   · 手动或普通查询：保留旧显示内容（锁定语义不变）；
;;   · 补全联动（follow）且当前未锁定：显示当前候选的失败结果，避免文档
;;     面板停留在上一个候选的文档上（“解锁了也不跟随”）；
;;   · 当前锁定：保持锁定条目，必要时恢复查询前的预览前内容。
(define (handle-query-failure caps world st lines)
  (define cur (docs-current-entry st))
  (define mode (or (docs-state-request-mode st) 'auto))
  (define locked-now? (and cur (docs-entry-locked? cur)))
  (define follow-display?
    (and (eq? mode 'follow) (not locked-now?)))
  (cond
    [locked-now?
     (define st* (docs-state-fail-query st #f))
     (values world (finish-ps st*) '())]
    [follow-display?
     (values world (encode-ps (docs-state-show-failure st lines)) '())]
    [else
     (values world (finish-ps (docs-state-fail-query st lines)) '())]))

(define (handle-job caps world ps ev)
  (define kind (list-ref ev 2))
  (define result (list-ref ev 3))
  (define id (list-ref ev 1))
  (define st (decode-ps ps))
  (cond
    [(not (eq? kind 'docs)) (values world ps '())]
    [(not st) (values world ps '())]
    [(not (equal? (docs-state-request-id st) id)) (values world ps '())]
    [(or (job-error? result)
         (not (and (list? result) (andmap string? result))))
     (define err-name (or (docs-state-request-name st)
                          (docs-state-name st) ""))
     (define msg
       (if (job-error? result)
           (string-append (tr caps 'docs.job.fail-prefix)
                          (format "~a" (job-error-message result)))
           (tr caps 'docs.job.invalid)))
     (define failure-lines
       (list err-name (tr caps 'docs.doc-header) msg))
     (handle-query-failure caps world st failure-lines)]
    [(docs-result-missing? result)
     (handle-query-failure caps world st result)]
    [else
     (define prev-lines
       (if (docs-state-pending-display? st)
           (docs-state-pending-prev-lines st)
           (docs-state-lines st)))
     (cond
       [(equal? result prev-lines)
        (values world (finish-ps (docs-state-restore-pending st)) '())]
       [else
        ;; 自动联动查询按结果到达时的锁定状态决定是否切显示：
        ;;   · 查询期间刚解锁 -> 结果应显示，不再永久留在旧文档上；
        ;;   · 查询期间刚锁定 -> 结果只入队，并恢复锁定前显示。
        (define mode (or (docs-state-request-mode st) 'auto))
        (define respect-lock? (not (eq? mode 'manual)))
        (define cur (docs-current-entry st))
        (define display?
          (or (not respect-lock?)
              (not (and cur (docs-entry-locked? cur)))))
        (define st-ready
          (if (and (not display?) (docs-state-pending-display? st))
              (docs-state-restore-pending st)
              st))
        (define st*
          (docs-state-apply-pending-auto-lock
           (docs-history-add st-ready result display?)))
        (define-values (w1 fx1)
          (if display?
              (reset-docs-cursor! caps world st*)
              (values world '())))
        (values w1 (encode-ps st*) fx1)])]))

;;; ════════════════ sync（内容未变时不写 view） ════════════════

(define (prune-auto-locks world st)
  (cond
    [(not (eq? (q-focus-pane-kind world) 'editor)) st]
    [else
     (define vid (q-focus-view-id world))
     (define did (and vid (q-view-doc-id world vid)))
     (define line (and vid (q-view-point-line world vid)))
     (define col (and vid (q-view-point-column world vid)))
     (docs-state-prune-auto-locks st vid did line col)]))

(define (sync-docs caps world ps)
  (define st0 (decode-ps ps))
  (cond
    [(not st0) (values world ps '())]
    [else
     (define-values (world* disp)
       (display-ensure! world 'docs 'main #:name docs-buffer-name))
     (define st1 (prune-auto-locks world* st0))
     (define ps1 (if (equal? st1 st0) ps (encode-ps st1)))
     (cond
       [(not (world-pane-visible? world* (docs-state-pane-id st1)))
        (values world* ps1 '())]
       [(= (docs-state-synced-rev st1) (docs-state-content-rev st1))
        (values world* ps1 '())]
       [else
        (define-values (w1 _changed?)
          (display-write! world* disp
                          (docs-state-lines st1)
                          (docs-state-faces st1)))
        (define st* (struct-copy docs-state st1
                                 [synced-rev (docs-state-content-rev st1)]))
        (values w1 (encode-ps st*) '())])]))

;;; ════════════════ action / plugin ════════════════

(define (docs-owner-action caps world ps payload)
  ;; (docs/show name)          -> 普通查询（保留失败回退）
  ;; (docs/show name 'follow)  -> 补全联动（未锁定时失败也跟随当前候选）
  (cond
    [(and (list? payload) (= (length payload) 2)
          (eq? (cadr payload) 'follow))
     (show-name caps world ps (car payload) #:follow? #t)]
    [else
     (show-name caps world ps payload)]))

(define (make-docs-plugin #:pane-id [pane-id 'docs]
                           #:empty-text [empty-text docs-empty-text])
  ;; worker / shell 显式持有的文档缓存（xref / bluebox / HTML / man）；
  ;; 冻结在插件 service 闭包里，不进入 world 状态。
  (define service-cache (make-hash))
  (define service-lock (make-semaphore 1))
  (define cached-service
    (service 'docs
             (lambda (snapshot payload)
               (call-with-semaphore
                service-lock
                (lambda () (docs-service snapshot payload service-cache))))))
  (define named-commands
    (list
     (cons 'docs/toggle-pane toggle-pane-command)
     (cons 'docs/lookup lookup-current-command)
     (cons 'docs/prev-entry (lambda (caps world ps) (step-docs-command caps world ps -1)))
     (cons 'docs/next-entry (lambda (caps world ps) (step-docs-command caps world ps 1)))
     (cons 'docs/toggle-lock lock-docs-command)
     (cons 'docs/query-word lookup-current-command)
     (cons 'docs/bracket-word bracket-word-command)))
  (make-plugin
   #:id 'docs
   #:state (docs-state->sexpr (empty-docs-state pane-id empty-text))
   #:theme docs-theme
   #:named-commands named-commands
   #:display-scopes (list (list 'main 'docs))
   #:actions (list (cons 'docs/show docs-owner-action))
   #:sync sync-docs
   #:services (list cached-service)
   #:handle-job handle-job))
