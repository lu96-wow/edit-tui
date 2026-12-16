#lang racket

;;; edit-tui/editor/state.rkt —— editor core + host app state
;;;
;;; editor-core    文档 / 布局 / 插件状态：editor 操作面真正拥有的状态。
;;; editor-session 输入栏 / placement / 鼠标 / job / quit / flash：host 会话状态。
;;; app-state      host 顶层状态：editor-core + editor-session。
;;;
;;; 多编辑区：layout 是当前合成 frame（chrome + current area）；
;;; areas 只保存非当前编辑区的 editor-only layout。
;;;
;;; accessor / update helper 同时接受 app-state 和 editor-core：
;;;   · 读 core 字段：从 app-state 取 editor，或直接读 core。
;;;   · 写 core 字段：app-state 保留 session，core 直接返回新 core。
;;;   · 写 session 字段：必须有 app-state；core 不能承载 host 会话。
;;;
;;; 这样 editor 内部仍只依赖 core；host / feature / command 可以传 app-state，
;;; 操作面更新 core 时不会碰 session。

(require "../core/job/api.rkt"
         "../core/layout/config.rkt"
         "resource.rkt")

(provide (struct-out app-state)
         (struct-out editor-core)
         (struct-out editor-session)
         (struct-out select-drag)
         make-app-state
         state-core
         state-session

         ;; core accessor / update
         state-plugin-states
         state-workspace-root
         state-resources
         state-layout
         state-areas
         state-current-area
         state-area-slot
         state-layout-config
         state-view-scopes
         state-screen
         state-next-doc-id
         state-next-view-id
         state-next-pane-id
         state-with-plugin-states
         state-with-workspace-root
         state-with-resources
         state-with-layout
         state-with-areas
         state-with-current-area
         state-with-area-slot
         state-with-layout-config
         state-with-view-scopes
         state-with-screen
         state-with-next-doc-id
         state-with-next-view-id
         state-with-next-pane-id

         ;; session accessor / update
         state-pending
         state-pending-scope
         state-quit?
         state-save-session?
         state-flash
         state-drag
         state-select-drag
         state-find
         state-placement
         state-command-mode
         state-input
         state-input-seed
         state-jobs
         state-errors
         state-async?
         state-with-pending
         state-with-pending-scope
         state-clear-pending
         state-with-quit
         state-with-save-session
         state-with-flash
         state-clear-flash
         state-with-drag
         state-with-select-drag
         state-with-find
         state-with-placement
         state-with-command-mode
         state-clear-command-mode
         state-with-input
         state-with-jobs
         state-with-errors
         state-with-async

         state-plugin-state
         state-set-plugin-state
         state-resource-for-doc
         state-doc-mode
         state-opened-paths)

;; 鼠标文本拖选：选择留在按下的 pane / view 里。
(struct select-drag (pane-id view-id) #:transparent)

;; editor 核心按归属分组：
;;   plugin-states : 各插件的不透明纯值，按 plugin id 隔离
;;   documents     : workspace root / 已打开 resources / doc + view id 分配器
;;   frame         : 当前布局 + 多编辑区 + layout 配置 / scope / screen / pane id
(struct editor-documents
  (workspace-root  ; normalized absolute path | #f：resources 相对路径的基准
   resources       ; resources：已打开文档
   next-doc-id     ; 新文档使用的 doc id（user / derived）
   next-view-id)   ; 新 view 使用的 view id
  #:transparent)

(struct editor-frame
  (layout          ; layout | #f：当前合成 frame（chrome + current area）
   areas           ; hash area-id -> editor-area：只保存非当前编辑区
   current-area    ; area-id | #f
   area-slot       ; area-slot | #f：frame 中 current area 子树的位置
   layout-config   ; layout-config：具体 kind 规则（宿主选择）
   view-scopes     ; hash view-id/pane-id -> command scope
   screen          ; rect | #f
   next-pane-id)  ; 新 split 使用的 pane id
  #:transparent)

;; editor 核心：只由 editor 操作面解释。
(struct editor-core
  (plugin-states   ; hash: plugin-id -> opaque pure value
   documents       ; editor-documents
   frame)          ; editor-frame
  #:transparent)

;; host 会话按正交轴分组：
;;   modal   : #f | 'input | modal-placement | modal-command
;;   pointer : #f | pointer-drag | pointer-select
;; input 是 input-state 的持久 seed：modal 退出后仍保留，下一次 open 直接复用。
;; 每个轴内部互斥；不同轴可以同时存在（例如 find + select-drag）。
(struct modal-placement (value) #:transparent)
(struct modal-command (value) #:transparent)
(struct pointer-drag (value) #:transparent)
(struct pointer-select (value) #:transparent)

;; host 会话：输入 / placement / 鼠标 / job / quit / flash。
(struct editor-session
  (pending         ; (listof key-token)
   pending-scope   ; pending 对应的 scope key
   quit?
   flash           ; string，一次性；下一次 step 入口清空
   modal           ; #f | 'input | modal-placement | modal-command
   input           ; input-state | #f：输入栏 seed（不随 modal 退出而丢弃）
   pointer         ; #f | pointer-drag | pointer-select
   find            ; find-state | #f：当前查找会话
   jobs            ; job-ledger
   errors          ; (listof editor-error)，最新在前
   async?          ; bool：sync 阶段是否走异步 job
   save-session?)  ; bool：退出时是否写 .editdata
  #:transparent)

;; host 顶层状态：editor 只操作 editor，session 只由 host/base feature 改。
(struct app-state (editor session) #:transparent)

(define (make-app-state
         #:plugin-states [plugin-states (hash)]
         #:workspace-root [workspace-root #f]
         #:pending [pending '()]
         #:pending-scope [pending-scope #f]
         #:quit? [quit? #f]
         #:save-session? [save-session? #t]
         #:flash [flash ""]
         #:screen [screen #f]
         #:layout-config [layout-config empty-layout-config]
         #:layout [layout #f]
         #:areas [areas (hash)]
         #:current-area [current-area #f]
         #:area-slot [area-slot #f]
         #:view-scopes [view-scopes (hash)]
         #:drag [drag #f]
         #:find [find #f]
         #:next-doc-id [next-doc-id 10]
         #:next-view-id [next-view-id 10]
         #:next-pane-id [next-pane-id 100]
         #:resources [resources empty-resources]
         #:placement [placement #f]
         #:input [input #f]
         #:select-drag [select-drag #f]
         #:jobs [jobs empty-job-ledger]
         #:errors [errors '()]
         #:async? [async? #f])
  (define modal
    (cond
      [input 'input]
      [placement (modal-placement placement)]
      [else #f]))
  (define pointer
    (cond
      [drag (pointer-drag drag)]
      [select-drag (pointer-select select-drag)]
      [else #f]))
  (app-state
   (editor-core
    plugin-states
    (editor-documents workspace-root resources next-doc-id next-view-id)
    (editor-frame layout areas current-area area-slot layout-config
                  view-scopes screen next-pane-id))
   (editor-session pending pending-scope quit? flash modal input pointer find
                   jobs errors async? save-session?)))

;;; ════════════════ state dispatch ════════════════

(define (state-core state)
  (cond
    [(app-state? state) (app-state-editor state)]
    [(editor-core? state) state]
    [else
     (raise-argument-error 'state-core "app-state? or editor-core?" state)]))

(define (state-session state)
  (cond
    [(app-state? state) (app-state-session state)]
    [(editor-core? state) #f]
    [else
     (raise-argument-error 'state-session "app-state? or editor-core?" state)]))

(define empty-session
  (editor-session '() #f #f "" #f #f #f #f empty-job-ledger '() #f #t))

(define (session-of state)
  (or (state-session state) empty-session))

(define (state-with-core state core)
  (cond
    [(app-state? state) (struct-copy app-state state [editor core])]
    [else core]))

(define (state-with-session state session)
  (cond
    [(app-state? state) (struct-copy app-state state [session session])]
    [else
     (error 'state-with-session
            "session 字段只存在于 app-state，收到：~a" state)]))

;;; ════════════════ core accessor / update ════════════════

(define (state-plugin-states state)
  (editor-core-plugin-states (state-core state)))

(define (state-documents state)
  (editor-core-documents (state-core state)))
(define (state-frame state)
  (editor-core-frame (state-core state)))

(define (state-workspace-root state)
  (editor-documents-workspace-root (state-documents state)))
(define (state-resources state)
  (editor-documents-resources (state-documents state)))
(define (state-next-doc-id state)
  (editor-documents-next-doc-id (state-documents state)))
(define (state-next-view-id state)
  (editor-documents-next-view-id (state-documents state)))

(define (state-layout state)
  (editor-frame-layout (state-frame state)))
(define (state-areas state)
  (editor-frame-areas (state-frame state)))
(define (state-current-area state)
  (editor-frame-current-area (state-frame state)))
(define (state-area-slot state)
  (editor-frame-area-slot (state-frame state)))
(define (state-layout-config state)
  (editor-frame-layout-config (state-frame state)))
(define (state-view-scopes state)
  (editor-frame-view-scopes (state-frame state)))
(define (state-screen state)
  (editor-frame-screen (state-frame state)))
(define (state-next-pane-id state)
  (editor-frame-next-pane-id (state-frame state)))

(define (update-documents state f)
  (state-with-core
   state
   (struct-copy editor-core (state-core state)
                [documents (f (state-documents state))])))
(define (update-frame state f)
  (state-with-core
   state
   (struct-copy editor-core (state-core state)
                [frame (f (state-frame state))])))

(define (state-with-plugin-states state plugin-states)
  (state-with-core
   state
   (struct-copy editor-core (state-core state)
                [plugin-states plugin-states])))

(define (state-with-workspace-root state workspace-root)
  (update-documents
   state (λ (d) (struct-copy editor-documents d [workspace-root workspace-root]))))
(define (state-with-resources state resources)
  (update-documents
   state (λ (d) (struct-copy editor-documents d [resources resources]))))
(define (state-with-next-doc-id state next-doc-id)
  (update-documents
   state (λ (d) (struct-copy editor-documents d [next-doc-id next-doc-id]))))
(define (state-with-next-view-id state next-view-id)
  (update-documents
   state (λ (d) (struct-copy editor-documents d [next-view-id next-view-id]))))

(define (state-with-layout state layout)
  (update-frame
   state (λ (f) (struct-copy editor-frame f [layout layout]))))
(define (state-with-areas state areas)
  (update-frame
   state (λ (f) (struct-copy editor-frame f [areas areas]))))
(define (state-with-current-area state current-area)
  (update-frame
   state (λ (f) (struct-copy editor-frame f [current-area current-area]))))
(define (state-with-area-slot state area-slot)
  (update-frame
   state (λ (f) (struct-copy editor-frame f [area-slot area-slot]))))
(define (state-with-layout-config state layout-config)
  (update-frame
   state (λ (f) (struct-copy editor-frame f [layout-config layout-config]))))
(define (state-with-view-scopes state view-scopes)
  (update-frame
   state (λ (f) (struct-copy editor-frame f [view-scopes view-scopes]))))
(define (state-with-screen state screen)
  (update-frame
   state (λ (f) (struct-copy editor-frame f [screen screen]))))
(define (state-with-next-pane-id state next-pane-id)
  (update-frame
   state (λ (f) (struct-copy editor-frame f [next-pane-id next-pane-id]))))

;;; ════════════════ session accessor / update ════════════════

(define (state-pending state)
  (editor-session-pending (session-of state)))
(define (state-pending-scope state)
  (editor-session-pending-scope (session-of state)))
(define (state-quit? state)
  (editor-session-quit? (session-of state)))
(define (state-save-session? state)
  (editor-session-save-session? (session-of state)))
(define (state-flash state)
  (editor-session-flash (session-of state)))
(define (state-drag state)
  (define p (editor-session-pointer (session-of state)))
  (and (pointer-drag? p) (pointer-drag-value p)))
(define (state-select-drag state)
  (define p (editor-session-pointer (session-of state)))
  (and (pointer-select? p) (pointer-select-value p)))
(define (state-find state)
  (editor-session-find (session-of state)))
(define (state-placement state)
  (define m (editor-session-modal (session-of state)))
  (and (modal-placement? m) (modal-placement-value m)))
(define (state-command-mode state)
  (define m (editor-session-modal (session-of state)))
  (and (modal-command? m) (modal-command-value m)))
(define (state-input state)
  (define s (session-of state))
  (and (eq? (editor-session-modal s) 'input)
       (editor-session-input s)))
(define (state-input-seed state)
  (editor-session-input (session-of state)))
(define (state-jobs state)
  (editor-session-jobs (session-of state)))
(define (state-errors state)
  (editor-session-errors (session-of state)))
(define (state-async? state)
  (editor-session-async? (session-of state)))

(define (update-session state f)
  (state-with-session state (f (session-of state))))

(define (state-with-pending state pending)
  (update-session state (λ (s) (struct-copy editor-session s [pending pending]))))
(define (state-with-pending-scope state pending-scope)
  (update-session state (λ (s) (struct-copy editor-session s [pending-scope pending-scope]))))
(define (state-clear-pending state)
  (if (and (null? (state-pending state))
           (not (state-pending-scope state)))
      state
      (state-with-pending-scope
       (state-with-pending state '()) #f)))
(define (state-with-quit state quit?)
  (update-session state (λ (s) (struct-copy editor-session s [quit? quit?]))))
(define (state-with-save-session state save-session?)
  (update-session state
                  (λ (s)
                    (struct-copy editor-session s
                                 [save-session? (and save-session? #t)]))))
(define (state-with-flash state text)
  (update-session state (λ (s) (struct-copy editor-session s [flash text]))))
(define (state-clear-flash state)
  (if (string=? (state-flash state) "")
      state
      (state-with-flash state "")))
(define (state-with-drag state drag)
  (update-session
   state
   (λ (s)
     (define p (editor-session-pointer s))
     (define p*
       (cond
         [drag (pointer-drag drag)]
         [(pointer-drag? p) #f]
         [else p]))
     (struct-copy editor-session s [pointer p*]))))
(define (state-with-select-drag state select-drag)
  (update-session
   state
   (λ (s)
     (define p (editor-session-pointer s))
     (define p*
       (cond
         [select-drag (pointer-select select-drag)]
         [(pointer-select? p) #f]
         [else p]))
     (struct-copy editor-session s [pointer p*]))))
(define (state-with-find state find)
  (update-session state (λ (s) (struct-copy editor-session s [find find]))))
(define (state-with-placement state placement)
  (update-session
   state
   (λ (s)
     (define m (editor-session-modal s))
     (define m*
       (cond
         [placement (modal-placement placement)]
         [(modal-placement? m) #f]
         [else m]))
     (struct-copy editor-session s [modal m*]))))
(define (state-with-command-mode state command-mode)
  (update-session
   state
   (λ (s)
     (define m (editor-session-modal s))
     (define m*
       (cond
         [command-mode (modal-command command-mode)]
         [(modal-command? m) #f]
         [else m]))
     (struct-copy editor-session s [modal m*]))))
(define (state-clear-command-mode state)
  (state-clear-pending (state-with-command-mode state #f)))
(define (state-with-input state input)
  (update-session
   state
   (λ (s)
     (define m (editor-session-modal s))
     (define m*
       (cond
         [input 'input]
         [(eq? m 'input) #f]
         [else m]))
     (struct-copy editor-session s [modal m*] [input input]))))
(define (state-with-jobs state jobs)
  (update-session state (λ (s) (struct-copy editor-session s [jobs jobs]))))
(define (state-with-errors state errors)
  (update-session state (λ (s) (struct-copy editor-session s [errors errors]))))
(define (state-with-async state async?)
  (update-session state (λ (s) (struct-copy editor-session s [async? async?]))))

;;; ════════════════ plugin-state ════════════════

(define (state-plugin-state state owner)
  (hash-ref (state-plugin-states state) owner #f))

(define (state-set-plugin-state state owner value)
  (state-with-plugin-states
   state
   (hash-set (state-plugin-states state) owner value)))

;;; ════════════════ resource 查询 ════════════════

(define (state-resource-for-doc state did)
  (and did (resources-find-doc (state-resources state) did)))

(define (state-doc-mode state did)
  (define r (state-resource-for-doc state did))
  (and r (resource-mode r)))

(define (state-opened-paths state)
  (resources-opened-paths (state-resources state)))
