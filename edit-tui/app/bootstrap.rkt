#lang racket

;;; edit-tui/app/bootstrap.rkt —— engine / 初始文档 / 初始布局 / 插件装配
;;;
;;; 这里只回答“应用启动时创建什么”，不处理事件循环和渲染。
;;; 具体面板 kind 的布局装配在 app/layout.rkt；键表在 host/keymap.rkt。

(require racket/string
         "../editor/host-api.rkt"
         "../features/input/api.rkt"
         "../plugins/pair/plugin.rkt"
         "../plugins/indent/plugin.rkt"
         "../plugins/racket-color/plugin.rkt"
         "../plugins/c-color/plugin.rkt"
         "../plugins/bracket-color/plugin.rkt"
         "../plugins/layout/plugin.rkt"
         "../plugins/filetree/plugin.rkt"
         "../plugins/resources/plugin.rkt"
         "../plugins/completion/plugin.rkt"
         "../plugins/docs/plugin.rkt"
         "../plugins/bilingual/plugin.rkt"
         "../host/keymap.rkt"
         "../host/source.rkt"
         "../host/workspace.rkt"
         "../config/help/default.rkt"
         "layout.rkt")

(provide editor-vid
         status-vid
         filetree-vid
         resources-vid
         input-vid
         completion-vid
         docs-vid
         errors-vid
         make-editor-app)

;;; ════════════════ 初始文档 ════════════════

(define editor-vid 1)
(define status-vid 2)
(define filetree-vid 3)
(define resources-vid 4)
(define input-vid 5)
(define completion-vid 6)
(define docs-vid 7)
(define errors-vid 8)

;; 编辑区：0..9，默认从 1 开始。
(define default-area-id 1)
(define area-count 10)

(define (make-editor-app
         #:workspace-root [workspace-root (resource-normalize-path (current-directory))]
         #:initial-text [initial-text ""]
         #:initial-name [initial-name ""]
         #:initial-path [initial-path #f]
         #:initial-resource? [initial-resource? (not (string=? initial-name ""))])
  (define engine (make-engine))
  (void (engine-create-buffer! engine editor-vid initial-name initial-text))
  (void (engine-create-view! engine editor-vid editor-vid))
  (void (engine-create-buffer! engine status-vid "*status*" "" #:kind 'ui))
  (void (engine-create-view! engine status-vid status-vid))
  (void (engine-create-buffer! engine filetree-vid "*filetree*" "" #:kind 'ui))
  (void (engine-create-view! engine filetree-vid filetree-vid))
  (void (engine-create-buffer! engine resources-vid "*resources*" "" #:kind 'ui))
  (void (engine-create-view! engine resources-vid resources-vid))
  (void (engine-create-buffer! engine input-vid "*input*" "" #:kind 'ui))
  (void (engine-create-view! engine input-vid input-vid))
  (void (engine-create-buffer! engine completion-vid "*completion*" "" #:kind 'ui))
  (void (engine-create-view! engine completion-vid completion-vid))
  (void (engine-create-buffer! engine docs-vid "*docs*" "" #:kind 'ui))
  (void (engine-create-view! engine docs-vid docs-vid))
  (void (engine-create-buffer! engine errors-vid "*errors*" "" #:kind 'ui))
  (void (engine-create-view! engine errors-vid errors-vid))
  ;; 默认帮助 buffer：UI 文档 + 整 buffer 只读标志；不在 resources 里，C-x h 打开。
  (void (engine-create-buffer! engine help-doc-id help-buffer-name help-text
                              #:kind 'ui #:readonly? #t))
  (void (engine-create-view! engine help-view-id help-doc-id))
  ;; 从文档开头启动；避免 viewport 还没 sync 时把 top-line 锚在末尾。
  (engine-set-view-cursor! engine editor-vid 0 #:column 0)

  ;; host-owned workspace：changes hook 在同步模式直接 analysis-edit，
  ;; async 模式只做 debounce；timer 提交 workspace-analysis-edit，
  ;; 没有 changes 的全量路径由 workspace-schedule! 提交 workspace-analysis。
  (define workspace-plugin
    (make-plugin
     #:id 'workspace
     #:state empty-workspace-plugin-state
     #:hooks
     (list
      (make-hook #:owner 'workspace
                 #:id 'incremental-analysis
                 #:operation 'changes
                 #:phase 'derive
                 #:priority -100
                 #:fn
                 (λ (ctx ps)
                   (define ps*
                     (workspace-note-changes!
                      (change-context-editor ctx)
                      (change-context-state ctx)
                      ps
                      (change-context-doc-id ctx)
                      (change-context-base-version ctx)
                      (change-context-version ctx)
                      (change-context-changes ctx)))
                   (values ctx ps* '() #t))))
     #:sync workspace-schedule!
     #:services (list (service 'workspace-analysis workspace-analysis-service)
                      (service 'workspace-analysis-edit
                               workspace-analysis-edit-service))
     #:handle-timer workspace-handle-timer
     #:handle-job workspace-handle-job))

  (define plugins (list pair-plugin
                        indent-plugin
                        (make-filetree-plugin
                         #:view filetree-vid
                         #:root workspace-root)
                        (make-resources-plugin #:view resources-vid)
                        racket-color-plugin
                        c-color-plugin
                        bracket-color-plugin
                        layout-plugin
                        (make-completion-plugin #:view completion-vid)
                        (make-docs-plugin #:view docs-vid #:pane-id 'docs)
                        workspace-plugin
                        bilingual-plugin))
  (define registry (make-hook-registry (plugins->hooks plugins)))
  (define ed (make-editor #:engine engine
                          #:registry registry
                          #:plugins plugins))
  (define view-scopes
    (hash-set (plugins->view-scopes plugins) errors-vid 'errors))

  (define layout (make-editor-layout #:editor-view editor-vid
                                     #:status-views (list status-vid input-vid)
                                     #:sidebar-views (list filetree-vid resources-vid)
                                     #:docs-view docs-vid
                                     #:errors-view errors-vid))
  ;; 没有 initial-name 时只建一个空 editor buffer，不登记 resource。
  ;; 打开文件后由 host/open 创建真正的 resource。
  (define initial-mode (doc-mode-for initial-path initial-text))
  (define resources*
    (if initial-resource?
        (resources-add
         empty-resources
         (make-resource editor-vid editor-vid initial-path initial-name
                        initial-mode
                        (engine-doc-version engine editor-vid)
                        #:command-stack (mode-command-stack initial-mode)))
        empty-resources))
  ;; 编辑区：当前 frame = chrome + 当前 area（默认 1）。
  ;; 其他 area 预建成一个空 editor pane，切换时再 checkout / checkin。
  (define area-slot (area-slot-for-editor layout 'editor))
  (define area-split-base (area-base-split-id layout))
  (define area-ids (for/list ([i (in-range area-count)]
                              #:unless (= i default-area-id))
                     i))
  (define areas
    (for/hash ([aid (in-list area-ids)])
      (values aid (make-empty-editor-area aid area-split-base))))
  (define state
    (make-app-state #:plugin-states (plugins->states plugins)
                    #:workspace-root workspace-root
                    #:screen (rect 0 0 80 24)
                    #:layout layout
                    #:areas areas
                    #:current-area default-area-id
                    #:area-slot area-slot
                    #:layout-config default-layout-config
                    #:view-scopes view-scopes
                    #:next-doc-id 10
                    #:next-view-id 10
                    #:next-pane-id 100
                    #:resources resources*
                    #:input (make-input-state #:pane-id 'status
                                              #:status-view status-vid
                                              #:input-view input-vid)))
  ;; error pane 默认隐藏；C-e 打开。
  (define state1
    (let-values ([(s _actions) (editor-toggle-pane! ed state 'errors)])
      s))
  ;; 初始来源 / workspace：之后由 frame 每帧同步。
  (source-sync! ed state1)
  (workspace-sync! ed state1)
  (values ed state1))
