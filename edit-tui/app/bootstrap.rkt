#lang racket

;;; edit-tui/app/bootstrap.rkt —— 纯初始 world 装配
;;;
;;; 装配层（composition root）可以知道默认功能与默认布局；
;;; core 本身只按 (owner, key) 管理显示资源，不认识 docs/completion 等具体名字。

(require (except-in racket/list range)
         "../core/api.rkt"
         "../core/layout/api.rkt"
         "../core/pane/api.rkt"
         "../core/projection/api.rkt"
         "../core/model/doc.rkt"
         "../core/model/view.rkt"
         "../core/model/store.rkt"
         "../core/model/resource.rkt"
         "../core/model/session.rkt"
         "../core/model/frame.rkt"
         "../core/model/world.rkt"
         "../core/model/query.rkt"
         "../core/model/mode.rkt"
         "../core/model/plugin.rkt"
         "../core/model/program.rkt"
         "../config/layout.rkt"
         "../rebuild/config/settings.rkt"
         "../rebuild/messages/core.rkt"
         "../rebuild/keymap/core.rkt"
         "../rebuild/keymap/help.rkt"
         "../rebuild/keymap/host.rkt"
         "../rebuild/keymap/plugin.rkt"
         "../core/ops/session.rkt"
         "../core/ops/area.rkt"
         "../core/ops/projection.rkt"
         "../core/ops/display.rkt")

(provide editor-doc-id editor-vid bootstrap)

;; 初始用户 buffer / view 为默认装配的第一个分配 id；显示面板一律按
;; display owner/key 查询（q-display-doc-id-for / q-display-view-id-for）。
(define editor-doc-id 1) (define editor-vid 1)
(define help-buffer-name "*help*")

(define (bootstrap #:plugins [plugins '()]
                   #:workspace-root [workspace-root (resource-normalize-path (current-directory))]
                   #:initial-text [initial-text ""]
                   #:initial-name [initial-name ""]
                   #:initial-path [initial-path #f]
                   #:initial-resource? [initial-resource? (not (string=? initial-name ""))]
                   #:screen [screen (rect 0 0 80 24)]
                   #:async? [async? #f]
                   #:help-lines [help-lines #f]
                   #:host-command-tables [host-command-tables #f]
                   #:keymap-command-tables [keymap-command-tables #f]
                   #:keymap-mode-tables [keymap-mode-tables #f]
                   #:i18n [i18n #f]
                   #:services [services '()])
  ;; 默认从源码 config/ 装配 i18n / 有效 keymap / 命令表 / help；
  ;; 显式传入的装配结果（edit.rkt / 测试）优先。
  (define base-settings (load-settings))
  (define plugin-ids (map plugin-spec-id plugins))
  (define settings*
    (hash-set base-settings 'plugins
              (for/hash ([id (in-list (hash-keys (hash-ref base-settings 'plugins)))])
                (values id (and (memq id plugin-ids) #t)))))
  (define i18n* (or i18n (make-i18n settings*)))
  (define-values (km* _km-warnings) (build-effective-keymap settings*))
  (define host-tables*
    (or host-command-tables (build-host-command-tables km*)))
  (define keymap-tables*
    (or keymap-command-tables (build-plugin-command-tables km*)))
  (define mode-tables*
    (or keymap-mode-tables (build-plugin-mode-tables km*)))
  (define help-lines*
    (or help-lines (generate-help-lines km* i18n*)))
  (define program (make-program #:plugins plugins #:services services
                                #:host-command-tables host-tables*
                                #:keymap-command-tables keymap-tables*
                                #:keymap-mode-tables mode-tables*
                                #:i18n i18n*))
  (define help-full-text (string-join help-lines* "\n"))
  ;; 1. 用户文档 + 默认 view：由 core store 顺序分配 id（editor = 1）。
  (define st0 empty-store)
  (define-values (ed-did st1) (store-alloc-doc-id st0))
  (define-values (st2 ed-doc0)
    (store-add-doc st1 ed-did (make-doc ed-did 'user initial-name initial-text)))
  (define-values (ed-vid st3) (store-alloc-view-id st2))
  (define-values (st4 _ed-view)
    (store-add-view st3 ed-vid (make-view ed-vid ed-did)))
  ;; 2. 基础 world：session 与布局稍后填充。
  (define w0
    (make-world #:store st4
                #:workspace-root workspace-root
                #:session (make-session)
                #:plugins (program-initial-plugin-states program)))
  ;; 3. 默认显示资源：owner + key 定位，core 分配 doc/view。
  (define-values (w1 status-disp)
    (display-ensure! w0 'core 'status #:name "*status*"))
  (define-values (w2 filetree-disp)
    (display-ensure! w1 'filetree 'main #:name "*filetree*"))
  (define-values (w3 resources-disp)
    (display-ensure! w2 'resources 'main #:name "*resources*"))
  (define-values (w4 input-disp)
    (display-ensure! w3 'core 'input #:name "*input*"))
  (define-values (w5 completion-disp)
    (display-ensure! w4 'completion 'main #:name "*completion*"))
  (define-values (w6 docs-disp)
    (display-ensure! w5 'docs 'main #:name "*docs*"))
  (define-values (w7 errors-disp)
    (display-ensure! w6 'core 'errors #:name "*errors*"))
  (define-values (w8 help-disp)
    (display-ensure! w7 'core 'help #:name help-buffer-name
                     #:role 'system #:text help-full-text))
  (define status-v (q-display-view-id w8 status-disp))
  (define filetree-v (q-display-view-id w8 filetree-disp))
  (define resources-v (q-display-view-id w8 resources-disp))
  (define input-v (q-display-view-id w8 input-disp))
  (define errors-v (q-display-view-id w8 errors-disp))
  (define docs-v (q-display-view-id w8 docs-disp))
  ;; 初始布局：editor + sidebar + status + docs + errors(hidden)
  (define editor-pane
    (make-pane 'editor 'editor #:views (list ed-vid) #:active ed-vid
               #:borders '(up down left right)))
  (define l0
    (make-layout #:root (make-leaf 'editor)
                 #:panes (hash 'editor editor-pane)
                 #:focus 'editor))
  (define sidebar-pane
    (make-pane 'sidebar 'sidebar #:views (list filetree-v resources-v)
               #:active filetree-v #:fixed-w 24 #:borders '(right)))
  (define-values (l1 ok1) (layout-pane-attach l0 'editor 'left sidebar-pane))
  (unless ok1 (error 'bootstrap "sidebar attach failed"))
  (define status-pane
    (make-pane 'status 'status #:views (list status-v input-v)
               #:active status-v #:fixed-h 1))
  (define-values (l2 ok2) (layout-pane-attach l1 'editor 'down status-pane))
  (unless ok2 (error 'bootstrap "status attach failed"))
  (define docs-pane
    (make-pane 'docs 'docs #:views (list docs-v) #:active docs-v
               #:borders '(up down left right)))
  (define-values (l3 ok3) (layout-pane-attach l2 'editor 'down docs-pane #:ratio 4/5))
  (unless ok3 (error 'bootstrap "docs attach failed"))
  (define errors-pane
    (make-pane 'errors 'errors #:views (list errors-v) #:active errors-v
               #:borders '(up down left right)))
  (define-values (l4 ok4) (layout-pane-attach l3 'editor 'down errors-pane #:ratio 4/5))
  (unless ok4 (error 'bootstrap "errors attach failed"))
  (define-values (l5 hidden?) (layout-pane-hide l4 screen 'errors
                                                #:config default-layout-config))
  (define l (if hidden? l5 l4))
  ;; view scopes：program 显式 view-scopes + display-scopes（按 owner/key 解析 view-id）+ errors
  (define scopes
    (for/fold ([h (hash-set (program-view-scopes program) errors-v 'errors)])
              ([entry (in-list (program-display-scopes program))])
      (define owner (list-ref entry 0))
      (define key (list-ref entry 1))
      (define scope (list-ref entry 2))
      (define vid (q-display-view-id-for w8 owner key))
      (if vid (hash-set h vid scope) h)))
  (define prebuilt-areas
    (for/hash ([aid (in-range 10)]
               #:unless (= aid 1))
      (values aid (make-empty-editor-area aid (layout-next-split-id l)))))
  (define frame
    (make-frame #:layout l
                #:areas prebuilt-areas
                #:current-area 1
                #:area-slot (area-slot-for-editor l 'editor)
                #:layout-config default-layout-config
                #:view-scopes scopes
                #:screen screen
                #:next-pane-id 100))
  (define seed
    (make-input-state #:pane-id 'status #:input-view input-v #:status-view status-v))
  (define session
    (make-session #:input-seed seed #:async? async?))
  ;; initial resource
  (define ed-doc (q-doc w8 ed-did))
  (define mode (doc-mode-for initial-path initial-text))
  (define resources*
    (if initial-resource?
        (resources-add
         empty-resources
         (make-resource ed-did ed-did
                        (and initial-path (resource-normalize-path initial-path))
                        initial-name mode (doc-content-version ed-doc)))
        empty-resources))
  (define world0
    (world-with-session
     (world-with-frame
      (world-with-resources w8 resources*)
      frame)
     session))
  (values program (world-sync-view-sizes! world0)))
