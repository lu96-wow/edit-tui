#lang racket

;;; edit-tui/app/bootstrap.rkt —— 纯初始 world 装配

(require (except-in racket/list range)
         "../core/api.rkt"
         "../core/layout/api.rkt"
         "../core/pane/api.rkt"
         "../core/projection/api.rkt"
         "../model/doc.rkt"
         "../model/view.rkt"
         "../model/store.rkt"
         "../model/resource.rkt"
         "../model/session.rkt"
         "../model/frame.rkt"
         "../model/world.rkt"
         "../model/mode.rkt"
         "../model/plugin.rkt"
         "../model/program.rkt"
         "../config/layout.rkt"
         "../config/help.rkt"
         "../ops/session.rkt"
         "../ops/area.rkt"
         "../ops/projection.rkt")

(provide editor-doc-id editor-vid status-doc-id status-vid
         filetree-doc-id filetree-vid resources-doc-id resources-vid
         input-doc-id input-vid completion-doc-id completion-vid
         docs-doc-id docs-vid errors-doc-id errors-vid
         help-doc-id help-vid
         bootstrap)

(define editor-doc-id 1) (define editor-vid 1)
(define status-doc-id 2) (define status-vid 2)
(define filetree-doc-id 3) (define filetree-vid 3)
(define resources-doc-id 4) (define resources-vid 4)
(define input-doc-id 5) (define input-vid 5)
(define completion-doc-id 6) (define completion-vid 6)
(define docs-doc-id 7) (define docs-vid 7)
(define errors-doc-id 8) (define errors-vid 8)
(define help-doc-id 9) (define help-vid 9)

(define (add-doc+view st did vid doc0)
  (define-values (st1 d) (store-add-doc st did doc0))
  (define v0 (make-view vid did))
  (define-values (st2 v) (store-add-view st1 vid v0))
  (values st2 d))

(define (bootstrap #:plugins [plugins '()]
                   #:workspace-root [workspace-root (resource-normalize-path (current-directory))]
                   #:initial-text [initial-text ""]
                   #:initial-name [initial-name ""]
                   #:initial-path [initial-path #f]
                   #:initial-resource? [initial-resource? (not (string=? initial-name ""))]
                   #:screen [screen (rect 0 0 80 24)]
                   #:async? [async? #f]
                   #:services [services '()])
  (define program (make-program #:plugins plugins #:services services))
  (define help-full-text
    (string-join (append help-core-lines (program-help-lines program)) "\n"))
  (define st0 empty-store)
  (define-values (st1 ed-doc)
    (add-doc+view st0 editor-doc-id editor-vid
                  (make-doc editor-doc-id 'user initial-name initial-text)))
  (define-values (st2 ignored1)
    (add-doc+view st1 status-doc-id status-vid
                  (make-doc status-doc-id 'projection "*status*" "")))
  (define-values (st3 ignored2)
    (add-doc+view st2 filetree-doc-id filetree-vid
                  (make-doc filetree-doc-id 'projection "*filetree*" "")))
  (define-values (st4 ignored3)
    (add-doc+view st3 resources-doc-id resources-vid
                  (make-doc resources-doc-id 'projection "*resources*" "")))
  (define-values (st5 ignored4)
    (add-doc+view st4 input-doc-id input-vid
                  (make-doc input-doc-id 'projection "*input*" "")))
  (define-values (st6 ignored5)
    (add-doc+view st5 completion-doc-id completion-vid
                  (make-doc completion-doc-id 'projection "*completion*" "")))
  (define-values (st7 ignored6)
    (add-doc+view st6 docs-doc-id docs-vid
                  (make-doc docs-doc-id 'projection "*docs*" "")))
  (define-values (st8 ignored7)
    (add-doc+view st7 errors-doc-id errors-vid
                  (make-doc errors-doc-id 'projection "*errors*" "")))
  (define-values (st9 ignored8)
    (add-doc+view st8 help-doc-id help-vid
                  (make-doc help-doc-id 'system help-buffer-name help-full-text
                            #:meta '((name . "help")))))
  (define st-final (struct-copy store st9 [next-doc 10] [next-view 10]))
  ;; 初始布局：editor + sidebar + status + docs + errors(hidden)
  (define editor-pane
    (make-pane 'editor 'editor #:views (list editor-vid) #:active editor-vid
               #:borders '(up down left right)))
  (define l0
    (make-layout #:root (make-leaf 'editor)
                 #:panes (hash 'editor editor-pane)
                 #:focus 'editor))
  (define sidebar-pane
    (make-pane 'sidebar 'sidebar #:views (list filetree-vid resources-vid)
               #:active filetree-vid #:fixed-w 24 #:borders '(right)))
  (define-values (l1 ok1) (layout-pane-attach l0 'editor 'left sidebar-pane))
  (unless ok1 (error 'bootstrap "sidebar attach failed"))
  (define status-pane
    (make-pane 'status 'status #:views (list status-vid input-vid)
               #:active status-vid #:fixed-h 1))
  (define-values (l2 ok2) (layout-pane-attach l1 'editor 'down status-pane))
  (unless ok2 (error 'bootstrap "status attach failed"))
  (define docs-pane
    (make-pane 'docs 'docs #:views (list docs-vid) #:active docs-vid
               #:borders '(up down left right)))
  (define-values (l3 ok3) (layout-pane-attach l2 'editor 'down docs-pane #:ratio 4/5))
  (unless ok3 (error 'bootstrap "docs attach failed"))
  (define errors-pane
    (make-pane 'errors 'errors #:views (list errors-vid) #:active errors-vid
               #:borders '(up down left right)))
  (define-values (l4 ok4) (layout-pane-attach l3 'editor 'down errors-pane #:ratio 4/5))
  (unless ok4 (error 'bootstrap "errors attach failed"))
  (define-values (l5 hidden?) (layout-pane-hide l4 screen 'errors
                                                #:config default-layout-config))
  (define l (if hidden? l5 l4))
  ;; view scopes：program + errors
  (define scopes
    (hash-set (program-view-scopes program) errors-vid 'errors))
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
    (make-input-state #:pane-id 'status #:input-view input-vid #:status-view status-vid))
  (define session
    (make-session #:input-seed seed #:async? async?))
  ;; initial resource
  (define mode (doc-mode-for initial-path initial-text))
  (define resources*
    (if initial-resource?
        (resources-add
         empty-resources
         (make-resource editor-doc-id editor-doc-id
                        (and initial-path (resource-normalize-path initial-path))
                        initial-name mode (doc-content-version ed-doc)))
        empty-resources))
  (define world0
    (make-world #:store st-final
                #:resources resources*
                #:workspace-root workspace-root
                #:frame frame
                #:session session
                #:plugins (program-initial-plugin-states program)
                #:derived empty-derived))
  (values program (world-sync-view-sizes! world0)))
