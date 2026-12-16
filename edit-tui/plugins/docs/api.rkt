#lang racket

;;; edit-tui/plugins/docs/api.rkt —— docs 对其它插件的公开面
;;;
;;; docs state 只由 docs owner 更新。调用方传入当前 docs ps，拿回新的 ps；
;;; 不传整份 editor-state，也不写别的插件状态。

(require racket/string
         "../../editor/api/read.rkt"
         "../../editor/api/state.rkt"
         "../../editor/api/resource.rkt"
         "../../editor/api/runtime.rkt"
         "../../editor/api/layout.rkt"
         "../../editor/api/view.rkt"
         "../../editor/api/edit.rkt"
         "../../lang/racket/api.rkt"
         (only-in "../../lang/c/api.rkt" c-local-def c-identifier-at)
         "../../features/open-buffers/api.rkt"
         "model.rkt")

(provide docs-show-name!
         docs-visible?
         docs-local-snippet
         docs-lookup-current-word!)

(define (docs-visible? state ps)
  (and (docs-state? ps)
       (editor-pane-visible? state (docs-state-pane-id ps))))

(define (focus-doc-info ed state)
  (define vid (editor-focus-view-id state))
  (define did (and vid (editor-view-doc-id ed vid)))
  (define text (and did (editor-doc-text ed did)))
  (define r (and vid (editor-resource-for-view ed state vid)))
  (values did text (and r (resource-path r))
          (and did (state-doc-mode state did))))

;; 本地定义优先查 workspace（当前 buffer + require 的本地 buffer + 其它打开 buffer）；
;; workspace 不可用时退回当前 buffer。
(define (docs-local-snippet text name [ws #f] [id #f] [mode 'racket])
  (case mode
    [(c) (and text (c-local-def text name))]
    [else
     (define hit (and ws id (workspace-local-def ws id name)))
     (or (and hit (cdr hit))
         (and text (local-def text name)))]))

(define (snippet->lines snippet)
  (if snippet
      (string-split snippet "\n" #:trim? #f)
      '()))

(define (local-preview-lines text name [ws #f] [id #f] [mode 'racket])
  (define snippet (docs-local-snippet text name ws id mode))
  (cond
    [snippet
     (append (list (format "~a" name) "── 本地定义 ──")
             (snippet->lines snippet))]
    [else (list (format "~a" name) "── 文档 ──" "(loading…)")]))

(define (set-docs-lines ps lines)
  (struct-copy docs-state ps
               [lines lines]
               [faces (docs-faces lines)]
               [name (and (pair? lines) (car lines))]))

;; 立即显示本地预览；同时提交异步 docs job。
;; force? = #f 时，当前文档被锁定时只把新结果排到队尾，不切换显示。
;; → (values state' docs-ps' actions)
(define (docs-show-name! ed state ps name #:force? [force? #f])
  (cond
    [(not (docs-state? ps)) (values state ps '())]
    [(not (docs-visible? state ps)) (values state ps '())]
    [else
     (define-values (did text path mode) (focus-doc-info ed state))
     (define ws (editor-workspace ed))
     ;; workspace 已有当前文档时，open 映射会被 workspace 替代，不必重复构建。
     (define open
       (if (and ws did (workspace-doc ws did))
           (hash)
           (editor-open-texts ed state)))
     (define cur-entry (docs-current-entry ps))
     (define block-display?
       (and (not force?) cur-entry (docs-entry-locked? cur-entry)))
     (define same-name-content?
       (and (not block-display?)
            (let ([cur-name (docs-state-name ps)])
              (and cur-name
                   (string=? (format "~a" cur-name) (format "~a" name))
                   (not (equal? (docs-state-lines ps) '("No docs yet")))))))
     (define ps1
       (cond
         [block-display? (docs-state-clear-pending ps)]
         ;; 同一个词再次查询：不先覆写成 loading 预览，避免内容闪烁 / 光标回顶。
         [same-name-content? (docs-state-pending-silent ps)]
         [else (docs-state-set-preview
                ps
                (local-preview-lines text name ws did mode))]))
     (when (docs-state-pending-display? ps1)
       ;; 新内容从第一条开始显示；用户之后仍可自己滚 docs 面板。
       (editor-set-view-cursor! ed (docs-state-view ps1) 0 #:column 0)
       (editor-ensure! ed state (docs-state-view ps1)))
     (cond
       [(not text)
        (values state
                (if block-display? ps1 (docs-state-fail-query ps1))
                '())]
       [else
        (define-values (state2 job)
          (state-submit-job state 'docs
                                   (list name path text open ws did mode)
                                   (list 'docs name)))
        (values state2
                (struct-copy docs-state ps1 [request-id (job-id job)])
                '())])]))

;; C-d w / M-d：查当前光标所在标识符的文档（显式查询，绕过锁定显示限制）。
(define (docs-lookup-current-word! ed state ps)
  (define vid (editor-focus-view-id state))
  (define text (and vid (editor-view-text ed vid)))
  (define line (and vid (editor-view-point-line ed vid)))
  (define col (and vid (editor-view-point-column ed vid)))
  (define did (and vid (editor-view-doc-id ed vid)))
  (define mode (and did (state-doc-mode state did)))
  (define name
    (and text line col
         (case mode
           [(c) (c-identifier-at text line col)]
           [else (identifier-at text line col)])))
  (cond
    [name (docs-show-name! ed state ps name #:force? #t)]
    [else (values (state-with-flash state "docs: no identifier") ps '())]))
