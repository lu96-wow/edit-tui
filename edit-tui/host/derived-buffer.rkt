#lang racket

;;; edit-tui/host/derived-buffer.rkt —— 动态创建 / 删除 derived doc + view
;;;
;;; derived 文档是 plugin-owned 纯内存文本：
;;;   · 不登记 resource；
;;;   · 不进 source-store / workspace；
;;;   · 无 history；内容投影走 derived-write。
;;;
;;; 这里只做 host 生命周期，不写内容。

(require "../core/layout/api.rkt"
         (prefix-in p: "../core/pane/api.rkt")
         "../editor/host-api.rkt"
         "layout.rkt")

(provide create-derived-buffer!
         remove-derived-buffer!)

(define (create-derived-buffer! ed state
                                #:name name
                                #:text [text ""]
                                #:owner owner
                                #:source-doc-id [source-doc-id #f]
                                #:edit-policy [edit-policy 'intent])
  (define engine (editor-engine ed))
  (define did (state-next-doc-id state))
  (define vid (state-next-view-id state))
  (engine-create-derived-buffer! engine did name text
                                 #:owner owner
                                 #:source-doc-id source-doc-id
                                 #:edit-policy edit-policy)
  (engine-create-view! engine vid did)
  (values (state-with-next-view-id
           (state-with-next-doc-id state (add1 did))
           (add1 vid))
          did vid))

;; 多编辑区启用后，最后一个 editor pane 是 frame 里 area slot 的边界 leaf，
;; 不能因为它的内容被 detach 就从 area 里删掉。
(define (area-protects-last-pane? state area-id)
  (or (state-area-slot state)
      (not (equal? area-id (state-current-area state)))))

(define (remove-derived-buffer! ed state did)
  (define engine (editor-engine ed))
  (cond
    [(not (eq? (engine-doc-kind engine did) 'derived))
     (values state '())]
    [else
     (define vids (or (engine-view-ids-for-doc engine did) '()))
     (define locations
       (for/list ([vid (in-list vids)])
         (editor-view-location state vid)))
     (define state*
       (for/fold ([s state]) ([vid (in-list vids)])
         (editor-detach-view! s vid)))
     (engine-remove-doc! engine did)
     ;; split 出来的 mirror pane 只含 mirror view；摘掉后若为空就删 pane。
     (define state**
       (for/fold ([s state*]) ([loc (in-list locations)] #:when loc)
         (define area-id (view-location-area-id loc))
         (define pane-id (view-location-pane-id loc))
         (define l (editor-layout-for-area s area-id))
         (define pane (and l pane-id (layout-pane l pane-id)))
         (cond
           ;; 最后一个 editor pane 不能从 area 里删掉：它同时是 slot 的边界 leaf。
           ;; 内容已经 detach，保留空 pane 即可。没有启用 area 的旧 state 保持
           ;; 原来的“空 pane 就删”行为。
           [(and (area-protects-last-pane? s area-id)
                 (<= (editor-area-pane-count s area-id) 1))
            s]
           [(and pane (null? (p:pane-views pane)))
            (define-values (l* ok?)
              (layout-pane-remove l pane-id #:config (state-layout-config s)))
            (if ok? (editor-with-area-layout s area-id l*) s)]
           [else s])))
     (values state** '())]))
