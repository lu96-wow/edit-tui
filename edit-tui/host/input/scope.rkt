#lang racket

;;; edit-tui/host/input/scope.rkt —— focus -> command scope
;;;
;;; focus view / pane kind -> command scope：
;;;   editor pane      -> 'editor（resource command-stack 由 dispatch 插入）
;;;   registered view   -> view-scopes 里的 scope（filetree / resources / docs）
;;;   其他              -> 'global
;;;
;;; 每个 scope 的顺序是 local -> global；lookup 在 local 表 unbound 后才落到
;;; global。key-owner（completion）由 dispatch 在前面再叠一层。

(require "../../core/command/api.rkt"
         "../../editor/host-api.rkt"
         "../keymap.rkt")

(provide focus-command-scope
         host-command-table-for-scope)

(define (focus-command-scope state)
  (define vid (editor-focus-view-id state))
  (define pid (editor-focus-pane-id state))
  (define scopes (state-view-scopes state))
  (or (and vid (hash-ref scopes vid #f))
      (and pid (hash-ref scopes pid #f))
      (and (eq? (editor-focus-pane-kind state) 'editor) 'editor)
      'global))


(define (host-command-table-for-scope scope)
  (case scope
    [(global) global-base-command-table]
    [(editor) editor-base-command-table]
    [(filetree resources docs errors) navigation-command-table]
    [else command-table-empty]))
