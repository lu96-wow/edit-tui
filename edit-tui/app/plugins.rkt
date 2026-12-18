#lang racket

;;; edit-tui/app/plugins.rkt —— 默认插件装配

(require "../plugins/pair.rkt"
         "../plugins/indent.rkt"
         "../plugins/layout.rkt"
         "../plugins/resources.rkt"
         "../plugins/filetree.rkt"
         "../plugins/bracket-color.rkt"
         "../plugins/racket-color.rkt"
         "../plugins/c-color.rkt"
         "../plugins/completion.rkt"
         "../plugins/docs.rkt"
         "../plugins/bilingual.rkt"
         "../plugins/workspace.rkt"
         "../host/services.rkt")

(provide default-plugins default-services)

(define (default-plugins root)
  (list pair-plugin
        indent-plugin
        layout-plugin
        (make-resources-plugin)
        (make-filetree-plugin #:root root)
        bracket-color-plugin
        racket-color-plugin
        c-color-plugin
        (make-completion-plugin)
        (make-docs-plugin #:pane-id 'docs)
        workspace-plugin
        (make-bilingual-plugin)))

(define (default-services)
  (host-extra-services))
