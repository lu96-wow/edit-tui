#lang racket

;;; rebuild/edit-tui/app/plugins.rkt —— 默认插件装配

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
         "../host/services.rkt"
         "bootstrap.rkt")

(provide default-plugins default-services)

(define (default-plugins root)
  (list pair-plugin
        indent-plugin
        layout-plugin
        (make-resources-plugin #:view resources-vid)
        (make-filetree-plugin #:view filetree-vid #:root root)
        bracket-color-plugin
        racket-color-plugin
        c-color-plugin
        (make-completion-plugin #:view completion-vid)
        (make-docs-plugin #:view docs-vid #:pane-id 'docs)
        workspace-plugin
        (make-bilingual-plugin)))

(define (default-services)
  (host-extra-services))
