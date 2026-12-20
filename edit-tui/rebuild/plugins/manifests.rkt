#lang racket

;;; edit-tui/rebuild/plugins/manifests.rkt —— 可选插件 manifest 清单（声明式装配）
;;;
;;; settings.rktd 只决定插件是否进入 program；未启用插件的命令、hook、service、
;;; theme、help 都不会被装配。manifest 顺序就是最终插件顺序。

(require "../../plugins/pair.rkt"
         "../../plugins/indent.rkt"
         "../../plugins/layout.rkt"
         "../../plugins/resources.rkt"
         "../../plugins/filetree.rkt"
         "../../plugins/bracket-color.rkt"
         "../../plugins/racket-color.rkt"
         "../../plugins/c-color.rkt"
         "../../plugins/completion.rkt"
         "../../plugins/docs.rkt"
         "../../plugins/bilingual.rkt"
         "../../plugins/workspace.rkt"
         "../config/settings.rkt"
         "../messages/core.rkt")

(provide plugin-manifests
         build-plugins
         plugin-ids-for-settings)

(define (manifest id build)
  (hash 'id id 'build build))

(define plugin-manifests
  (list
   (manifest 'pair (lambda (_ctx) pair-plugin))
   (manifest 'indent (lambda (_ctx) indent-plugin))
   (manifest 'layout (lambda (_ctx) layout-plugin))
   (manifest 'resources (lambda (_ctx) (make-resources-plugin)))
   (manifest 'filetree (lambda (ctx)
                         (make-filetree-plugin
                          #:root (hash-ref ctx 'root (current-directory)))))
   (manifest 'bracket-color (lambda (_ctx) bracket-color-plugin))
   (manifest 'racket-color (lambda (_ctx) racket-color-plugin))
   (manifest 'c-color (lambda (_ctx) c-color-plugin))
   (manifest 'completion (lambda (_ctx) (make-completion-plugin)))
   (manifest 'docs
             (lambda (ctx)
               (define i18n (hash-ref ctx 'i18n))
               (make-docs-plugin #:pane-id 'docs
                                 #:empty-text (i18n-tr i18n 'docs.empty-text))))
   (manifest 'workspace (lambda (_ctx) workspace-plugin))
   (manifest 'bilingual
             (lambda (ctx)
               (define settings (hash-ref ctx 'settings))
               (define translation (hash-ref settings 'translation (hash)))
               (define target-language
                 (hash-ref translation 'target-language "zh-CN"))
               (make-bilingual-plugin
                #:target-language target-language
                #:i18n (hash-ref ctx 'i18n))))))

(define (plugin-ids-for-settings settings)
  (for/list ([m (in-list plugin-manifests)]
             #:when (settings-plugin-enabled? settings (hash-ref m 'id)))
    (hash-ref m 'id)))

(define (build-plugins settings ctx #:manifests [manifests plugin-manifests])
  (for/list ([m (in-list manifests)]
             #:when (settings-plugin-enabled? settings (hash-ref m 'id)))
    (define build (hash-ref m 'build))
    (build ctx)))
