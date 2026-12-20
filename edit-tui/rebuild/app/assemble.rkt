#lang racket

;;; edit-tui/rebuild/app/assemble.rkt —— 从源码 settings/keymap/i18n 装配运行时
;;;
;;; 启动时一次性读取源码 config/，按 settings 过滤插件、构建有效 keymap、
;;; 生成当前 locale 的 help 文档；所有结果放进不可变 runtime bundle。

(require "../config/settings.rkt"
         "../messages/core.rkt"
         "../keymap/core.rkt"
         "../keymap/help.rkt"
         "../keymap/host.rkt"
         "../keymap/plugin.rkt"
         "../plugins/manifests.rkt")

(provide assemble-runtime
         bundle-settings
         bundle-i18n
         bundle-keymap
         bundle-help-lines
         bundle-help-text
         bundle-host-command-tables
         bundle-plugin-command-tables
         bundle-plugin-mode-tables
         bundle-plugins
         bundle-plugin-ids)

(define (bundle-settings b) (hash-ref b 'settings))
(define (bundle-i18n b) (hash-ref b 'i18n))
(define (bundle-keymap b) (hash-ref b 'keymap))
(define (bundle-help-lines b) (hash-ref b 'help-lines))
(define (bundle-help-text b) (hash-ref b 'help-text))
(define (bundle-host-command-tables b) (hash-ref b 'host-command-tables #f))
(define (bundle-plugin-command-tables b) (hash-ref b 'plugin-command-tables #f))
(define (bundle-plugin-mode-tables b) (hash-ref b 'plugin-mode-tables #f))
(define (bundle-plugins b) (hash-ref b 'plugins))
(define (bundle-plugin-ids b) (hash-ref b 'plugin-ids))

(define (assemble-runtime
         #:settings [settings (load-settings)]
         #:root [root (current-directory)]
         #:keymap-modules [keymap-modules #f])
  (define i18n (make-i18n settings))
  (define-values (km warnings)
    (if keymap-modules
        (build-effective-keymap settings #:modules keymap-modules)
        (build-effective-keymap settings)))
  (define help-lines (generate-help-lines km i18n))
  (define host-tables (build-host-command-tables km))
  (define plugin-tables (build-plugin-command-tables km))
  (define plugin-mode-tables (build-plugin-mode-tables km))
  (define plugins (build-plugins settings (hash 'root root 'i18n i18n 'settings settings)))
  (define plugin-ids (plugin-ids-for-settings settings))
  (hash 'settings settings
        'i18n i18n
        'keymap km
        'keymap-warnings warnings
        'help-lines help-lines
        'help-text (string-join help-lines "\n")
        'host-command-tables host-tables
        'plugin-command-tables plugin-tables
        'plugin-mode-tables plugin-mode-tables
        'plugins plugins
        'plugin-ids plugin-ids))
