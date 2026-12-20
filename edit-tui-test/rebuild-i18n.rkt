#lang racket

(require rackunit
         racket/string
         "../edit-tui/rebuild/config/settings.rkt"
         "../edit-tui/rebuild/messages/core.rkt"
         "../edit-tui/rebuild/messages/catalogs.rkt")

;;; 默认配置是英文；en catalog 不包含中文提示。
(define settings (load-settings))
(define i18n-en (make-i18n settings))
(check-equal? (i18n-locale i18n-en) "en")
(check-equal? (i18n-tr i18n-en 'core.prompt.find) "Find: ")
(check-equal? (i18n-tr i18n-en 'filetree.prompt.rename "foo.txt")
              "Rename foo.txt to: ")
(check-equal? (i18n-tr i18n-en 'keymap.help.header) "edit-tui help")

(define (has-cjk? x)
  (cond
    [(string? x) (regexp-match? #rx"[一-龥]" x)]
    [(list? x) (for/or ([s (in-list x)]) (has-cjk? s))]
    [else #f]))

(check-false (for/or ([(k v) (in-hash english-catalog)])
               (has-cjk? v)))

;;; zh-CN 通过配置切换；缺省配置文件仍是 en。
(define i18n-zh (make-i18n (hash-set settings 'locale "zh-CN")))
(check-equal? (i18n-locale i18n-zh) "zh-CN")
(check-equal? (i18n-tr i18n-zh 'core.prompt.find) "查找：")
(check-equal? (i18n-tr i18n-zh 'filetree.prompt.rename "foo.txt")
              "将 foo.txt 重命名为：")
(check-equal? (i18n-tr i18n-zh 'keymap.help.header) "edit-tui 帮助")

;;; 未知 key 回退 key 本身；参数不匹配不崩溃。
(check-equal? (i18n-tr i18n-en 'no.such.key) "no.such.key")
(check-equal? (i18n-tr i18n-en 'core.flash.closed) "closed: ~a")

;;; en / zh-CN catalog key 集合一致。
(define en-keys (sort (hash-keys (catalog-for-locale "en")) symbol<?))
(define zh-keys (sort (hash-keys (catalog-for-locale "zh-CN")) symbol<?))
(check-equal? (catalog-missing-keys (catalog-for-locale "zh-CN") (catalog-for-locale "en"))
              '())
(check-equal? (catalog-missing-keys (catalog-for-locale "en") (catalog-for-locale "zh-CN"))
              '())
(check-true (> (length en-keys) 100))
(check-equal? en-keys zh-keys)
