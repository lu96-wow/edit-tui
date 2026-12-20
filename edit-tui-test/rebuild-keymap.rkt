#lang racket

(require rackunit
         racket/string
         (except-in racket/list range)
         "../edit-tui/rebuild/config/settings.rkt"
         "../edit-tui/rebuild/messages/core.rkt"
         "../edit-tui/rebuild/keymap/core.rkt"
         "../edit-tui/rebuild/keymap/help.rkt"
         "../edit-tui/rebuild/keymap/loader.rkt")

;;; 默认英文 settings：core/layout/filetree/docs/completion 生效，bilingual 不生效。
(define settings (load-settings))
(check-equal? (settings-ref settings 'locale "?") "en")
(check-false (settings-plugin-enabled? settings 'bilingual))

(define i18n (make-i18n settings))
(define-values (km warnings) (build-effective-keymap settings))
(check-equal? warnings '())
(define ids (map (lambda (b) (hash-ref b 'command)) (keymap-bindings km)))
(check-true (and (member 'core/find-open ids) #t))
(check-true (and (member 'filetree/find ids) #t))
(check-true (and (member 'docs/lookup ids) #t))
(check-false (and (member 'bilingual/toggle ids) #t))

;;; help 文档由有效 keymap 生成，默认英文，且没有 bilingual 章节 / M-l。
(define help-en (generate-help-text km i18n))
(check-true (string-contains? help-en "edit-tui help"))
(check-true (string-contains? help-en "General"))
(check-true (string-contains? help-en "C-x f"))
(check-true (string-contains? help-en "Find in current buffer"))
(check-true (string-contains? help-en "C-x s"))
(check-false (string-contains? help-en "M-l"))
(check-false (string-contains? help-en "Bilingual"))

;;; 中文 locale 生成的 help 使用中文标题和说明。
(define i18n-zh (make-i18n (hash-set settings 'locale "zh-CN")))
(define help-zh (generate-help-text km i18n-zh))
(check-true (string-contains? help-zh "edit-tui 帮助"))
(check-true (string-contains? help-zh "通用"))
(check-true (string-contains? help-zh "查找当前 buffer"))

;;; 启用 bilingual 后，M-l 与 Bilingual 章节自动进入 help。
(define settings-bi (hash-set settings 'plugins
                              (hash-set (hash-ref settings 'plugins) 'bilingual #t)))
(define-values (km-bi warnings-bi) (build-effective-keymap settings-bi))
(check-equal? warnings-bi '())
(define help-bi (generate-help-text km-bi (make-i18n settings-bi)))
(check-true (string-contains? help-bi "M-l"))
(check-true (string-contains? help-bi "Bilingual"))

;;; 修改按键后 help 自动变更（模拟用户编辑 config/keymap/core 的绑定）。
(define keymap-modules (load-keymap-modules))
(define modified-modules
  (for/list ([m (in-list keymap-modules)])
    (if (eq? (hash-ref m 'feature #f) 'core)
        (hash-set m 'bindings
                  (for/list ([b (in-list (hash-ref m 'bindings))])
                    (if (eq? (hash-ref b 'id #f) 'core/find-open)
                        (hash-set b 'keys '("C-x g"))
                        b)))
        m)))
(define-values (km-alt warnings-alt) (build-effective-keymap settings #:modules modified-modules))
(check-equal? warnings-alt '())
(define help-alt (generate-help-text km-alt i18n))
(check-true (string-contains? help-alt "C-x g"))
(check-false (string-contains? help-alt "C-x f"))

;;; keymap/help 的多语言 key 集合一致。
(require "../edit-tui/rebuild/messages/catalogs.rkt")
(check-equal? (catalog-missing-keys (catalog-for-locale "zh-CN") (catalog-for-locale "en")) '())
(check-equal? (catalog-missing-keys (catalog-for-locale "en") (catalog-for-locale "zh-CN")) '())
