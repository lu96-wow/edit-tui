#lang racket

(require rackunit
         racket/file
         racket/path
         racket/string
         "../edit-tui/rebuild/config/settings.rkt"
         "../edit-tui/rebuild/app/assemble.rkt"
         "../edit-tui/rebuild/keymap/core.rkt"
         "../edit-tui/rebuild/keymap/plugin.rkt"
         "../edit-tui/core/model/program.rkt"
         "../edit-tui/plugins/docs.rkt"
         "../edit-tui/app/bootstrap.rkt"
         "../edit-tui/core/model/world.rkt"
         "../edit-tui/core/model/query.rkt"
         "../edit-tui/core/model/program.rkt"
         "../edit-tui/plugins/docs.rkt"
         "../edit-tui/core/ops/step.rkt"
         (only-in "../edit-tui/api/session.rkt" input-state-kind input-state-prompt)
         "../edit-tui/rebuild/keymap/loader.rkt"
         "../edit-tui/host/services.rkt"
         "../edit-tui/core/api.rkt")

(define root (make-temporary-directory))
(define settings (load-settings))
(define bundle (assemble-runtime #:settings settings #:root root))

;;; 默认英文配置：bilingual 不进入 plugin 列表，生成 help 为英文且无 M-l。
(check-equal? (hash-ref bundle 'keymap-warnings) '())
(check-true (and (member 'docs (bundle-plugin-ids bundle)) #t))
(check-true (and (member 'completion (bundle-plugin-ids bundle)) #t))
(check-false (and (member 'bilingual (bundle-plugin-ids bundle)) #t))
(check-equal? (length (bundle-plugins bundle))
              (length (bundle-plugin-ids bundle)))
(define help-lines (bundle-help-lines bundle))
(check-true (string-contains? (bundle-help-text bundle) "edit-tui help"))
(check-true (string-contains? (bundle-help-text bundle) "Find in current buffer"))
(check-false (string-contains? (bundle-help-text bundle) "M-l"))
(check-false (string-contains? (bundle-help-text bundle) "Bilingual"))

;;; 有效 keymap 按 scope 生成命令绑定；bilingual 按键缺席。
(define by-scope (keymap-bindings-by-scope (bundle-keymap bundle)))
(check-true (pair? (hash-ref by-scope 'editor '())))
(check-false (for/or ([kv (in-list (hash-ref by-scope 'global '()))])
               (equal? (cdr kv) 'bilingual/toggle)))

;;; 用 rebuild 装配结果 bootstrap：help buffer 使用生成文本，不装配 bilingual。
(define-values (p w0)
  (bootstrap #:initial-text "hello" #:initial-name "a.rkt"
             #:initial-path "/tmp/rebuild-assembly-a.rkt"
             #:workspace-root root
             #:plugins (bundle-plugins bundle)
             #:help-lines help-lines
             #:services (host-extra-services)
             #:screen (rect 0 0 80 24)))
(define help-doc
  (for/first ([did (in-list (q-doc-ids w0))]
              #:when (equal? (q-doc-role w0 did) 'system))
    did))
(define help-text (q-doc-text w0 help-doc))
(check-true (string-contains? help-text "edit-tui help"))
(check-true (string-contains? help-text "File Tree"))
(check-false (string-contains? help-text "Bilingual"))
(check-equal? (world-plugin-state w0 'bilingual) #f)

;;; 中文 + 开启 bilingual：生成中文 help 并装配 bilingual。
(define settings-zh-bi
  (let* ([pl (hash-set (hash-ref settings 'plugins) 'bilingual #t)])
    (hash-set (hash-set settings 'locale "zh-CN") 'plugins pl)))
(define bundle-zh (assemble-runtime #:settings settings-zh-bi #:root root))
(check-true (and (member 'bilingual (bundle-plugin-ids bundle-zh)) #t))
(check-true (string-contains? (bundle-help-text bundle-zh) "edit-tui 帮助"))
(check-true (string-contains? (bundle-help-text bundle-zh) "M-l"))


;;; 有效 keymap 驱动实际 host 命令：把 core.find-open 从 C-x f 改到 C-x g。
(define keymap-modules (load-keymap-modules))
(define custom-modules
  (for/list ([m (in-list keymap-modules)])
    (if (eq? (hash-ref m 'feature #f) 'core)
        (hash-set m 'bindings
                  (for/list ([b (in-list (hash-ref m 'bindings))])
                    (if (eq? (hash-ref b 'id #f) 'core/find-open)
                        (hash-set b 'keys '("C-x g"))
                        b)))
        m)))
(define custom-bundle
  (assemble-runtime #:settings settings #:root root
                    #:keymap-modules custom-modules))
(define-values (p2 w2-0)
  (bootstrap #:initial-text "xs one xs" #:initial-name "k.rkt"
             #:initial-path "/tmp/rebuild-assembly-k.rkt"
             #:workspace-root root
             #:plugins (bundle-plugins custom-bundle)
             #:help-lines (bundle-help-lines custom-bundle)
             #:host-command-tables (bundle-host-command-tables custom-bundle)
             #:keymap-command-tables (bundle-plugin-command-tables custom-bundle)
             #:keymap-mode-tables (bundle-plugin-mode-tables custom-bundle)
             #:i18n (bundle-i18n custom-bundle)
             #:services (host-extra-services)
             #:screen (rect 0 0 80 24)))
(define c2 (make-caps p2))
(define-values (w2a _fx) (step c2 w2-0 (list 'resize 80 24)))
(define-values (w2b _fx2) (step c2 w2a (list 'key (key 'x 'ctrl))))
(define-values (w2c _fx3) (step c2 w2b (list 'key (key 'f))))
(check-false (q-modal w2c))
(define-values (w2d _fx4) (step c2 w2c (list 'key (key 'x 'ctrl))))
(define-values (w2e _fx5) (step c2 w2d (list 'key (key 'g))))
(check-equal? (input-state-kind (q-input-seed w2e)) 'find)


;;; keymap 驱动的插件绑定都必须有对应的 named-command impl，避免配置/代码漂移。
(for ([b (in-list (hash-ref (bundle-keymap bundle) 'bindings))])
  (define feature (hash-ref b 'feature #f))
  (when (and (memq feature keymap-driven-plugin-features)
             (pair? (hash-ref b 'key-seqs '())))
    (check-true
     (and (program-named-descriptor p feature (hash-ref b 'command #f)) #t)
     (format "missing named-command: ~a/~a" feature (hash-ref b 'command #f)))))


;;; layout 也由 keymap 驱动：C-w c 进入 resize mode，Esc 退出。
(define c-layout (make-caps p))
(define-values (wl0 _fl0) (step c-layout w0 (list 'resize 80 24)))
(define-values (wl1 _fl1) (step c-layout wl0 (list 'key (key 'w 'ctrl))))
(define-values (wl2 _fl2) (step c-layout wl1 (list 'key (key 'c))))
(check-true (and (q-modal wl2) #t))
(define-values (wl3 _fl3) (step c-layout wl2 (list 'key (key 'escape))))
(check-false (q-modal wl3))


;;; docs 固定文案通过 i18n：en/zh 返回对应语言。
(define doc-version (q-doc-content-version w0 editor-doc-id))
(define docs-en
  (docs-service w0 (list "no-such-identifier" "/tmp/rebuild-assembly-a.rkt"
                         editor-doc-id doc-version 'racket "en")))
(check-true (and (member "── Documentation ──" docs-en) #t))
(check-false (for/or ([l (in-list docs-en)]) (regexp-match? #rx"[一-龥]" l)))
(define docs-zh
  (docs-service w0 (list "no-such-identifier" "/tmp/rebuild-assembly-a.rkt"
                         editor-doc-id doc-version 'racket "zh-CN")))
(check-true (and (member "── 文档 ──" docs-zh) #t))
(check-true (and (member "没有找到这个标识符的库文档。" docs-zh) #t))


;;; core workflow / input 提示也跟随 locale（zh-CN 下 C-x f 打开中文查找 prompt）。
(define-values (p-zh w-zh0)
  (bootstrap #:initial-text "hello" #:initial-name "zh.rkt"
             #:initial-path "/tmp/rebuild-assembly-zh.rkt"
             #:workspace-root root
             #:plugins (bundle-plugins bundle-zh)
             #:help-lines (bundle-help-lines bundle-zh)
             #:host-command-tables (bundle-host-command-tables bundle-zh)
             #:keymap-command-tables (bundle-plugin-command-tables bundle-zh)
             #:keymap-mode-tables (bundle-plugin-mode-tables bundle-zh)
             #:i18n (bundle-i18n bundle-zh)
             #:services (host-extra-services)
             #:screen (rect 0 0 80 24)))
(define c-zh (make-caps p-zh))
(define-values (w-zh1 _fz1) (step c-zh w-zh0 (list 'resize 80 24)))
(define-values (w-zh2 _fz2) (step c-zh w-zh1 (list 'key (key 'x 'ctrl))))
(define-values (w-zh3 _fz3) (step c-zh w-zh2 (list 'key (key 'f))))
(check-equal? (input-state-prompt (q-input-seed w-zh3)) "查找：")

(delete-directory/files root)
