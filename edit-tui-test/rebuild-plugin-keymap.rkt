#lang racket

(require rackunit
         racket/file
         racket/path
         "../edit-tui/rebuild/config/settings.rkt"
         "../edit-tui/rebuild/app/assemble.rkt"
         "../edit-tui/rebuild/keymap/loader.rkt"
         "../edit-tui/app/bootstrap.rkt"
         "../edit-tui/core/model/world.rkt"
         "../edit-tui/core/model/query.rkt"
         "../edit-tui/core/model/program.rkt"
         "../edit-tui/core/ops/step.rkt"
         "../edit-tui/core/ops/layout.rkt"
         "../edit-tui/api/session.rkt"
         "../edit-tui/host/services.rkt"
         "../edit-tui/core/api.rkt")

(define root (make-temporary-directory))
(define settings (load-settings))

;; 把 filetree.find 从 C-f s 改到 C-f f，验证真实插件命令按键生效。
(define keymap-modules (load-keymap-modules))
(define custom-modules
  (for/list ([m (in-list keymap-modules)])
    (if (eq? (hash-ref m 'feature #f) 'filetree)
        (hash-set m 'bindings
                  (for/list ([b (in-list (hash-ref m 'bindings))])
                    (if (eq? (hash-ref b 'id #f) 'filetree/find)
                        (hash-set b 'keys '("C-f f"))
                        b)))
        m)))

(define bundle
  (assemble-runtime #:settings settings #:root root
                    #:keymap-modules custom-modules))
(check-equal? (hash-ref bundle 'keymap-warnings) '())

(define-values (p w0)
  (bootstrap #:initial-text "" #:initial-name "" #:initial-resource? #f
             #:workspace-root root
             #:plugins (bundle-plugins bundle)
             #:help-lines (bundle-help-lines bundle)
             #:host-command-tables (bundle-host-command-tables bundle)
             #:keymap-command-tables (bundle-plugin-command-tables bundle)
             #:keymap-mode-tables (bundle-plugin-mode-tables bundle)
             #:i18n (bundle-i18n bundle)
             #:services (host-extra-services)
             #:screen (rect 0 0 80 20)))
(define c (make-caps p))

(define-values (w0f _fx _ok) (world-focus-view-if-attached! w0 (q-display-view-id-for w0 'filetree 'main)))
(define-values (w1 _fx1) (step c w0f (list 'resize 80 20)))

;; 旧键 C-f s 不再触发 filetree find。
(define-values (w2a _fx2) (step c w1 (list 'key (key 'f 'ctrl))))
(define-values (w2b _fx3) (step c w2a (list 'key (key 's))))
(check-false (q-modal w2b))

;; 新键 C-f f 触发 filetree-find 输入栏。
(define-values (w3a _fx4) (step c w2b (list 'key (key 'f 'ctrl))))
(define-values (w3b _fx5) (step c w3a (list 'key (key 'f))))
(check-equal? (q-modal w3b) 'input)
(check-equal? (input-state-kind (q-input-seed w3b)) 'filetree-find)

;; C-x s 仍然绑定到 filetree config-dir 命令（global keymap）。
(define-values (w4 _fx6) (step c w3b (list 'key (key 'escape))))
(check-false (q-modal w4))
(define-values (w5b _fx8) (step c w4 (list 'key (key 'x 'ctrl))))
(define-values (w5c _fx9) (step c w5b (list 'key (key 's))))
(check-true (string-contains? (q-flash w5c) "config directory"))

(delete-directory/files root)
