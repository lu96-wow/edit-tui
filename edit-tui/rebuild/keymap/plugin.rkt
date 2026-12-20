#lang racket

;;; edit-tui/rebuild/keymap/plugin.rkt —— 有效 keymap -> 插件命令表 / 模式表
;;;
;;; 插件命令统一由 named-commands + config/keymap 配置驱动。
;;; 生成的命令值统一为 (named-command owner command-id)，由 input 层解析到 program 的
;;; named descriptor（普通/guarded 命令或 mode-command / mode-exit）。

(require (except-in racket/list range)
         "../../core/api.rkt"
         "core.rkt")

(provide build-plugin-command-tables
         build-plugin-mode-tables
         keymap-driven-plugin-features)

(define keymap-driven-plugin-features
  '(layout filetree resources docs completion bilingual))

(define (feature-migrated? f)
  (and (memq f keymap-driven-plugin-features) #t))

(define (add-entry table seq owner command)
  (define desc (list 'named-command owner command))
  (command-table-add table seq (list (cons owner desc))))

(define (mode-scope-key feature scope)
  (cond
    [(and (eq? feature 'layout) (eq? scope 'resize)) (cons 'layout 'resize)]
    [else #f]))

(define (build-plugin-command-tables km)
  (for/fold ([tables (hash)]) ([b (in-list (keymap-bindings km))])
    (define feature (hash-ref b 'feature #f))
    (define scope (hash-ref b 'scope #f))
    (define command (hash-ref b 'command #f))
    (define seqs (hash-ref b 'key-seqs '()))
    (cond
      [(or (not (feature-migrated? feature))
           (not scope)
           (not command)
           (null? seqs)
           (mode-scope-key feature scope))
       tables]
      [else
       (define table (hash-ref tables scope command-table-empty))
       (define table*
         (for/fold ([t table]) ([seq (in-list seqs)])
           (add-entry t seq feature command)))
       (hash-set tables scope table*)])))

(define (build-plugin-mode-tables km)
  (for/fold ([tables (hash)]) ([b (in-list (keymap-bindings km))])
    (define feature (hash-ref b 'feature #f))
    (define scope (hash-ref b 'scope #f))
    (define command (hash-ref b 'command #f))
    (define seqs (hash-ref b 'key-seqs '()))
    (define key (and feature scope (mode-scope-key feature scope)))
    (cond
      [(or (not key) (not command) (null? seqs)) tables]
      [else
       (define table (hash-ref tables key command-table-empty))
       (define table*
         (for/fold ([t table]) ([seq (in-list seqs)])
           (add-entry t seq feature command)))
       (hash-set tables key table*)])))
