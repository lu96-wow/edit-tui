#lang racket

;;; edit-tui/rebuild/keymap/host.rkt —— 有效 keymap(core) -> host command tables
;;;
;;; 把 config/keymap/core 的声明式绑定转换成 input 层使用的 host command map；
;;; 插件命令走 rebuild/keymap/plugin.rkt 的 named-command 表。

(require (except-in racket/list range)
         "../../core/api.rkt"
         "core.rkt")

(provide build-host-command-tables
         host-command-tables-for-keymap)

(define (entry desc) (list (cons #f desc)))

(define (host-desc id)
  (case id
    [(core/help) '(help)]
    [(core/save) '(save)]
    [(core/quit) '(quit #f)]
    [(core/quit-save) '(quit #t)]
    [(core/toggle-errors) '(toggle-errors)]
    [(core/clear-errors) '(clear-errors)]
    [(core/move-left) '(move left #f)]
    [(core/move-right) '(move right #f)]
    [(core/move-up) '(move up #f)]
    [(core/move-down) '(move down #f)]
    [(core/line-start) '(move home #f)]
    [(core/line-end) '(move end #f)]
    [(core/move-right-ctrl) '(move right #f)]
    [(core/select-left) '(move left #t)]
    [(core/select-right) '(move right #t)]
    [(core/select-up) '(move up #t)]
    [(core/select-down) '(move down #t)]
    [(core/select-home) '(move home #t)]
    [(core/select-end) '(move end #t)]
    [(core/page-up) '(scroll page-up)]
    [(core/page-down) '(scroll page-down)]
    [(core/backspace) '(delete backspace)]
    [(core/delete) '(delete delete)]
    [(core/enter) '(insert "\n")]
    [(core/tab) '(insert "  ")]
    [(core/kill-line) '(kill-line)]
    [(core/toggle-line-numbers) '(toggle-line-numbers)]
    [(core/undo) '(undo)]
    [(core/redo) '(redo)]
    [(core/find-open) '(find-open)]
    [(core/find-prev) '(find-prev)]
    [(core/find-next) '(find-next)]
    [(core/replace-full) '(replace-open full)]
    [(core/replace-substring) '(replace-open substring)]
    [(core/input-enter) '(input-enter)]
    [(core/input-cancel) '(input-cancel)]
    [(core/input-left) '(input-left)]
    [(core/input-right) '(input-right)]
    [(core/input-home) '(input-home)]
    [(core/input-end) '(input-end)]
    [(core/input-backspace) '(input-backspace)]
    [(core/input-delete) '(input-delete)]
    [(core/placement-enter) '(placement-enter)]
    [(core/placement-cancel) '(placement-cancel)]
    [(core/placement-left) '(placement-focus left)]
    [(core/placement-right) '(placement-focus right)]
    [(core/placement-up) '(placement-focus up)]
    [(core/placement-down) '(placement-focus down)]
    [else #f]))

(define (add-seq t seq desc)
  (command-table-add t seq (entry desc)))

(define (bindings->table bindings scope
                         #:only-group [only-group #f])
  (for/fold ([t command-table-empty]) ([b (in-list bindings)])
    (define id (hash-ref b 'command #f))
    (define feature (hash-ref b 'feature #f))
    (define group (hash-ref b 'group #f))
    (define bscope (hash-ref b 'scope #f))
    (define seqs (hash-ref b 'key-seqs '()))
    (cond
      [(or (not (eq? feature 'core))
           (not (eq? bscope scope))
           (not (or (not only-group) (eq? group only-group)))
           (null? seqs))
       t]
      [(eq? id 'core/switch-area)
       (for/fold ([t t]) ([seq (in-list seqs)] [i (in-naturals)])
         (add-seq t seq (list 'switch-area i)))]
      [else
       (define desc (host-desc id))
       (if (not desc)
           t
           (for/fold ([t t]) ([seq (in-list seqs)])
             (add-seq t seq desc))) ])))

(define (build-host-command-tables km)
  (define bindings (keymap-bindings km))
  (hash 'global (bindings->table bindings 'global)
        'editor (bindings->table bindings 'editor)
        'navigation (bindings->table bindings 'editor #:only-group 'core.navigation)
        'input (bindings->table bindings 'input)
        'placement (bindings->table bindings 'placement)))

(define host-command-tables-for-keymap build-host-command-tables)
