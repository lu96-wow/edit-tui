#lang racket

(require rackunit
         racket/string
         "../edit-tui/app/bootstrap.rkt"
         "../edit-tui/app/plugins.rkt"
         "../edit-tui/core/model/world.rkt"
         "../edit-tui/core/model/program.rkt"
         "../edit-tui/core/model/query.rkt"
         "../edit-tui/core/model/resource.rkt"
         "../edit-tui/api/plugin.rkt"
         "../edit-tui/api/doc.rkt"
         "../edit-tui/core/model/mode.rkt"
         "../edit-tui/core/ops/step.rkt"
         "../edit-tui/core/ops/surface.rkt"
         "../edit-tui/core/ops/workflow.rkt"
         "../edit-tui/core/ops/layout.rkt"
         "../edit-tui/core/ops/session.rkt"
         "../edit-tui/plugins/indent.rkt"
         "../edit-tui/plugins/layout.rkt"
         "../edit-tui/core/api.rkt"
         "../edit-tui/core/layout/api.rkt")

(define (resize-step caps w)
  (define-values (w* _fx*) (step caps w (list 'resize 80 24)))
  w*)

(define (view-attached? w vid)
  (define l (q-layout w))
  (and l (layout-pane-for-view l vid) #t))

;;; ════════════════ 1. indent：Racket / C 对齐，text 普通换行 ════════════════

(let ()
  (define-values (p w0)
    (bootstrap #:initial-text "#lang racket\n  (foo" #:initial-name "i.rkt"
               #:initial-path "/tmp/indent-i.rkt"
               #:plugins (list indent-plugin)
               #:screen (rect 0 0 60 20)))
  (define c (make-caps p))
  (define w1 (resize-step c w0))
  (define-values (w2 _u1) (surface-set-point! c w1 editor-doc-id 1 6))
  (define-values (w3 _fx3) (surface-insert! c w2 editor-doc-id "\n"))
  (check-equal? (q-doc-text w3 editor-doc-id) "#lang racket\n  (foo\n  ")

  (define-values (p2 w0b)
    (bootstrap #:initial-text "int f() {\n    int x;" #:initial-name "i.c"
               #:initial-path "/tmp/indent-i.c"
               #:plugins (list indent-plugin)
               #:screen (rect 0 0 60 20)))
  (define c2 (make-caps p2))
  (define w1b (resize-step c2 w0b))
  (define-values (w2b _u2) (surface-set-point! c2 w1b editor-doc-id 1 10))
  (define-values (w3b _fx3b) (surface-insert! c2 w2b editor-doc-id "\n"))
  (check-equal? (q-doc-text w3b editor-doc-id) "int f() {\n    int x;\n    ")

  (define-values (p3 w0c)
    (bootstrap #:initial-text "  text" #:initial-name "i.txt"
               #:initial-path "/tmp/indent-i.txt"
               #:plugins (list indent-plugin)
               #:screen (rect 0 0 60 20)))
  (define c3 (make-caps p3))
  (define w1c (resize-step c3 w0c))
  (define-values (w2c _u3) (surface-set-point! c3 w1c editor-doc-id 0 6))
  (define-values (w3c _fx3c) (surface-insert! c3 w2c editor-doc-id "\n"))
  (check-equal? (q-doc-text w3c editor-doc-id) "  text\n"))

;;; ════════════════ 2. 行号开关：flash + 同一 doc 所有 view ════════════════

(let ()
  (define-values (p w0)
    (bootstrap #:initial-text "hello\n" #:initial-name "ln.rkt"
               #:initial-path "/tmp/ln.rkt"
               #:plugins '() #:screen (rect 0 0 60 20)))
  (define c (make-caps p))
  (define w1 (resize-step c w0))
  (check-false (q-view-line-numbers? w1 editor-vid))
  (define-values (w-extra extra-vid)
    (world-create-view-for-doc! w1 editor-doc-id))
  ;; 第二个 view 初始未开启。
  (check-false (q-view-line-numbers? w-extra extra-vid))
  (define-values (w2 _fx2) (step c w-extra (list 'key (key 'x 'ctrl))))
  (define-values (w3 _fx3) (step c w2 (list 'key (key 'n))))
  (check-true (q-view-line-numbers? w3 editor-vid))
  (check-true (q-view-line-numbers? w3 extra-vid))
  (check-equal? (q-flash w3) "line numbers: on")
  (define-values (w4 _fx4) (step c w3 (list 'key (key 'x 'ctrl))))
  (define-values (w5 _fx5) (step c w4 (list 'key (key 'n))))
  (check-false (q-view-line-numbers? w5 editor-vid))
  (check-false (q-view-line-numbers? w5 extra-vid))
  (check-equal? (q-flash w5) "line numbers: off"))

;;; ════════════════ 3. status line：area:N ════════════════

(let ()
  (define-values (p w0)
    (bootstrap #:initial-text "hi" #:initial-name "s.txt"
               #:initial-path "/tmp/status-s.txt"
               #:plugins '() #:screen (rect 0 0 60 20)))
  (define c (make-caps p))
  (define w1 (resize-step c w0))
  (check-true (string-contains? (q-view-text w1 (q-display-view-id-for w1 'core 'status)) "area:1"))
  (define-values (w2 _fx2) (step c w1 (list 'key (key (string->symbol "2") 'alt))))
  (check-equal? (q-current-area w2) 2)
  (check-true (string-contains? (q-view-text w2 (q-display-view-id-for w2 'core 'status)) "area:2")))

;;; ════════════════ 4. help：完整内容 / 只读 / 聚焦 / flash ════════════════

(let ()
  (define-values (p w0)
    (bootstrap #:initial-text "hello" #:initial-name "h.rkt"
               #:initial-path "/tmp/help-h.rkt"
               #:plugins (default-plugins "/tmp") #:screen (rect 0 0 80 24)))
  (define c (make-caps p))
  (define w1 (resize-step c w0))
  (define help-doc (for/first ([did (in-list (q-doc-ids w1))]
                               #:when (equal? (q-doc-role w1 did) 'system))
                     did))
  (check-true (and help-doc #t))
  (define help-text0 (q-doc-text w1 help-doc))
  (for ([needle (in-list '("Find / Replace" "Bilingual" "Completion"
                           "File Tree" "Resources" "Input bar"
                           "Placement"))])
    (check-true (string-contains? help-text0 needle)))
  (check-true (q-doc-readonly? w1 help-doc))
  (define-values (w2 _fx2) (step c w1 (list 'key (key 'x 'ctrl))))
  (define-values (w3 _fx3) (step c w2 (list 'key (key 'h))))
  (define help-vid (q-focus-view-id w3))
  (check-equal? (q-focus-pane-kind w3) 'editor)
  (check-equal? (q-doc-role w3 (q-view-doc-id w3 help-vid)) 'system)
  (check-true (string-contains? (q-view-text w3 help-vid) "edit-tui help"))
  (check-equal? (q-flash w3) "help opened")
  (check-true (view-attached? w3 help-vid))
  ;; 只读：输入不会改 help buffer。
  (define before (q-doc-text w3 help-doc))
  (define-values (w4 _fx4) (step c w3 (list 'key (key 'z))))
  (check-equal? (q-doc-text w4 help-doc) before)
  ;; 再 C-x h 只聚焦并 flash "help"。
  (define-values (w5 _fx5) (step c w4 (list 'key (key 'x 'ctrl))))
  (define-values (w6 _fx6) (step c w5 (list 'key (key 'h))))
  (check-equal? (q-focus-view-id w6) help-vid)
  (check-equal? (q-flash w6) "help"))

;;; ════════════════ 5. resource 级动态 command-stack ════════════════

(let ()
  (define (stack-table command-id)
    (command-table-add
     command-table-empty
     (list (key 't 'ctrl))
     (list (cons 'stack-test
                 (list 'named-command 'stack-test command-id)))))
  (define stack-plugin
    (make-plugin
     #:id 'stack-test
     #:state 0
     #:named-commands
     (list
      (cons 'custom-a
            (lambda (caps world ps)
              (values (flash-world world "A") ps '())))
      (cons 'custom-b
            (lambda (caps world ps)
              (values (flash-world world "B") ps '()))))))
  (define-values (p w0)
    (bootstrap #:initial-text "A" #:initial-name "a.txt"
               #:initial-path "/tmp/stack-a.txt"
               #:plugins (list stack-plugin)
               #:keymap-command-tables
               (hash 'custom-a (stack-table 'custom-a)
                     'custom-b (stack-table 'custom-b))
               #:screen (rect 0 0 60 20)))
  (define c (make-caps p))
  (define w1 (resize-step c w0))
  ;; 打开第二个文件并放入同一个 editor pane。
  (define-values (w-open fx-open) (open-file! c w1 "/tmp/stack-b.txt"))
  (define req
    (for/first ([e (in-list fx-open)]
                #:when (and (pair? e) (eq? (car e) 'effect)
                            (eq? (cadr e) 'fs/read)))
      (caddr e)))
  (define-values (w-b0 _fx-b0)
    (step c w-open (list 'io-result req #t "B")))
  (define vid-b (placement-view-id w-b0))
  (define-values (w-b1 _fx-b1) (placement-commit w-b0 c))
  (define ra (resources-find-path (q-resources w-b1) "/tmp/stack-a.txt"))
  (define rb (resources-find-path (q-resources w-b1) "/tmp/stack-b.txt"))
  (check-true (and ra rb #t))
  (define rs1 (resources-set-command-stack
               (q-resources w-b1) (resource-id ra)
               (list 'command-stack 'custom-a 'editor)))
  (define rs2 (resources-set-command-stack
               rs1 (resource-id rb)
               (list 'command-stack 'custom-b 'editor)))
  (define w-b2 (world-with-resources w-b1 rs2))

  ;; view A 激活 -> custom-a 键表。
  (define-values (w-a-focus _fx-af ok-a?) (world-focus-view-if-attached! w-b2 editor-vid))
  (check-true ok-a?)
  (define-values (w-fa _fxa) (step c w-a-focus (list 'key (key 't 'ctrl))))
  (check-equal? (q-flash w-fa) "A")
  ;; 同一个 pane 切到 view B -> resource B 的键表立即生效。
  (define-values (w-b-focus _fx-bf ok-b?) (world-focus-view-if-attached! w-fa vid-b))
  (check-true ok-b?)
  (define-values (w-fb _fxb) (step c w-b-focus (list 'key (key 't 'ctrl))))
  (check-equal? (q-flash w-fb) "B"))

;;; ════════════════ 6. layout hook：validate 否决 / observe；focus / close ════════════════

(let ()
  (define observed '())
  (define veto-plugin
    (make-plugin
     #:id 'layout-veto
     #:state 0
     #:hooks
     (list
      (make-hook #:owner 'layout-veto #:id 'veto
                 #:operation 'layout-split #:phase 'validate
                 #:fn (lambda (caps world ctx ps)
                        (set! observed (append observed (list 'veto)))
                        (values ctx (add1 ps) '() #f))))))
  (define-values (p w0)
    (bootstrap #:initial-text "x" #:initial-name "l.txt"
               #:initial-path "/tmp/layout-l.txt"
               #:plugins (list veto-plugin)
               #:screen (rect 0 0 60 20)))
  (define c (make-caps p))
  (define w1 (resize-step c w0))
  (define-values (w2 _fx2) (world-split! c w1 'right))
  (check-equal? (length (q-visible-editor-panes w2)) 1)
  (check-equal? (world-plugin-state w2 'layout-veto) 1)
  (check-equal? observed '(veto))

  (define seen '())
  (define observe-plugin
    (make-plugin
     #:id 'layout-observe
     #:state 0
     #:hooks
     (list
      (make-hook #:owner 'layout-observe #:id 'obs
                 #:operation 'layout-split #:phase 'observe
                 #:fn (lambda (caps world ctx ps)
                        (check-true (layout-context? ctx))
                        (set! seen (append seen (list (layout-context-action ctx))))
                        (values world (add1 ps) '())))
      (make-hook #:owner 'layout-observe #:id 'obs-close
                 #:operation 'layout-close #:phase 'observe
                 #:fn (lambda (caps world ctx ps)
                        (set! seen (append seen (list (layout-context-action ctx))))
                        (values world (add1 ps) '())))
      (make-hook #:owner 'layout-observe #:id 'obs-focus
                 #:operation 'layout-focus #:phase 'observe
                 #:fn (lambda (caps world ctx ps)
                        (set! seen (append seen (list (layout-context-action ctx))))
                        (values world (add1 ps) '()))))))
  (define-values (p2 w0b)
    (bootstrap #:initial-text "x" #:initial-name "l.txt"
               #:initial-path "/tmp/layout-l.txt"
               #:plugins (list layout-plugin observe-plugin)
               #:screen (rect 0 0 60 20)))
  (define c2 (make-caps p2))
  (define wb1 (resize-step c2 w0b))
  ;; C-w right -> split；after hook observe 生效。
  (define-values (wb2 _f2) (step c2 wb1 (list 'key (key 'w 'ctrl))))
  (define-values (wb3 _f3) (step c2 wb2 (list 'key (key 'right))))
  (check-equal? (length (q-visible-editor-panes wb3)) 2)
  (check-equal? (world-plugin-state wb3 'layout-observe) 1)
  ;; C-x left -> focus hook。
  (define-values (wb4 _f4) (step c2 wb3 (list 'key (key 'x 'ctrl))))
  (define-values (wb5 _f5) (step c2 wb4 (list 'key (key 'left))))
  (check-equal? (world-plugin-state wb5 'layout-observe) 2)
  ;; C-w d -> close hook。
  (define-values (wb6 _f6) (step c2 wb5 (list 'key (key 'w 'ctrl))))
  (define-values (wb7 _f7) (step c2 wb6 (list 'key (key 'd))))
  (check-equal? (world-plugin-state wb7 'layout-observe) 3)
  (check-equal? seen '(split focus close)))


;;; ════════════════ 7. 持久命令模式：未绑定键不插入 / 退出 flash ════════════════

(let ()
  (define-values (p w0)
    (bootstrap #:initial-text "abc" #:initial-name "m.txt"
               #:initial-path "/tmp/mode-m.txt"
               #:plugins (list layout-plugin)
               #:screen (rect 0 0 60 20)))
  (define c (make-caps p))
  (define w1 (resize-step c w0))
  (define-values (w2 _f1) (step c w1 (list 'key (key 'w 'ctrl))))
  (define-values (w3 _f2) (step c w2 (list 'key (key 'c))))
  (check-eq? (car (q-modal w3)) 'command-mode)
  (check-equal? (caddr (q-modal w3)) 'resize)
  (define before (q-doc-text w3 editor-doc-id))
  ;; 模式内未绑定键：不插入文本，保持模式，flash 提示退出键。
  (define-values (w4 _f3) (step c w3 (list 'key (key 'x))))
  (check-equal? (q-doc-text w4 editor-doc-id) before)
  (check-eq? (car (q-modal w4)) 'command-mode)
  (check-equal? (q-flash w4) "resize mode: C-b exits")
  ;; C-b 退出 resize 模式。
  (define-values (w5 _f4) (step c w4 (list 'key (key 'b 'ctrl))))
  (check-false (q-modal w5))
  (check-equal? (q-flash w5) "mode exited"))


;;; ════════════════ 8. 多编辑区预建 0..9 与切换 ════════════════

(let ()
  (define-values (p w0)
    (bootstrap #:initial-text "hello" #:initial-name "a.rkt"
               #:initial-path "/tmp/area-a.rkt"
               #:plugins '() #:screen (rect 0 0 60 20)))
  (define c (make-caps p))
  (define w1 (resize-step c w0))
  (for ([i (in-range 10)] #:unless (= i 1))
    (check-true (hash-has-key? (q-areas w1) i) (format "area ~a 应预建" i)))
  (check-false (hash-has-key? (q-areas w1) 1))
  (define-values (w2 _f2) (step c w1 (list 'key (key (string->symbol "9") 'alt))))
  (check-equal? (q-current-area w2) 9)
  (check-false (q-focus-view-id w2))
  (define-values (w3 _f3) (step c w2 (list 'key (key (string->symbol "1") 'alt))))
  (check-equal? (q-current-area w3) 1)
  (check-equal? (q-focus-view-id w3) editor-vid))

(displayln "edit-tui-test/remaining-parity.rkt: ok")
