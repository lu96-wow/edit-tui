#lang racket

;;; 审计补齐后的细节 parity 回归：
;;;   · resource-display-path / 状态栏相对路径
;;;   · 多编辑区跨 area 的 open / focus / create-view / close / derived 清理
;;;   · 默认布局规则
;;;   · filetree 自定义 hidden-entry?
;;;   · surface replace-* 的校验 flash
;;;   · docs 标识符按 Racket lexer 提取（string->symbol）
;;;   · 非 key/paste 事件关闭输入栏；非 mouse 事件清 select-drag
;;;   · save 异步结果不把保存期间的新编辑误标为 clean

(require rackunit
         racket/file
         racket/path
         racket/string
         "../edit-tui/app/bootstrap.rkt"
         "../edit-tui/app/plugins.rkt"
         "../edit-tui/api/resource.rkt"
         "../edit-tui/api/doc.rkt"
         "../edit-tui/api/query.rkt"
         "../edit-tui/api/layout.rkt"
         "../edit-tui/api/session.rkt"
         (only-in "../edit-tui/core/ops/projection.rkt" world-set-view-cursor!)
         "../edit-tui/core/model/world.rkt"
         "../edit-tui/core/model/query.rkt"
         "../edit-tui/core/model/program.rkt"
         "../edit-tui/core/model/resource.rkt"
         "../edit-tui/core/model/frame.rkt"
         "../edit-tui/core/model/mode.rkt"
         "../edit-tui/core/model/overlay.rkt"
         "../edit-tui/core/ops/runtime.rkt"
         "../edit-tui/core/ops/step.rkt"
         "../edit-tui/core/ops/surface.rkt"
         "../edit-tui/core/ops/workflow.rkt"
         "../edit-tui/core/ops/session.rkt"
         "../edit-tui/core/ops/layout.rkt"
         "../edit-tui/plugins/filetree.rkt"
         "../edit-tui/plugins/layout.rkt"
         "../edit-tui/plugins/docs.rkt"
         "../edit-tui/plugins/workspace.rkt"
         "../edit-tui/config/layout.rkt"
         "../edit-tui/core/api.rkt"
         "../edit-tui/core/layout/api.rkt"
         "../edit-tui/core/layout/config.rkt"
         (only-in "../edit-tui/core/job/api.rkt" service)
         (only-in "../edit-tui/core/model/plugin.rkt" make-plugin)
         "../edit-tui/core/pane/api.rkt"
         "../edit-tui/lang/racket/parse/pool.rkt"
         "../edit-tui/host/effects.rkt")

(define (resize-step caps w)
  (define-values (w* _fx*) (step caps w (list 'resize 80 24)))
  w*)

;;; ════════════════ 1. resource display path / 状态栏 ════════════════

(let* ([root (make-temporary-directory)]
       [outside (make-temporary-directory)]
       [inside (build-path root "a.rkt")]
       [nested (build-path root "sub" "b.rkt")]
       [outside-file (build-path outside "c.rkt")])
  (make-directory (build-path root "sub"))
  (display-to-file "a" inside #:exists 'replace)
  (display-to-file "b" nested #:exists 'replace)
  (display-to-file "c" outside-file #:exists 'replace)
  (define root* (resource-normalize-path root))
  (check-equal? (resource-display-path root* root*) ".")
  (check-equal? (resource-display-path root* inside) "a.rkt")
  (check-equal? (resource-display-path root* nested)
                (path->string (build-path "sub" "b.rkt")))
  (check-equal? (resource-display-path root* outside-file)
                (resource-normalize-path outside-file))
  (check-equal? (resource-display-path #f inside) (resource-normalize-path inside))

  ;; 状态栏显示 workspace 内相对路径。
  (define-values (p w0)
    (bootstrap #:initial-text "hello"
               #:initial-name "a.rkt"
               #:initial-path (path->string inside)
               #:initial-resource? #t
               #:workspace-root root*
               #:plugins '()
               #:screen (rect 0 0 80 24)))
  (define c (make-caps p))
  (define w1 (resize-step c w0))
  (define status (q-view-text w1 (q-display-view-id-for w1 'core 'status)))
  (check-true (string-contains? status "a.rkt"))
  (check-false (string-contains? status (path->string inside)))
  (delete-directory/files root)
  (delete-directory/files outside))

;;; ════════════════ 2. 默认布局规则与旧版一致 ════════════════

(let ()
  (define (rule k) (config-pane-rule default-layout-config k))
  (check-true (pane-rule-splittable? (rule 'editor)))
  (check-true (pane-rule-deletable? (rule 'editor)))
  (check-equal? (pane-rule-min-w (rule 'editor)) 1)
  (check-equal? (pane-rule-min-h (rule 'editor)) 1)

  (check-true (pane-rule-hideable? (rule 'sidebar)))
  (check-equal? (pane-rule-min-w (rule 'sidebar)) 8)

  (check-false (pane-rule-focusable? (rule 'status)))
  (check-false (pane-rule-hideable? (rule 'status)))
  (check-equal? (pane-rule-min-w (rule 'status)) 1)
  (check-equal? (pane-rule-min-h (rule 'status)) 1)

  (for ([k (in-list '(docs errors))])
    (check-true (pane-rule-hideable? (rule k)))
    (check-false (pane-rule-deletable? (rule k)))
    (check-equal? (pane-rule-min-w (rule k)) 1)
    (check-equal? (pane-rule-min-h (rule k)) 3)))

;;; ════════════════ 3. 跨 area view 生命周期 ════════════════

(define (all-view-ids w)
  (define cur
    (append*
     (for/list ([pid (in-list (layout-pane-ids (q-layout w)))])
       (pane-views (layout-pane (q-layout w) pid)))))
  (define inactive
    (append*
     (for/list ([(aid area) (in-hash (q-areas w))])
       (define al (editor-area-layout area))
       (append*
        (for/list ([pid (in-list (layout-pane-ids al))])
          (pane-views (layout-pane al pid)))))))
  (append cur inactive))

(let ()
  (define root (make-temporary-directory))
  (define file (build-path root "a.txt"))
  (display-to-file "hello" file #:exists 'replace)
  (define-values (p w0)
    (bootstrap #:initial-text "" #:initial-name "" #:initial-resource? #f
               #:workspace-root root #:plugins '() #:screen (rect 0 0 60 20)))
  (define caps (make-caps p))

  ;; 在 area1 打开并放置文件。
  (define-values (wo fxo) (open-file! caps w0 (path->string file)))
  (define req* (caddr (for/first ([e (in-list fxo)]
                                  #:when (and (pair? e) (eq? (car e) 'effect)
                                              (eq? (cadr e) 'fs/read)))
                        e)))
  (define-values (w-file1 _u2) (step caps wo (list 'io-result req* #t "hello")))
  (define vid (placement-view-id w-file1))
  (define-values (w1 _u3) (placement-commit w-file1 caps))
  (define r (q-resource-for-view w1 vid))
  (check-true (and r #t))
  (check-equal? (q-current-area w1) 1)
  (check-true (and (member vid (all-view-ids w1)) #t))

  ;; 切到 area4 后 focus 已附着在 area1 的 view：自动切回 area1。
  (define-values (w4 _u4) (step caps w1 (list 'key (key (string->symbol "4") 'alt))))
  (check-equal? (q-current-area w4) 4)
  (define-values (w-focus _fx-focus attached?)
    (world-focus-view-if-attached! w4 vid))
  (check-true attached?)
  (check-equal? (q-current-area w-focus) 1)
  (check-equal? (q-focus-view-id w-focus) vid)

  ;; 在 area4 再次打开同一文件：切回 area1 聚焦已有 view，不进入 placement。
  (define-values (w4b _u5) (step caps w-focus (list 'key (key (string->symbol "4") 'alt))))
  (define-values (w-reopen _fx-reopen) (open-file! caps w4b (path->string file)))
  (check-equal? (q-current-area w-reopen) 1)
  (check-equal? (q-focus-view-id w-reopen) vid)
  (check-false (q-modal w-reopen))
  (check-equal? (length (filter (lambda (x) (equal? x vid)) (all-view-ids w-reopen))) 1)

  ;; 在 area4 create-view：切到 anchor 所在 area1 并作为 tab 挂上。
  (define-values (w4c _u6) (step caps w-reopen (list 'key (key (string->symbol "4") 'alt))))
  (define before-views (all-view-ids w4c))
  (define-values (w-cv _fx-cv) (world-create-view-for-resource! w4c (resource-id r) caps))
  (check-equal? (q-current-area w-cv) 1)
  (check-equal? (length (filter (lambda (x) (equal? x vid)) (all-view-ids w-cv))) 1)
  (define new-vids (filter (lambda (x) (not (member x before-views))) (all-view-ids w-cv)))
  (check-equal? (length new-vids) 1)

  ;; 在 area4 关闭 resource：所有 area 的 view 都清掉。
  (define-values (w4d _u7) (step caps w-cv (list 'key (key (string->symbol "4") 'alt))))
  (define-values (w-closed _fx-closed) (close-resource! caps w4d (resource-id r)))
  (check-false (q-resource-for-doc w-closed (resource-doc-id r)))
  (check-false (member vid (all-view-ids w-closed)))
  (check-false (member (car new-vids) (all-view-ids w-closed)))

  ;; inactive area 的 derived view 在 source close 时一起清理。
  (define-values (w-back1 _u7b)
    (step caps w-closed (list 'key (key (string->symbol "1") 'alt))))
  (define-values (wo2 fxo2) (open-file! caps w-back1 (path->string file)))
  (define req2 (caddr (for/first ([e (in-list fxo2)]
                                   #:when (and (pair? e) (eq? (car e) 'effect)
                                               (eq? (cadr e) 'fs/read)))
                         e)))
  (define-values (w-file2 _u8) (step caps wo2 (list 'io-result req2 #t "hello")))
  (define src-vid (placement-view-id w-file2))
  (define-values (w2 _u9) (placement-commit w-file2 caps))
  (define src-r (q-resource-for-view w2 src-vid))
  (define src-did (resource-doc-id src-r))
  (define-values (w-der mdid mvid)
    (world-create-derived-doc! w2 'test src-did 'intent "mirror" "mirror\n"))
  (define-values (w-der2 attached-m?)
    (world-attach-view-in-new-split! w-der src-vid mvid 'right))
  (check-true attached-m?)
  (check-true (and (member mvid (all-view-ids w-der2)) #t))
  (define-values (w4e _u10) (step caps w-der2 (list 'key (key (string->symbol "4") 'alt))))
  (check-true (and (q-view-location w4e mvid) #t))
  (check-false (frame-view-in-current-area? (world-frame w4e) mvid))
  (define-values (w-source-closed _u11)
    (close-resource! caps w4e (resource-id src-r)))
  (check-false (q-doc w-source-closed mdid))
  (check-false (member mvid (all-view-ids w-source-closed)))
  (delete-directory/files root))

;;; ════════════════ 4. filetree 自定义 hidden-entry? ════════════════

(let ()
  (define root (make-temporary-directory))
  (display-to-file "a" (build-path root "a.txt") #:exists 'replace)
  (display-to-file "b" (build-path root "b.rkt") #:exists 'replace)
  (define-values (p w0)
    (bootstrap #:initial-text "" #:initial-name "" #:initial-resource? #f
               #:workspace-root root
               #:plugins (list (make-filetree-plugin
                                #:root root
                                #:hidden-entry?
                                (lambda (p) (string-suffix? (path->string p) ".txt"))))
               #:screen (rect 0 0 60 20)))
  (define c (make-caps p))
  (define w1 (run-headless p w0 (list (list 'resize 60 20)) #:max-steps 50))
  (define text (q-view-text w1 (q-display-view-id-for w1 'filetree 'main)))
  (check-false (string-contains? text "a.txt"))
  (check-true (string-contains? text "b.rkt"))
  (delete-directory/files root))

;;; ════════════════ 5. replace-* 校验 flash ════════════════

(let ()
  (define-values (p w0)
    (bootstrap #:initial-text "a\nb\nc" #:initial-name "a.txt"
               #:initial-path "/tmp/parity-audit-a.txt"
               #:initial-resource? #t #:plugins '()
               #:screen (rect 0 0 60 20)))
  (define c (make-caps p))
  (define w1 (resize-step c w0))
  (define-values (w-bad _fx1)
    (surface-replace-lines! c w1 editor-vid 9 10 '("x")))
  (check-equal? (q-doc-text w-bad editor-doc-id) "a\nb\nc")
  (check-equal? (q-flash w-bad) "replace-lines: bad line range")

  (define-values (w-der mdid mvid)
    (world-create-derived-doc! w-bad 'test editor-doc-id 'intent "mirror" "d\n"))
  (define-values (w-der-bad _fx2)
    (surface-replace-lines! c w-der mvid 0 1 '("x")))
  (check-equal? (q-doc-text w-der-bad mdid) "d\n")
  (check-true (string-contains? (q-flash w-der-bad) "replace-lines"))
  (define-values (w-rder-bad _fx3)
    (surface-replace-range! c w-der mvid (range (point 0 0) (point 0 1)) "x"))
  (check-true (string-contains? (q-flash w-rder-bad) "replace-range")))

;;; ════════════════ 6. docs 标识符 lexer 提取 ════════════════

(let ()
  (define text "#lang racket\n(string->symbol \"x\")\n")
  (define-values (p w0)
    (bootstrap #:initial-text text #:initial-name "a.rkt"
               #:initial-path "/tmp/parity-audit-a.rkt"
               #:initial-resource? #t
               #:plugins (list workspace-plugin
                               (make-docs-plugin #:pane-id 'docs))
               #:screen (rect 0 0 60 20)))
  (define c (make-caps p))
  (define w1 (resize-step c w0))
  (define-values (w2 _fx2) (surface-set-point! c w1 editor-vid 1 4))
  (define-values (w3 fx3) (step c w2 (list 'key (key 'd 'alt))))
  (define docs-job
    (for/first ([e (in-list fx3)]
                #:when (and (pair? e) (eq? (car e) 'effect)
                            (eq? (cadr e) 'job/submit)
                            (eq? (list-ref e 3) 'docs)))
      e))
  (check-true (and docs-job #t))
  (check-equal? (list-ref docs-job 5) (list 'docs "string->symbol"))
  (void w3))

;;; ════════════════ 7. 事件归一化 ════════════════

(let ()
  (define-values (p w0)
    (bootstrap #:initial-text "abc" #:initial-name "a.txt"
               #:initial-path "/tmp/parity-audit-a.txt"
               #:initial-resource? #t #:plugins '()
               #:screen (rect 0 0 60 20)))
  (define c (make-caps p))
  (define w1 (resize-step c w0))

  ;; resize 关闭输入栏。
  (define-values (w-in _fx1) (find-open-prompt w1 c))
  (check-equal? (q-modal w-in) 'input)
  (define-values (w-resized _fx2) (step c w-in (list 'resize 60 20)))
  (check-false (q-modal w-resized))
  (check-false (input-active? w-resized))

  ;; 鼠标按内容区产生 select-drag；随后 key 事件清掉它。
  (define r (q-content-rect w-resized))
  (define-values (w-press _fx3)
    (step c w-resized (list 'mouse 'press (+ (rect-y r) 1) (+ (rect-x r) 1))))
  (check-equal? (car (q-pointer w-press)) 'select-drag)
  (define-values (w-key _fx4) (step c w-press (list 'key (key 'z))))
  (check-false (q-pointer w-key)))

;;; ════════════════ 8. save 异步竞态：保存期间编辑仍 dirty ════════════════

(let ()
  (define root (make-temporary-directory))
  (define file (build-path root "a.txt"))
  (display-to-file "abc" file #:exists 'replace)
  (define-values (p w0)
    (bootstrap #:initial-text "abc" #:initial-name "a.txt"
               #:initial-path (path->string file)
               #:initial-resource? #t #:workspace-root root
               #:plugins '() #:screen (rect 0 0 60 20)))
  (define c (make-caps p))
  (define w1 (resize-step c w0))
  (define-values (w2 _fx2) (step c w1 (list 'key (key 'x))))
  ;; C-s -> save-confirm -> y enter -> fs/write effect。
  (define-values (w3 _fx3) (step c w2 (list 'key (key 's 'ctrl))))
  (define-values (w4 _fx4) (step c w3 (list 'key (key 'y))))
  (define-values (w5 fx5) (step c w4 (list 'key (key 'enter))))
  (define eff (for/first ([e (in-list fx5)]
                          #:when (and (pair? e) (eq? (car e) 'effect)
                                      (eq? (cadr e) 'fs/write)))
              e))
  (check-true (and eff #t))
  (define req (caddr eff))
  ;; 写盘尚未完成时继续编辑。
  (define-values (w6 _fx6) (step c w5 (list 'key (key 'y))))
  (define-values (w7 _fx7) (step c w6 (list 'io-result req #t #t)))
  (define r (q-resource-for-doc w7 editor-doc-id))
  (check-true (resource-dirty? r (q-doc-content-version w7 editor-doc-id)))
  (delete-directory/files root))

;;; ════════════════ 9. 显式缓存接口（语言层不持有模块级 cache） ════════════════

(let ()
  (define cache (make-hash))
  (define exports1 (module-exports 'racket/base cache))
  (check-true (pair? exports1))
  (check-true (hash-has-key? cache (list 'module-exports 'racket/base)))
  (define exports2 (module-exports 'racket/base cache))
  (check-equal? exports2 exports1))

;;; ════════════════ 10. help 细节内容 ════════════════

(let ()
  (define-values (p w0)
    (bootstrap #:initial-text "hello" #:initial-name "a.txt"
               #:initial-path "/tmp/parity-audit-a.txt"
               #:initial-resource? #t
               #:plugins (default-plugins "/tmp")
               #:screen (rect 0 0 80 24)))
  (define help-doc
    (for/first ([did (in-list (q-doc-ids w0))]
                #:when (equal? (q-doc-role w0 did) 'system))
      did))
  (define help-text (q-doc-text w0 help-doc))
  (for ([needle (in-list '("General" "Layout" "File Tree" "Resources" "Completion" "Docs"))])
    (check-true (string-contains? help-text needle) needle))
  (void p))

;;; ════════════════ 11. overlay 只当前 area 渲染；job service 冲突报错 ════════════════

(let ()
  (define overlay-plugin
    (make-plugin
     #:id 'overlay-test
     #:state #t
     #:overlays (lambda (w ps)
                  (list (make-editor-overlay 999 (rect 0 0 5 3)
                                             #:anchor-view-id editor-vid)))))
  (define-values (p w0)
    (bootstrap #:initial-text "abc" #:initial-name "a.txt"
               #:initial-path "/tmp/parity-audit-a.txt"
               #:initial-resource? #t #:plugins (list overlay-plugin)
               #:screen (rect 0 0 60 20)))
  (define c (make-caps p))
  (define w1 (resize-step c w0))
  (define-values (_w2 ovs1) (run-plugin-overlays c w1))
  (check-equal? (length ovs1) 1)
  (define-values (w-area2 _fx2)
    (step c w1 (list 'key (key (string->symbol "2") 'alt))))
  (define-values (_w3 ovs2) (run-plugin-overlays c w-area2))
  (check-equal? ovs2 '())
  (define-values (w-area1 _fx3)
    (step c w-area2 (list 'key (key (string->symbol "1") 'alt))))
  (define-values (_w4 ovs3) (run-plugin-overlays c w-area1))
  (check-equal? (length ovs3) 1))

(let ()
  (define p1 (make-plugin #:id 'x #:services (list (service 'dup (lambda (x) x)))))
  (define p2 (make-plugin #:id 'y #:services (list (service 'dup (lambda (x) x)))))
  (check-exn exn:fail?
             (lambda ()
               (bootstrap #:initial-text "" #:initial-name "" #:initial-resource? #f
                          #:plugins (list p1 p2)
                          #:screen (rect 0 0 40 10)))))

;;; ════════════════ 12. filetree IO：失败保留输入栏 + 记录 error；目录重命名更新已打开资源 ════════════════

(let ()
  (define root (make-temporary-directory))
  (define existing (build-path root "dup.txt"))
  (display-to-file "keep" existing #:exists 'truncate)
  (define-values (p w0)
    (bootstrap #:initial-text "" #:initial-name "" #:initial-resource? #f
               #:workspace-root root
               #:plugins (list layout-plugin
                               (make-filetree-plugin #:root root))
               #:screen (rect 0 0 60 20)))
  (define caps (make-caps p))
  (define (run w events) (run-headless p w events #:max-steps 300))
  (define w1 (run w0 (list (list 'key (key 'x 'ctrl))
                           (list 'key (key 'left)))))
  (define w2 (run w1 (list (list 'key (key 'f 'ctrl))
                           (list 'key (key 'n)))))
  (define w3
    (run w2 (append (for/list ([c (in-string "dup.txt")]) (list 'key (key c)))
                    (list (list 'key (key 'enter))))))
  (check-true (string-contains? (q-flash w3) "create failed:"))
  (check-equal? (file->string existing) "keep")
  ;; 输入栏重新打开，保留原 kind 与文本。
  (check-equal? (q-modal w3) 'input)
  (check-equal? (input-state-kind (q-input-seed w3)) 'filetree-create-file)
  (check-equal? (input-state-text (q-input-seed w3)) "dup.txt")
  ;; IO 失败进入 error 表。
  (define err (car (q-errors w3)))
  (check-eq? (list-ref err 3) 'io)
  (check-equal? (list-ref err 5) (list 'filetree-create (resource-normalize-path existing)))
  (delete-directory/files root))

(let ()
  (define root (make-temporary-directory))
  (define dir (build-path root "sub"))
  (define file (build-path dir "f.txt"))
  (make-directory dir)
  (display-to-file "data" file #:exists 'truncate)
  (define-values (p w0)
    (bootstrap #:initial-text "" #:initial-name "" #:initial-resource? #f
               #:workspace-root root
               #:plugins (list layout-plugin
                               (make-filetree-plugin #:root root))
               #:screen (rect 0 0 60 20)))
  (define caps (make-caps p))
  (define (run w events) (run-headless p w events #:max-steps 400))
  ;; 打开 dir/f.txt 并提交 placement。
  (define-values (wo fxo) (open-file! caps w0 (path->string file)))
  (define req (caddr (for/first ([e (in-list fxo)]
                                  #:when (and (pair? e) (eq? (car e) 'effect)
                                              (eq? (cadr e) 'fs/read)))
                        e)))
  (define wf0 (run wo (list (list 'io-result req #t "data"))))
  (define vid (placement-view-id wf0))
  (define-values (wf1 _u2) (placement-commit wf0 caps))
  (define res (q-resource-for-view wf1 vid))
  ;; 聚焦 sidebar 并等待 scan。
  (define w1 (run wf1 (list (list 'key (key 'x 'ctrl))
                            (list 'key (key 'left)))))
  (define lines (string-split (q-view-text w1 (q-display-view-id-for w1 'filetree 'main)) "\n" #:trim? #f))
  (define dir-line
    (for/first ([l (in-list lines)] [i (in-naturals)]
                #:when (string=? (string-trim l) "sub"))
      i))
  (check-true (and dir-line #t))
  (define-values (w1p _u3)
    (world-set-view-cursor! w1 (q-display-view-id-for w1 'filetree 'main) dir-line #:column 0))
  ;; C-f r：预填 sub，改成 sub2。
  (define w2 (run w1p (list (list 'key (key 'f 'ctrl))
                            (list 'key (key 'r)))))
  (check-equal? (input-state-kind (q-input-seed w2)) 'filetree-rename)
  (define w3
    (run w2 (append (for/list ([_ (in-range 3)]) (list 'key (key 'backspace)))
                    (for/list ([c (in-string "sub2")]) (list 'key (key c)))
                    (list (list 'key (key 'enter))))))
  (check-true (file-exists? (build-path root "sub2" "f.txt")))
  (check-false (directory-exists? dir))
  (check-equal? (resource-path (q-resource-for-doc w3 (resource-doc-id res)))
                (resource-normalize-path (build-path root "sub2" "f.txt")))
  (delete-directory/files root))

;;; ════════════════ 13. C-x h 跨 area 聚焦 help，不重复挂载 ════════════════

(let ()
  (define-values (p w0)
    (bootstrap #:initial-text "abc" #:initial-name "a.txt"
               #:initial-path "/tmp/parity-audit-a.txt"
               #:initial-resource? #t #:plugins '()
               #:screen (rect 0 0 60 20)))
  (define c (make-caps p))
  (define w1 (resize-step c w0))
  (define-values (w2 _fx2) (step c w1 (list 'key (key 'x 'ctrl))))
  (define-values (w3 _fx3) (step c w2 (list 'key (key 'h))))
  (define help-vid (q-focus-view-id w3))
  (check-equal? (q-focus-pane-kind w3) 'editor)
  (define-values (w4 _fx4)
    (step c w3 (list 'key (key (string->symbol "2") 'alt))))
  (check-equal? (q-current-area w4) 2)
  (define-values (w5 _fx5) (step c w4 (list 'key (key 'x 'ctrl))))
  (define-values (w6 _fx6) (step c w5 (list 'key (key 'h))))
  (check-equal? (q-current-area w6) 1)
  (check-equal? (q-focus-view-id w6) help-vid)
  (check-equal? (length (filter (lambda (x) (equal? x help-vid)) (all-view-ids w6))) 1)
  (check-equal? (q-flash w6) "help"))

(displayln "edit-tui-test/parity-audit.rkt: ok")
