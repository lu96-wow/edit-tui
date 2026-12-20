#lang racket

(require rackunit
         racket/string
         "../edit-tui/app/bootstrap.rkt"
         "../edit-tui/core/model/world.rkt"
         "../edit-tui/core/model/program.rkt"
         "../edit-tui/core/model/session.rkt"
         "../edit-tui/api/query.rkt"
         "../edit-tui/api/doc.rkt"
         "../edit-tui/api/layout.rkt"
         "../edit-tui/api/runtime.rkt"
         "../edit-tui/api/session.rkt"
         (only-in "../edit-tui/core/ops/projection.rkt" world-set-view-cursor!)
         "../edit-tui/core/api.rkt"
         "../edit-tui/core/layout/api.rkt"
         "../edit-tui/core/ops/step.rkt"
         "../edit-tui/core/ops/surface.rkt"
         (only-in "../edit-tui/core/ops/action.rkt" resolve-action-effects)
         "../edit-tui/host/effects.rkt"
         "../edit-tui/plugins/racket-color.rkt"
         "../edit-tui/plugins/workspace.rkt"
         "../edit-tui/plugins/bilingual.rkt"
         "../edit-tui/plugins/completion.rkt"
         "../edit-tui/plugins/docs.rkt"
         "../edit-tui/plugins/docs-model.rkt"
         (prefix-in bm: "../edit-tui/lang/racket/bilingual/model.rkt")
         (prefix-in bl: "../edit-tui/lang/racket/bilingual/lexicon.rkt")
         (prefix-in bt: "../edit-tui/lang/racket/bilingual/translate.rkt"))

;;; ════════════════ 0. 语言包 registry ════════════════
(check-equal? (bm:translator-id (bt:translator-for-target-language "zh-CN"))
              'zh-racket)
(check-equal? (bm:translator-id (bt:translator-for-id 'zh-racket))
              'zh-racket)
;; 按文字体系识别 target-language，不要求写死 locale 字符串。
(check-equal? (bm:translator-id (bt:translator-for-target-language "中文"))
              'zh-racket)
(check-equal? (bm:translator-id (bt:translator-for-target-language "简体中文"))
              'zh-racket)
(check-equal? (bm:translator-id (bt:translator-for-target-language "zh"))
              'zh-racket)
;; 没有英文语言包：拉丁字母值只识别为 en 语言族，不匹配任何已注册语言包。
(check-false (bt:translator-for-target-language "English"))
(check-false (bt:translator-for-target-language "abc"))
(check-false (bt:translator-for-target-language "12345"))
(check-false (bt:translator-for-id 'no-such-translator))

(define (resize-step caps w)
  (define-values (w* _fx*) (step caps w (list 'resize 80 24)))
  w*)

(define (bstate-of w)
  (bm:sexpr->bilingual-state (world-plugin-state w 'bilingual)))

(define (source-pair w did)
  (bm:pair-for-source (bstate-of w) did))

(define (mirror-pair w did)
  (bm:pair-for-mirror (bstate-of w) did))

(define (view-attached? w vid)
  (define l (q-layout w))
  (and l (layout-pane-for-view l vid) #t))

(define (find-job-fx fx kind)
  (for/first ([e (in-list fx)]
              #:when (and (pair? e)
                          (eq? (car e) 'effect)
                          (eq? (cadr e) 'job/submit)
                          (eq? (list-ref e 3) kind)))
    e))

(define (find-timer-fx fx delay)
  (for/first ([e (in-list fx)]
              #:when (and (pair? e)
                          (eq? (car e) 'effect)
                          (eq? (cadr e) 'timer/schedule)
                          (equal? (list-ref e 3) delay)))
    e))

(define (run-job-with-step caps program w fx kind)
  (define je (find-job-fx fx kind))
  (check-true (and je #t))
  (define registry (program-service-registry program))
  (define events (run-effects (list je) registry))
  (check-equal? (length events) 1)
  (step caps w (car events)))

;;; ════════════════ 1. 纯翻译器 / lexicon ════════════════

(let ()
  (define tr bt:default-translator)
  (define line "(define (f x) (map add1 x))")
  (check-equal? ((bm:translator-translate-line tr) line)
                "(定义 (f x) (映射 加1 x))")
  (define-values (text spans) ((bm:translator-translate-line+faces tr) line))
  (check-equal? text "(定义 (f x) (映射 加1 x))")
  (check-true (and (member '(1 3 bilingual-keyword) spans) #t))
  (define comment-line
    "(open-output-file p #:exists (quote append)) ; comment define \"define\"")
  (define translated ((bm:translator-translate-line tr) comment-line))
  (check-true (string-contains? translated "打开-输出-文件"))
  (check-true (string-contains? translated "#:存在"))
  (check-true (string-contains? translated "; comment define \"define\""))
  (check-equal? ((bm:translator-inverse-line tr) translated) comment-line)
  (check-equal? ((bm:translator-translate-line tr) "(my-user-name x)")
                "(my-user-name x)"))

(let ()
  (define base bt:default-translator)
  (define-values (lex1 added1 conflicts1)
    (bl:lexicon-merge bl:empty-lexicon
                      '(("project-name" "项目名" bilingual-binding))
                      (bm:translator-forward base)
                      (bm:translator-inverse base)))
  (check-equal? (length added1) 1)
  (check-equal? conflicts1 '())
  (check-equal? (bl:lexicon-generation lex1) 1)
  (check-true (bl:lexicon-known? lex1 "project-name"))

  (define-values (lex2 added2 conflicts2)
    (bl:lexicon-merge lex1
                      '(("define" "自定义-定义"))
                      (bm:translator-forward base)
                      (bm:translator-inverse base)))
  (check-equal? added2 '())
  (check-equal? (length conflicts2) 1)
  (check-eq? (caar conflicts2) 'static-en-conflict)

  (define-values (lex3 added3 conflicts3)
    (bl:lexicon-merge lex1
                      '(("another-name" "定义"))
                      (bm:translator-forward base)
                      (bm:translator-inverse base)))
  (check-equal? added3 '())
  (check-equal? (length conflicts3) 1)
  (check-eq? (caar conflicts3) 'static-cn-conflict)

  (define tr1
    (bt:translator-with-overrides
     base
     (bl:lexicon-forward lex1)
     (for/hash ([(cn en) (in-hash (bl:lexicon-inverse lex1))])
       (values cn (cons en #f)))
     #:version '(overlay-test)))
  (check-equal? ((bm:translator-translate-line tr1) "(project-name x)")
                "(项目名 x)")
  (check-equal? ((bm:translator-inverse-line tr1) "(项目名 x)")
                "(project-name x)"))

;;; ════════════════ 2. 同步 pair：打开 / 反译 / detach / reattach / 关闭 ════════════════

(define sample
  (string-append "#lang racket\n"
                 "\n"
                 "(define (main xs)\n"
                 "  (map add1 xs))\n"
                 "  ;; comment define\n"))

(define-values (program w0)
  (bootstrap #:initial-text sample
             #:initial-name "test.rkt"
             #:initial-path "/tmp/bilingual-parity.rkt"
             #:plugins (list racket-color-plugin
                             workspace-plugin
                             (make-bilingual-plugin))
             #:screen (rect 0 0 80 24)))
(define caps (make-caps program))
(define w-base (resize-step caps w0))
(define source-did editor-doc-id)
(define source-vid editor-vid)

(define-values (w-open _fx-open)
  (step caps w-base (list 'key (key 'l 'alt))))
(define p-open (source-pair w-open source-did))
(check-true (and p-open #t))
(define mirror-did (bm:pair-mirror-doc-id p-open))
(define mirror-vid (bm:pair-mirror-view-id p-open))

(check-equal? (q-doc-role w-open mirror-did) 'derived)
(check-true (and (member mirror-did (q-derived-doc-ids w-open)) #t))
(check-false (member mirror-did (q-user-doc-ids w-open)))
(define mirror-text0 (q-doc-text w-open mirror-did))
(check-true (string-contains? mirror-text0 "定义"))
(check-true (string-contains? mirror-text0 "映射"))
(check-true (string-contains? mirror-text0 "(main xs)"))
(check-equal? (length (q-visible-editor-panes w-open)) 2)
;; 复制源 token / 注释 face。
(check-equal? (q-view-face-at w-open mirror-vid 2 1)
              (q-view-face-at w-open source-vid 2 1))
(check-equal? (q-view-face-at w-open mirror-vid 4 4)
              (q-view-face-at w-open source-vid 4 4))

;; viewport：mirror 作为 leader 时 source 行跟随。
(define-values (w-anchor0 _fx-anchor0)
  (world-set-view-anchor-point! w-open mirror-vid (point 3 0)))
(define w-anchor1 (resize-step caps w-anchor0))
(define src-view1 (q-view w-anchor1 source-vid))
(check-equal? (viewport-top-line (view-viewport src-view1)) 3)
(check-equal? (viewport-left-column (view-viewport src-view1)) 0)

;; source 作为 leader：行同步，列按光标行长度比例。
(define-values (w-focus-src _fx-fs attached-src?)
  (world-focus-view-if-attached! w-anchor1 source-vid))
(check-true attached-src?)
(define source-lines
  (string-split (q-doc-text w-focus-src source-did) "\n" #:trim? #f))
(define mirror-lines
  (string-split (q-doc-text w-focus-src mirror-did) "\n" #:trim? #f))
(define vp-line 3)
(define src-line (list-ref source-lines vp-line))
(define mir-line (list-ref mirror-lines vp-line))
(define src-col (quotient (string-length src-line) 2))
(define expected-col
  (round (* (/ src-col (string-length src-line))
            (string-length mir-line))))
(define-values (w-cursor _fx-cursor)
  (world-set-view-cursor! w-focus-src source-vid vp-line #:column src-col))
(define anchor-line 2)
(define-values (w-anchor2 _fx-anchor2)
  (world-set-view-anchor-point! w-cursor source-vid (point anchor-line src-col)))
(define w-vp-sync (resize-step caps w-anchor2))
(check-equal? (viewport-top-line (view-viewport (q-view w-vp-sync mirror-vid))) anchor-line)
(check-equal? (viewport-left-column (view-viewport (q-view w-vp-sync mirror-vid)))
              expected-col)

;; 源编辑：mirror 对应行刷新，其它行不变。
(define-values (w-edit _fx-edit)
  (surface-replace-lines! caps w-vp-sync source-vid 3 4
                          (list "(define (add a b)")))
(define mirror-text3 (q-doc-text w-edit mirror-did))
(check-true (string-contains? mirror-text3 "(定义 (add a b)"))
(check-true (string-contains? mirror-text3 "(main xs)"))

;; mirror 编辑：反译回源，再投影回 mirror。
(define mirror-line3
  (list-ref (string-split (q-doc-text w-edit mirror-did) "\n" #:trim? #f) 3))
(define-values (w-mp _fx-mp)
  (surface-set-point! caps w-edit mirror-vid 3 (string-length mirror-line3)))
(define-values (w-min _fx-min)
  (surface-insert! caps w-mp mirror-vid " ;mirror"))
(define-values (w-inverse _fx-inverse)
  (resolve-action-effects caps w-min _fx-min))
(define source-text6 (q-doc-text w-inverse source-did))
(check-true (string-contains? source-text6 "(define (add a b) ;mirror"))
(check-true (string-contains? (q-doc-text w-inverse mirror-did) ";mirror"))
;; 再 sync 一帧不回环。
(define w-stable (resize-step caps w-inverse))
(check-equal? (q-doc-text w-stable source-did) source-text6)

;; C-w d 只 detach mirror panel；doc / pair 保留。
(define-values (w-focus-m _fx-fm attached-m?)
  (world-focus-view-if-attached! w-stable mirror-vid))
(check-true attached-m?)
(define-values (w-detached _fx-detached)
  (world-close! caps w-focus-m))
(check-false (view-attached? w-detached mirror-vid))
(check-equal? (q-doc-role w-detached mirror-did) 'derived)
(check-true (and (source-pair w-detached source-did) #t))
(define mirror-text7 (q-doc-text w-detached mirror-did))

;; 回到 source 按 M-l：重新 attach mirror。
(define-values (w-src2 _fx-src2 ok-src2?)
  (world-focus-view-if-attached! w-detached source-vid))
(check-true ok-src2?)
(define-values (w-reattach _fx-reattach)
  (step caps w-src2 (list 'key (key 'l 'alt))))
(check-true (view-attached? w-reattach mirror-vid))
(define l-reattach (q-layout w-reattach))
(define spid (layout-pane-for-view l-reattach source-vid))
(define mpid (layout-pane-for-view l-reattach mirror-vid))
(check-not-equal? spid mpid)
(check-equal? (q-doc-text w-reattach mirror-did) mirror-text7)

;; M-l 从 mirror 关闭 pair：清理 mirror doc/pane，焦点回 source。
(define-values (w-focus-m2 _fx-fm2 ok-m2?)
  (world-focus-view-if-attached! w-reattach mirror-vid))
(check-true ok-m2?)
(define-values (w-closed _fx-closed)
  (step caps w-focus-m2 (list 'key (key 'l 'alt))))
(check-false (and (source-pair w-closed source-did) #t))
(check-false (q-doc w-closed mirror-did))
(check-equal? (length (q-visible-editor-panes w-closed)) 1)
(check-equal? (q-focus-view-id w-closed) source-vid)
(check-true (string-contains? (q-flash w-closed) "closed"))

;; 同一个 source 再按 M-l：重新创建 pair / mirror。
(define-values (w-reopen _fx-reopen)
  (step caps w-closed (list 'key (key 'l 'alt))))
(define p-reopen (source-pair w-reopen source-did))
(check-true (and p-reopen #t))
(check-not-equal? (bm:pair-mirror-doc-id p-reopen) mirror-did)
(check-true (string-contains?
             (q-doc-text w-reopen (bm:pair-mirror-doc-id p-reopen))
             "定义"))

;; 关闭源 resource：mirror / pair 清理（下一次 sync prune）。
(define src-res (q-resource-for-doc w-reopen source-did))
(define-values (w-src-closed _fx-src-closed)
  (close-resource! caps w-reopen (resource-id src-res)))
(check-false (q-doc w-src-closed (bm:pair-mirror-doc-id p-reopen)))
(define w-pruned (resize-step caps w-src-closed))
(check-false (q-doc w-pruned mirror-did))
(check-false (q-doc w-pruned (bm:pair-mirror-doc-id p-reopen)))
(check-false (and (source-pair w-pruned source-did) #t))
(check-equal? (length (q-visible-editor-panes w-pruned)) 1)

;; M-l 只对 Racket buffer 生效。
(let ()
  (define-values (p w0)
    (bootstrap #:initial-text "plain text\n"
               #:initial-name "note.txt"
               #:initial-path "/tmp/bilingual-note.txt"
               #:plugins (list (make-bilingual-plugin))
               #:screen (rect 0 0 80 24)))
  (define c (make-caps p))
  (define w1 (resize-step c w0))
  (define-values (w2 _fx2) (step c w1 (list 'key (key 'l 'alt))))
  (check-false (and (source-pair w2 editor-doc-id) #t))
  (check-true (string-contains? (q-flash w2) "Racket")))

;;; ════════════════ 3. 异步翻译：debounce / edit job / C-x t ════════════════

(let ()
  (define-values (p w0)
    (bootstrap #:initial-text
               (string-append "#lang racket\n\n(define (main xs)\n  (map add1 xs))\n")
               #:initial-name "async.rkt"
               #:initial-path "/tmp/bilingual-async.rkt"
               #:plugins (list workspace-plugin (make-bilingual-plugin))
               #:async? #t
               #:screen (rect 0 0 80 24)))
  (define c (make-caps p))
  (define w1 (resize-step c w0))
  (define-values (w2 _fx-open) (step c w1 (list 'key (key 'l 'alt))))
  ;; 首次投影提交 full job。
  ;; 直接走 step 的 effects 已包含在 w2? step 返回只有 world；需要重新捕获 effects。
  ;; 用再次打开？这里开 pair 的 job effect 在 step 返回值中丢失，改为单独读 pending job。
  (define open-job
    (for/first ([j (in-list (session-pending-jobs (world-session w2)))]
                #:when (eq? (job-kind j) 'bilingual-translate))
      j))
  (check-true (and open-job #t))
  (define ev1 (list 'job-result (job-id open-job) 'bilingual-translate
                    (run-service (program-service-registry p) open-job w2)
                    (job-tag open-job)))
  (define-values (w3 _fx3) (step c w2 ev1))
  (define pa (source-pair w3 editor-doc-id))
  (define mdid (bm:pair-mirror-doc-id pa))
  (check-true (string-contains? (q-doc-text w3 mdid) "定义"))

  ;; 光标移动不是编辑：不重新提交翻译 job / timer，也不改动 mirror 内容。
  (define-values (w3-focus-src _fx-focus-src ok-focus-src?)
    (world-focus-view-if-attached! w3 editor-vid))
  (check-true ok-focus-src?)
  (define-values (w3-moved fx-moved)
    (step c w3-focus-src (list 'key (key 'down))))
  (check-equal? (q-doc-text w3-moved mdid)
                (q-doc-text w3 mdid))
  (check-false
   (for/or ([e (in-list fx-moved)]
            #:when (and (pair? e) (eq? (car e) 'effect)))
     (memq (cadr e) '(job/submit timer/schedule))))

  ;; 源编辑：changes hook 只 schedule 80ms timer；mirror 尚未更新。
  (define-values (w4 fx4)
    (surface-replace-lines! c w3 editor-vid 3 4 (list "(define (add a b)")))
  (check-true (string-contains? (q-doc-text w4 mdid) "(main xs)"))
  (define te (find-timer-fx fx4 80))
  (check-true (and te #t))
  (define tid (list-ref te 2))
  (define-values (w5 fx5) (step c w4 (list 'timer tid)))
  (define edit-job (find-job-fx fx5 'bilingual-translate-edit))
  (check-true (and edit-job #t))
  (define-values (w6 _fxe)
    (run-job-with-step c p w5 fx5 'bilingual-translate-edit))
  (check-true (string-contains? (q-doc-text w6 mdid) "(定义 (add a b)"))

  ;; C-x t 手动 full 翻译（async 提交 full job）。
  (define-values (w7 _fx-focus ok-focus?)
    (world-focus-view-if-attached! w6 editor-vid))
  (check-true ok-focus?)
  (define-values (w8 _fx8) (step c w7 (list 'key (key 'x 'ctrl))))
  (define-values (w9 fx9) (step c w8 (list 'key (key 't))))
  (check-true (string-contains? (q-flash w9) "full translation"))
  (define full-job (find-job-fx fx9 'bilingual-translate))
  (check-true (and full-job #t))
  (define-values (w10 _fx10)
    (run-job-with-step c p w9 fx9 'bilingual-translate))
  (check-true (string-contains? (q-doc-text w10 mdid) "(定义 (add a b)")))

;;; ════════════════ 4. 动态词翻译：sync 与 async 增量 ════════════════

(define word-text
  (string-append "#lang racket\n"
                 "\n"
                 "(define (main project-name)\n"
                 "  project-name)\n"))

(define (word-translator payload)
  (define words (list-ref payload 2))
  (if (member "project-name" words)
      (list (list "project-name" "项目名" 'bilingual-binding))
      '()))

(let ()
  (define-values (p w0)
    (bootstrap #:initial-text word-text
               #:initial-name "words.rkt"
               #:initial-path "/tmp/bilingual-words.rkt"
               #:plugins (list workspace-plugin
                               (make-bilingual-plugin
                                #:word-translator word-translator))
               #:screen (rect 0 0 80 24)))
  (define c (make-caps p))
  (define w1 (resize-step c w0))
  (define-values (w2 _fx-open) (step c w1 (list 'key (key 'l 'alt))))
  (define p2 (source-pair w2 editor-doc-id))
  (define mdid (bm:pair-mirror-doc-id p2))
  (check-true (string-contains? (q-doc-text w2 mdid) "project-name"))
  (define-values (w3 _fx-focus ok-focus?)
    (world-focus-view-if-attached! w2 editor-vid))
  (check-true ok-focus?)
  (define ps3 (world-plugin-state w3 'bilingual))
  (define-values (w4 ps4 fx4)
    (bilingual-request-word-translations! c w3 ps3))
  (define lex4 (bm:state-lexicon (bm:sexpr->bilingual-state ps4)))
  (check-not-false (bl:lexicon-job-id lex4))
  (check-true (bl:lexicon-pending? lex4 "project-name"))
  (define word-job (find-job-fx fx4 'bilingual-word-translate))
  (check-true (and word-job #t))
  (define-values (w5 _fx5)
    (run-job-with-step c p w4 (list word-job) 'bilingual-word-translate))
  (define st5 (bstate-of w5))
  (define lex5 (bm:state-lexicon st5))
  (check-true (bl:lexicon-known? lex5 "project-name"))
  (check-false (bl:lexicon-job-id lex5))
  (check-equal? (bl:lexicon-generation lex5) 1)
  (check-true (string-contains? (q-doc-text w5 mdid) "项目名"))
  (check-false (string-contains? (q-doc-text w5 mdid) "(project-name")))

(let ()
  (define-values (p w0)
    (bootstrap #:initial-text word-text
               #:initial-name "words-async.rkt"
               #:initial-path "/tmp/bilingual-words-async.rkt"
               #:plugins (list workspace-plugin
                               (make-bilingual-plugin
                                #:word-translator word-translator))
               #:async? #t
               #:screen (rect 0 0 80 24)))
  (define c (make-caps p))
  (define w1 (resize-step c w0))
  (define-values (w2 _fx-open) (step c w1 (list 'key (key 'l 'alt))))
  (define open-job
    (for/first ([j (in-list (session-pending-jobs (world-session w2)))]
                #:when (eq? (job-kind j) 'bilingual-translate))
      j))
  (check-true (and open-job #t))
  (define-values (w3 _fx3)
    (run-job-with-step c p w2 (list (list 'effect 'job/submit
                                          (job-id open-job)
                                          'bilingual-translate
                                          (job-payload open-job)
                                          (job-tag open-job)
                                          w2))
                       'bilingual-translate))
  (define p3 (source-pair w3 editor-doc-id))
  (define mdid (bm:pair-mirror-doc-id p3))
  (check-true (string-contains? (q-doc-text w3 mdid) "project-name"))
  (define-values (w4 _fx-focus ok-focus?)
    (world-focus-view-if-attached! w3 editor-vid))
  (check-true ok-focus?)
  (define-values (w5 ps5 fx5)
    (bilingual-request-word-translations! c w4 (world-plugin-state w4 'bilingual)))
  (check-true (and (find-job-fx fx5 'bilingual-word-translate) #t))
  (define-values (w6 fx6)
    (run-job-with-step c p w5 fx5 'bilingual-word-translate))
  ;; 词典更新后 async 只提交 retranslate-lines job。
  (check-true (and (find-job-fx fx6 'bilingual-retranslate-lines) #t))
  (define-values (w7 _fx7)
    (run-job-with-step c p w6 fx6 'bilingual-retranslate-lines))
  (check-true (string-contains? (q-doc-text w7 mdid) "项目名"))
  (check-false (string-contains? (q-doc-text w7 mdid) "project-name")))

;;; ════════════════ 5. 翻译文档补全 / 文档复用源文档（doc-binding 扩展绑定） ════════════════

(let ()
  (define src-text
    (string-append "#lang racket\n"
                   "\n"
                   "(define (main xs)\n"
                   "  (map add1 xs))\n"))
  (define-values (p w0)
    (bootstrap #:initial-text src-text
               #:initial-name "bilingual-comp.rkt"
               #:initial-path "/tmp/bilingual-comp.rkt"
               #:plugins (list workspace-plugin
                               (make-bilingual-plugin)
                               (make-docs-plugin #:pane-id 'docs)
                               (make-completion-plugin))
               #:screen (rect 0 0 100 30)))
  (define c (make-caps p))
  (define w1 (resize-step c w0))
  (define-values (w2 _fx-open) (step c w1 (list 'key (key 'l 'alt))))
  (define p-open (source-pair w2 editor-doc-id))
  (define mdid (bm:pair-mirror-doc-id p-open))
  (define mvid (bm:pair-mirror-view-id p-open))
  (define-values (wf _fx-focus ok-focus?)
    (world-focus-view-if-attached! w2 mvid))
  (check-true ok-focus?)

  ;; 在 mirror 的空行输入半个翻译词 "映"，触发翻译补全。
  (define-values (wp _fx-p) (surface-set-point! c wf mvid 1 0))
  (define-values (wi fx-insert) (surface-insert! c wp mvid "映"))
  (define-values (wa _fx-action) (resolve-action-effects c wi fx-insert))
  (define w-base (resize-step c wa))
  (define-values (w-comp fx-comp) (step c w-base (list 'key (key 'o 'ctrl))))

  ;; 与当前前缀完全匹配的候选 "映" 排第一并默认选中，docs 跟随当前前缀；
  ;; 候选池同时包含源词 "map" 的完整翻译形式 "映射"。
  (check-equal? (completion-state-candidates
                 (world-plugin-state w-comp 'completion))
                '("映" "映射"))
  (check-equal? (docs-state-name
                 (docs-sexpr->state (world-plugin-state w-comp 'docs)))
                "映")
  (define comp-job (find-job-fx fx-comp 'completion))
  (define docs-job (find-job-fx fx-comp 'docs))
  (check-true (and comp-job #t))
  (check-true (and docs-job #t))
  (check-equal? (list-ref docs-job 5) (list 'docs "映"))
  (define docs-payload (list-ref docs-job 4))
  (check-equal? (list-ref docs-payload 0) "映")
  (check-equal? (list-ref docs-payload 2) editor-doc-id)
  (check-equal? (list-ref docs-payload 4) 'racket)

  ;; completion 完整 job 返回源语言候选池；主线程翻译 + 按 mirror prefix 过滤。
  (define-values (w-j _fx-j)
    (step c w-comp
          (list 'job-result (list-ref comp-job 2) 'completion
                (list "map" "main" "define" "printf")
                (list 'completion (q-doc-content-version w-comp mdid)))))
  (define cs-j (world-plugin-state w-j 'completion))
  (check-equal? (completion-state-candidates cs-j) '("映射"))
  (check-true (completion-state-open? cs-j))

  ;; Enter 接受：在 mirror 插入 "射" -> "映射"，再反译回源文档 "map"。
  (define-values (w-acc fx-acc) (step c w-j (list 'key (key 'enter))))
  (check-equal? (list-ref (bm:split-lines (q-doc-text w-acc mdid)) 1) "映射")
  (define-values (w-src _fx-src) (resolve-action-effects c w-acc fx-acc))
  (define w-final (resize-step c w-src))
  (check-equal? (list-ref (bm:split-lines (q-doc-text w-final editor-doc-id)) 1) "map")
  (check-equal? (list-ref (bm:split-lines (q-doc-text w-final mdid)) 1) "映射")

  ;; M-d/C-d w 在 mirror 里取词时同样 翻译词 -> 原词 -> 源文档。
  (define-values (w-pt _fx-pt) (surface-set-point! c w-final mvid 1 1))
  (define-values (w-cd _fx-cd) (step c w-pt (list 'key (key 'd 'ctrl))))
  (define-values (w-doc fx-doc) (step c w-cd (list 'key (key 'w))))
  (check-equal? (docs-state-name
                 (docs-sexpr->state (world-plugin-state w-doc 'docs)))
                "map")
  (define doc-job2 (find-job-fx fx-doc 'docs))
  (check-true (and doc-job2 #t))
  (check-equal? (list-ref doc-job2 5) (list 'docs "map")))

;; mirror 里的翻译词查 docs：直接复用源文档文本做本地定义预览。
(let ()
  (define src-text
    (string-append "#lang racket\n"
                   "(define (open-output-file p)\n"
                   "  p)\n"))
  (define-values (p w0)
    (bootstrap #:initial-text src-text
               #:initial-name "bilingual-local.rkt"
               #:initial-path "/tmp/bilingual-local.rkt"
               #:plugins (list workspace-plugin
                               (make-bilingual-plugin)
                               (make-docs-plugin #:pane-id 'docs))
               #:screen (rect 0 0 100 30)))
  (define c (make-caps p))
  (define w1 (resize-step c w0))
  (define-values (w2 _fx2) (step c w1 (list 'key (key 'l 'alt))))
  (define-values (w3 fx3)
    (resolve-action-effects c w2
                            (list (list 'action 'docs/show "打开-输出-文件"))))
  (define ps (docs-sexpr->state (world-plugin-state w3 'docs)))
  (check-equal? (docs-state-name ps) "open-output-file")
  (define lines (docs-state-lines ps))
  (check-true (and (member "── Local definition ──" lines) #t))
  (check-true (and (member "(define (open-output-file p)" lines) #t)))

(displayln "edit-tui-test/bilingual-parity.rkt: ok")
