#lang racket

;;; edit-tui/plugins/bilingual.rkt —— 源 user doc ↔ derived mirror（双语）
;;;
;;; 模型：
;;;   source user doc       权威文本
;;;   mirror derived doc    纯内存投影（policy=intent，可编辑反译）
;;;
;;; 源变化 -> derived 投影（不产生 changes）；同步模式直接行增量，异步模式
;;; debounce timer + translate / translate-edit job。
;;; 镜像变化 -> observe hook 发 bilingual/replace-source action -> 写回源 doc。
;;; 插件状态全部为 S-expr（pair / lexicon codec），不持有函数或可变缓存。

(require (except-in racket/list range)
         racket/string
         "../api/value.rkt"
         "../api/plugin.rkt"
         "../api/query.rkt"
         "../api/layout.rkt"
         "../api/runtime.rkt"
         "../api/edit.rkt"
         "../api/doc.rkt"
         "../api/session.rkt"
         "bilingual-words.rkt"
         "../config/bilingual/theme.rkt"
         (prefix-in i18n: "../rebuild/messages/plugin.rkt")
         (only-in "../rebuild/messages/core.rkt" make-i18n-for-locale i18n-tr)
         (rename-in "../api/lang/bilingual.rkt"
                    [pair? bilingual-pair?])
         (only-in "../api/lang/bilingual.rkt"
                  lexicon? lexicon-forward lexicon-inverse lexicon-pending
                  lexicon-generation lexicon-job-id lexicon-known? lexicon-pending?
                  lexicon-set-job-id lexicon-add-pending lexicon-clear-all-pending
                  lexicon-merge empty-lexicon)
         (only-in "../api/lang/bilingual.rkt"
                  default-translator default-translator-id
                  translator-for-id translator-for-target-language
                  translator-with-overrides))

(provide make-bilingual-plugin
         bilingual-plugin
         bilingual-request-word-translations!)

;;; ════════════════ state codec / translator ════════════════

(define (decode-ps ps) (sexpr->bilingual-state ps))
(define (encode-ps st)
  (bilingual-state->sexpr (or st (make-bilingual-state))))

(define (lexicon->translator base lex)
  (define dynamic-inverse
    (for/hash ([(cn en) (in-hash (lexicon-inverse lex))])
      (values cn (cons en #f))))
  (translator-with-overrides
   base
   (lexicon-forward lex)
   dynamic-inverse
   #:version (list (translator-version base)
                   (lexicon-generation lex))))

(define (pair-translator st p)
  (define base (translator-for-id (pair-translator-id p)))
  (and base (lexicon->translator base (state-lexicon st))))

;; 只比较 translator 的版本键，不构造完整 translator。
;; translator-with-overrides 会重新派生片段字典；sync 每帧都跑，光标移动路径上
;; 不能为了版本比较重算整个映射表。
(define (pair-translator-version-key st p)
  (define base (translator-for-id (pair-translator-id p)))
  (and base
       (list (translator-version base)
             (lexicon-generation (state-lexicon st)))))

(define (lookup-translated table word)
  (and (string? word)
       (let ([hit (hash-ref table word #f)])
         (and hit (car hit)))))

;; mirror derived doc 的独立扩展绑定：completion/docs 通过它把 mirror 词映射回
;; 源词，并用源文档做分析与文档查询。
(define (bilingual-doc-binding world ps did)
  (define st (decode-ps ps))
  (and (bilingual-state? st)
       (let ([p (pair-for-mirror st did)])
         (and p
              (let ([tr (pair-translator st p)])
                (and tr
                     (let ([src-did (pair-source-doc-id p)])
                       (doc-binding
                        src-did
                        (or (q-doc-mode world src-did) 'racket)
                        (lambda (word)
                          (or (lookup-translated (translator-inverse tr) word)
                              word))
                        (lambda (word)
                          (or (lookup-translated (translator-forward tr) word)
                              word))))))))))

;;; ════════════════ 行 / face 辅助 ════════════════

(define (slice xs start end)
  (take (drop xs start) (- end start)))

(define (spans->face-row text spans)
  (define n (string-length text))
  (define v (make-vector n #f))
  (for ([span (in-list spans)])
    (define a (max 0 (car span)))
    (define b (min n (cadr span)))
    (define f (caddr span))
    (for ([i (in-range a b)]) (vector-set! v i f)))
  (vector->list v))

(define (rows->vectors rows)
  (and rows
       (for/list ([r (in-list rows)])
         (cond [(vector? r) r]
               [(list? r) (list->vector r)]
               [else #f]))))

(define (translate-line+face tr line [source-faces #f])
  (define sf (cond [(not source-faces) #f]
                   [(vector? source-faces) source-faces]
                   [else (list->vector source-faces)]))
  (define-values (text spans)
    ((translator-translate-line+faces tr) line sf))
  (cons text (spans->face-row text spans)))

(define (translate-lines+faces tr lines face-lines)
  (for/list ([line (in-list lines)]
             [faces (in-list (or face-lines
                                 (make-list (length lines) #f)))])
    (translate-line+face tr line faces)))

(define (source-face-lines world did lines)
  (define doc (q-doc world did))
  (and doc
       (for/list ([line (in-list lines)] [ln (in-naturals)])
         (for/list ([col (in-range (string-length line))])
           (face-at doc ln col)))))

(define (write-mirror! world p lines faces)
  (define mvid (pair-mirror-view-id p))
  (define mdid (pair-mirror-doc-id p))
  (define base (q-doc-content-version world mdid))
  (world-set-derived-view-projection! world mvid lines faces
                                      #:base-version base))

;;; ════════════════ 生命周期 / 清理 ════════════════

(define (view-attached? world vid)
  (and (q-view-location world vid) #t))

(define (attached-source-view-id world did)
  (for/first ([vid (in-list (q-view-ids-for-doc world did))]
              #:when (view-attached? world vid))
    vid))

(define (source-view-id world did)
  (define fvid (q-focus-view-id world))
  (cond
    [(and fvid (equal? (q-view-doc-id world fvid) did)) fvid]
    [(attached-source-view-id world did)]
    [else (for/first ([vid (in-list (q-view-ids-for-doc world did))]) vid)]))

(define (focus-source-if-possible world did)
  (define svid (attached-source-view-id world did))
  (cond
    [(not svid) world]
    [else
     (define-values (w* _fx _ok?) (world-focus-view-if-attached! world svid))
     w*]))

;; 移除 pair 的 derived mirror doc / view / 空 pane；可让焦点回到 source。
(define (remove-derived-pair! caps world p focus-source?)
  (define src-did (pair-source-doc-id p))
  (define mdid (pair-mirror-doc-id p))
  (define vids (q-view-ids-for-doc world mdid))
  (define locations
    (for/list ([vid (in-list vids)]
               #:do [(define loc (q-view-location world vid))]
               #:when loc)
      loc))
  (define w1 (for/fold ([w world]) ([vid (in-list vids)])
               (world-detach-view! w vid)))
  (define w2 (for/fold ([w w1]) ([vid (in-list vids)])
               (world-remove-view! w vid)))
  (define w3 (world-remove-doc! w2 mdid))
  (define w4 (world-cleanup-empty-panes! w3 locations))
  (if focus-source? (focus-source-if-possible w4 src-did) w4))

(define (close-pair! caps world st p #:focus-source? [focus-source? #t])
  (define w1 (remove-derived-pair! caps world p focus-source?))
  (define st* (state-remove-pair st (pair-source-doc-id p)))
  (values w1 st*))

(define (attach-mirror-view! world source-vid mirror-vid)
  (define-values (w1 ok1?) (world-attach-view-in-new-split! world source-vid mirror-vid 'right))
  (cond
    [ok1? (values w1 #t)]
    [else (world-attach-view-as-tab! w1 source-vid mirror-vid)]))

(define (open-pair! caps world st vid did doc resource translator)
  (define source-vid (or (if (and vid (view-attached? world vid)) vid #f)
                         (attached-source-view-id world did)
                         vid))
  (cond
    [(not source-vid)
     (values world st (i18n:tr caps 'bilingual.flash.source-no-view) #f)]
    [else
     (define source-text (doc-text doc))
     (define name (i18n:tr caps 'bilingual.mirror-name (resource-name resource)))
     (define-values (w0 mdid mvid)
       (world-create-derived-doc! world 'bilingual did 'intent name source-text))
     (define-values (w1 attached?) (attach-mirror-view! w0 source-vid mvid))
     (cond
       [(not attached?)
        (define p-temp (pair did mdid mvid (translator-id translator) #f
                                  #f #f #f #f #f '() '() '() #f #f #f))
        (define w2 (remove-derived-pair! caps w1 p-temp #f))
        (values w2 st (i18n:tr caps 'bilingual.flash.cannot-attach-mirror) #f)]
       [else
        (define tr (lexicon->translator translator (state-lexicon st)))
        (define p
          (pair did mdid mvid
                     (translator-id tr) (translator-version tr)
                     #f #f #f #f #f '() '() '() #f #f #f))
        (values w1 (state-set-pair st p)
                (i18n:tr caps 'bilingual.flash.opened (resource-name resource))
                #t)])]))

;;; ════════════════ 源 -> 镜像投影 ════════════════

(define (full-project-pair-sync world st p)
  (define src-did (pair-source-doc-id p))
  (define mdid (pair-mirror-doc-id p))
  (define source-text (q-doc-text world src-did))
  (define tr (pair-translator st p))
  (cond
    [(or (not source-text) (not tr)) (values world st)]
    [else
     (define source-lines (split-lines source-text))
     (define source-faces (source-face-lines world src-did source-lines))
     (define translated (translate-lines+faces tr source-lines source-faces))
     (define mirror-lines (map car translated))
     (define mirror-faces (map cdr translated))
     (define-values (w1 accepted?)
       (write-mirror! world p mirror-lines mirror-faces))
     (define p*
       (struct-copy pair p
                    [translator-version (translator-version tr)]
                    [force-full? #f]
                    [source-version (q-doc-content-version w1 src-did)]
                    [mirror-version (and accepted? (q-doc-content-version w1 mdid))]
                    [pending-version #f]
                    [pending-job-id #f]
                    [timer-id #f]
                    [source-lines source-lines]
                    [mirror-lines mirror-lines]
                    [mirror-faces mirror-faces]))
     (values w1 (state-set-pair st p*))]))

(define (repair-mirror! world st p)
  (define mdid (pair-mirror-doc-id p))
  (define-values (w1 accepted?)
    (write-mirror! world p (pair-mirror-lines p) (pair-mirror-faces p)))
  (define p*
    (struct-copy pair p
                 [mirror-version (and accepted? (q-doc-content-version w1 mdid))]))
  (values w1 (state-set-pair st p*)))

(define (project-pair-sync world st p)
  (define src-did (pair-source-doc-id p))
  (define mdid (pair-mirror-doc-id p))
  (define source-version (q-doc-content-version world src-did))
  (define mirror-version (q-doc-content-version world mdid))
  (define tr-version (pair-translator-version-key st p))
  (cond
    [(or (not source-version) (not mirror-version)) (values world st)]
    [(or (pair-force-full? p)
         (and tr-version
              (not (equal? tr-version
                           (pair-translator-version p)))))
     (full-project-pair-sync world st p)]
    [(and (equal? source-version (pair-source-version p))
          (equal? mirror-version (pair-mirror-version p)))
     (values world st)]
    [(and (equal? source-version (pair-source-version p))
          (not (equal? mirror-version (pair-mirror-version p))))
     (repair-mirror! world st p)]
    [else (full-project-pair-sync world st p)]))

(define (project-source-changes-sync world st did)
  (define p (pair-for-source st did))
  (cond
    [(not p) (values world st)]
    [else
     (define tr (pair-translator st p))
     (cond
       [(not tr) (values world st)]
       [else
        (define new-source-lines (split-lines (q-doc-text world did)))
        (define old-source-lines (pair-source-lines p))
        (define old-mirror-lines (pair-mirror-lines p))
        (define old-mirror-faces (pair-mirror-faces p))
        (define-values (os0 oe0 ns0 ne0)
          (line-diff old-source-lines new-source-lines))
        (define same-shape?
          (and (= (length old-mirror-lines) (length old-source-lines))
               (= (length old-mirror-faces) (length old-mirror-lines))))
        (define-values (os oe ns ne)
          (if same-shape?
              (values os0 oe0 ns0 ne0)
              (values 0 0 0 (length new-source-lines))))
        (define base-faces (if same-shape? old-mirror-faces '()))
        (define changed-lines (slice new-source-lines ns ne))
        (define changed-faces (source-face-lines world did changed-lines))
        (define translated (translate-lines+faces tr changed-lines changed-faces))
        (define translated-lines (map car translated))
        (define translated-faces (map cdr translated))
        (define new-mirror-lines
          (append (take old-mirror-lines os)
                  translated-lines
                  (drop old-mirror-lines oe)))
        (define new-mirror-faces
          (append (take base-faces os)
                  translated-faces
                  (drop base-faces oe)))
        (define mdid (pair-mirror-doc-id p))
        (define-values (w1 accepted?)
          (write-mirror! world p new-mirror-lines new-mirror-faces))
        (define p*
          (struct-copy pair p
                       [translator-version (translator-version tr)]
                       [source-version (q-doc-content-version w1 did)]
                       [mirror-version (and accepted? (q-doc-content-version w1 mdid))]
                       [pending-version #f]
                       [pending-job-id #f]
                       [timer-id #f]
                       [source-lines new-source-lines]
                       [mirror-lines new-mirror-lines]
                       [mirror-faces new-mirror-faces]))
        (values w1 (state-set-pair st p*))])]))

;;; ════════════════ 异步翻译 job ════════════════

(define (clear-pending st p)
  (state-set-pair
   st
   (struct-copy pair p [pending-version #f] [pending-job-id #f])))

(define (submit-projection-job! caps world st p #:force-full? [force-full? #f])
  (define src-did (pair-source-doc-id p))
  (define version (q-doc-content-version world src-did))
  (define text (q-doc-text world src-did))
  (define tr (pair-translator st p))
  (cond
    [(or (not version) (not text) (not tr))
     (define p* (struct-copy pair p
                             [timer-id #f] [pending-version #f]
                             [pending-job-id #f]))
     (values world (state-set-pair st p*) '())]
    [(and (not force-full?) (equal? version (pair-source-version p)))
     (define p* (struct-copy pair p
                             [timer-id #f] [pending-version #f]
                             [pending-job-id #f]))
     (values world (state-set-pair st p*) '())]
    [else
     (define tr-id (translator-id tr))
     (define tr-version (translator-version tr))
     (define edit?
       (and (not force-full?)
            (not (null? (pair-source-lines p)))
            (= (length (pair-source-lines p)) (length (pair-mirror-lines p)))
            (= (length (pair-mirror-faces p)) (length (pair-mirror-lines p)))))
     (define kind
       (if edit? 'bilingual-translate-edit 'bilingual-translate))
     (define payload (list src-did version tr-id tr-version))
     (define tag (list src-did version tr-id tr-version))
     (define snap (plugin-state-set world 'bilingual (encode-ps st)))
     (define-values (w1 fx1 job)
       (submit-job! caps world kind payload tag snap))
     (define p*
       (struct-copy pair p
                    [translator-version tr-version]
                    [force-full? #f]
                    [timer-id #f]
                    [pending-version version]
                    [pending-job-id (job-id job)]))
     (values w1 (state-set-pair st p*) fx1)]))

(define (ensure-pair-async! caps world st p)
  (define src-did (pair-source-doc-id p))
  (define mdid (pair-mirror-doc-id p))
  (define source-version (q-doc-content-version world src-did))
  (define mirror-version (q-doc-content-version world mdid))
  (define current-tr-version (pair-translator-version-key st p))
  (cond
    [(or (not source-version) (not mirror-version))
     (values world st '())]
    [(or (pair-force-full? p)
         (and current-tr-version
              (not (equal? current-tr-version (pair-translator-version p)))))
     (cond
       [(or (pair-timer-id p) (pair-pending-job-id p))
        (values world st '())]
       [else (submit-projection-job! caps world st p #:force-full? #t)])]
    [(not (equal? source-version (pair-source-version p)))
     (cond
       [(or (pair-timer-id p) (pair-pending-job-id p))
        (values world st '())]
       [else (submit-projection-job! caps world st p)])]
    [(equal? mirror-version (pair-mirror-version p))
     (values world st '())]
    [else
     (define-values (w1 st1) (repair-mirror! world st p))
     (values w1 st1 '())]))

(define (handle-timer caps world ps ev)
  (define tid (list-ref ev 1))
  (define st (decode-ps ps))
  (cond
    [(not st) (values world ps '())]
    [else
     (define p
       (for/first ([p (in-list (state-pairs st))]
                   #:when (equal? (pair-timer-id p) tid))
         p))
     (cond
       [(not p) (values world ps '())]
       [else
        (define p1 (struct-copy pair p [timer-id #f]))
        (define st1 (state-set-pair st p1))
        (define-values (w1 st2 fx1)
          (submit-projection-job! caps world st1 p1
                                  #:force-full? (pair-force-full? p1)))
        (values w1 (encode-ps st2) fx1)])]))

;;; ════════════════ viewport 同步 ════════════════

(define (view-anchor world vid)
  (define v (q-view world vid))
  (and v
       (let ([vp (view-viewport v)])
         (cons (viewport-top-line vp) (viewport-left-column vp)))))

(define (view-cursor world vid)
  (define line (q-view-point-line world vid))
  (define col (q-view-point-column world vid))
  (and line col (cons line col)))

(define (view-line-at world vid line)
  (define did (q-view-doc-id world vid))
  (and did (q-doc-line world did line)))

(define (view-line-count world vid)
  (define did (q-view-doc-id world vid))
  (and did (length (or (q-doc-lines world did) '()))))

;; 只在 leader viewport 的锚点真的变化时才会走到这里；不要再 string-split 整篇文档，
;; 直接按行号读 track（O(1) 行访问），避免长按移动光标时每帧重建两份行表。
(define (sync-viewport! world leader-vid follower-vid)
  (define la (view-anchor world leader-vid))
  (define lc (view-cursor world leader-vid))
  (define leader-count (view-line-count world leader-vid))
  (define follower-count (view-line-count world follower-vid))
  (cond
    [(or (not la) (not leader-count) (not follower-count)) world]
    [else
     (define line (min (car la) (sub1 (max 1 follower-count))))
     (define ratio-line
       (min (if lc (car lc) (car la))
            (sub1 (max 1 leader-count))
            (sub1 (max 1 follower-count))))
     (define leader-line-text (view-line-at world leader-vid ratio-line))
     (define target-line-text (view-line-at world follower-vid ratio-line))
     (cond
       [(or (not leader-line-text) (not target-line-text)) world]
       [else
        (define leader-len (string-length leader-line-text))
        (define target-len (string-length target-line-text))
        (define col
          (if (zero? leader-len)
              0
              (min target-len
                   (round (* (/ (min (cdr la) leader-len) leader-len)
                             target-len)))))
        (define-values (w1 _fx1)
          (world-set-view-anchor-point! world follower-vid (point line col)))
        w1])]))

(define (sync-pair-viewport! world st p)
  (define src-vid (source-view-id world (pair-source-doc-id p)))
  (define mirror-vid (pair-mirror-view-id p))
  (cond
    [(or (not src-vid) (not mirror-vid)
         (not (q-view world src-vid)) (not (q-view world mirror-vid)))
     (values world st)]
    [else
     (define sa (view-anchor world src-vid))
     (define ma (view-anchor world mirror-vid))
     (define old-sa (pair-source-anchor p))
     (define old-ma (pair-mirror-anchor p))
     (define source-changed? (not (equal? sa old-sa)))
     (define mirror-changed? (not (equal? ma old-ma)))
     (define leader
       (cond
         [(and source-changed? (not mirror-changed?)) 'source]
         [(and mirror-changed? (not source-changed?)) 'mirror]
         [(and source-changed? mirror-changed?)
          (if (equal? (q-focus-view-id world) mirror-vid) 'mirror 'source)]
         [else #f]))
     (cond
       [(not leader) (values world st)]
       [else
        (define w1
          (case leader
            [(source) (sync-viewport! world src-vid mirror-vid)]
            [(mirror) (sync-viewport! world mirror-vid src-vid)]
            [else world]))
        (define sa* (view-anchor w1 src-vid))
        (define ma* (view-anchor w1 mirror-vid))
        (if (and (equal? sa* old-sa) (equal? ma* old-ma))
            (values w1 st)
            (values w1
                    (state-set-pair
                     st
                     (struct-copy pair p
                                  [source-anchor sa*]
                                  [mirror-anchor ma*]))))])]))

;;; ════════════════ changes hooks ════════════════

(define (project-source-changes caps world ctx ps)
  (define st (decode-ps ps))
  (define did (change-context-doc-id ctx))
  (cond
    [(not st) (values world ps '())]
    [else
     (define p (pair-for-source st did))
     (cond
       [(or (not p) (not (eq? (q-doc-role world did) 'user)))
        (values world ps '())]
       [(q-async? world)
        (define old-tid (pair-timer-id p))
        (define-values (w1 fx1 tid) (schedule-timer! world 80))
        (define p*
          (struct-copy pair p
                       [timer-id tid]
                       [pending-version (q-doc-content-version world did)]))
        (values w1 (encode-ps (state-set-pair st p*))
                (append (if old-tid
                            (list (effect 'timer/cancel old-tid))
                            '())
                        fx1))]
       [else
        (define-values (w1 st1) (project-source-changes-sync world st did))
        (values w1 (encode-ps st1) '())])]))

(define (capture-mirror-changes caps world ctx ps)
  (define st (decode-ps ps))
  (define did (change-context-doc-id ctx))
  (cond
    [(not st) (values world ps '())]
    [else
     (define p (pair-for-mirror st did))
     (cond
       [(or (not p) (not (eq? (q-doc-role world did) 'derived)))
        (values world ps '())]
       [else
        (define tr (pair-translator st p))
        (cond
          [(not tr)
           (values (flash-world world (i18n:tr caps 'bilingual.flash.translator-missing)) ps '())]
          [else
           (define new-mirror-lines (split-lines (q-doc-text world did)))
           (define old-mirror-lines (pair-mirror-lines p))
           (define-values (os oe ns ne) (line-diff old-mirror-lines new-mirror-lines))
           (cond
             [(not (= (length old-mirror-lines) (length (pair-source-lines p))))
              (values (flash-world world (i18n:tr caps 'bilingual.flash.pair-out-of-sync)) ps '())]
             [(and (= os oe) (= ns ne)) (values world ps '())]
             [else
              (define changed (slice new-mirror-lines ns ne))
              (define inverse
                (for/list ([line (in-list changed)])
                  ((translator-inverse-line tr) line)))
              (cond
                [(ormap (lambda (x) (not x)) inverse)
                 (values (flash-world world (i18n:tr caps 'bilingual.flash.inverse-failed))
                         ps '())]
                [else
                 (values world ps
                         (list (action 'bilingual/replace-source
                                       (list (pair-source-doc-id p)
                                             os oe inverse))))])])])])]))

(define (replace-source-action caps world ps payload)
  (define-values (src-did start end lines)
    (if (list? payload)
        (values (list-ref payload 0) (list-ref payload 1)
                (list-ref payload 2) (list-ref payload 3))
        (values #f 0 0 '())))
  (define svid (and src-did (source-view-id world src-did)))
  (cond
    [(or (not src-did) (not svid) (not (q-view world svid)))
     (values (flash-world world (i18n:tr caps 'bilingual.flash.source-no-view-2))
             ps '())]
    [else
     (define-values (w1 fx1)
       (surface-replace-lines! caps world svid start end lines))
     (define ps* (q-plugin-state w1 'bilingual))
     (values w1 (or ps* ps) fx1)]))

;;; ════════════════ mirror 行 patch / 动态词典更新 ════════════════

(define (apply-retranslated-lines! world p source-lines dirty-lines
                                    translated-lines translated-faces
                                    source-version tr-version)
  (define old-mirror-lines (pair-mirror-lines p))
  (define old-mirror-faces (pair-mirror-faces p))
  (define n (length old-mirror-lines))
  (cond
    [(or (not (= (length old-mirror-faces) n))
         (not (= (length source-lines) n))
         (not (= (length dirty-lines) (length translated-lines)))
         (not (= (length dirty-lines) (length translated-faces)))
         (for/or ([i (in-list dirty-lines)])
           (or (not (exact-nonnegative-integer? i)) (>= i n))))
     (values world #f)]
    [else
     (define linesv (list->vector old-mirror-lines))
     (define facesv (list->vector old-mirror-faces))
     (for ([i (in-list dirty-lines)]
           [line (in-list translated-lines)]
           [face (in-list translated-faces)])
       (vector-set! linesv i line)
       (vector-set! facesv i face))
     (define new-mirror-lines (vector->list linesv))
     (define new-mirror-faces (vector->list facesv))
     (define mdid (pair-mirror-doc-id p))
     (define-values (w1 accepted?)
       (write-mirror! world p new-mirror-lines new-mirror-faces))
     (cond
       [(not accepted?) (values w1 #f)]
       [else
        (values w1
                (struct-copy pair p
                             [translator-version tr-version]
                             [source-version source-version]
                             [mirror-version (q-doc-content-version w1 mdid)]
                             [pending-version #f]
                             [pending-job-id #f]
                             [timer-id #f]
                             [source-lines source-lines]
                             [mirror-lines new-mirror-lines]
                             [mirror-faces new-mirror-faces]))])]))

(define (submit-retranslate-lines-job! caps world st p dirty-lines tr)
  (define src-did (pair-source-doc-id p))
  (define version (q-doc-content-version world src-did))
  (cond
    [(or (not version) (not tr) (null? dirty-lines))
     (values world st '())]
    [else
     (define tr-id (translator-id tr))
     (define tr-version (translator-version tr))
     (define payload
       (list src-did version tr-id tr-version dirty-lines))
     (define snap (plugin-state-set world 'bilingual (encode-ps st)))
     (define-values (w1 fx1 job)
       (submit-job! caps world 'bilingual-retranslate-lines
                    payload (list src-did version) snap))
     (define p*
       (struct-copy pair p
                    [timer-id #f]
                    [pending-version version]
                    [pending-job-id (job-id job)]))
     (values w1 (state-set-pair st p*) fx1)]))

(define (update-pairs-after-lexicon! caps world st added new-tr)
  (define added-words (for/list ([entry (in-list added)]) (car entry)))
  (define new-version (translator-version new-tr))
  (define ids (map pair-source-doc-id (state-pairs st)))
  (for/fold ([w world] [st* st] [fx '()]) ([src-did (in-list ids)])
    (define p (pair-for-source st* src-did))
    (cond
      [(or (not p) (not (equal? (pair-translator-id p) (translator-id new-tr))))
       (values w st* fx)]
      [else
       (define source-lines (pair-source-lines p))
       (define mirror-lines (pair-mirror-lines p))
       (define mirror-faces (pair-mirror-faces p))
       (define shape-ok?
         (and (not (null? source-lines))
              (= (length source-lines) (length mirror-lines))
              (= (length mirror-faces) (length mirror-lines))))
       (define dirty-lines
         (if shape-ok?
             (bilingual-lines-with-words source-lines added-words)
             '()))
       (cond
         [(or (pair-timer-id p) (pair-pending-job-id p))
          (values w (state-set-pair st* (struct-copy pair p [force-full? #t])) fx)]
         [(not shape-ok?)
          (values w (state-set-pair st* (struct-copy pair p [force-full? #t])) fx)]
         [(null? dirty-lines)
          (values w
                  (state-set-pair st*
                                  (struct-copy pair p [translator-version new-version]))
                  fx)]
         [(q-async? w)
          (define-values (w1 st1 fx1)
            (submit-retranslate-lines-job! caps w st* p dirty-lines new-tr))
          (values w1 st1 (append fx fx1))]
         [else
          (define src-did* (pair-source-doc-id p))
          (define source-version (q-doc-content-version w src-did*))
          (define source-faces (source-face-lines w src-did* source-lines))
          (define translated
            (for/list ([i (in-list dirty-lines)])
              (translate-line+face new-tr
                                   (list-ref source-lines i)
                                   (and source-faces (list-ref source-faces i)))))
          (define-values (w1 p*)
            (apply-retranslated-lines!
             w p source-lines dirty-lines
             (map car translated) (map cdr translated)
             source-version new-version))
          (values w1
                  (state-set-pair
                   st*
                   (or p*
                       (struct-copy pair p [translator-version new-version])))
                  fx)])])))

;;; ════════════════ job handlers ════════════════

(define (handle-full-job caps world st ev)
  (define id (list-ref ev 1))
  (define result (list-ref ev 3))
  (define tag (list-ref ev 4))
  (define source-doc-id (and (list? tag) (pair? tag) (car tag)))
  (define p (and source-doc-id (pair-for-source st source-doc-id)))
  (cond
    [(not p) (values world st '())]
    [(not (equal? (pair-pending-job-id p) id)) (values world st '())]
    [(job-error? result)
     (values (flash-world
              world
              (i18n:tr caps 'bilingual.flash.translation-failed
                          (job-error-message result)))
             (clear-pending st p) '())]
    [(not (and (list? result) (= (length result) 7)))
     (values world (clear-pending st p) '())]
    [else
     (define r-did (list-ref result 0))
     (define r-version (list-ref result 1))
     (define r-tr-id (list-ref result 2))
     (define r-tr-ver (list-ref result 3))
     (define r-source-lines (list-ref result 4))
     (define r-mirror-lines (list-ref result 5))
     (define r-mirror-faces (list-ref result 6))
     (define current-version (q-doc-content-version world source-doc-id))
     (cond
       [(or (not (equal? r-did source-doc-id))
            (not (equal? r-version current-version))
            (not (equal? r-tr-id (pair-translator-id p)))
            (not (equal? r-tr-ver (pair-translator-version p))))
        (values world (clear-pending st p) '())]
       [else
        (define mdid (pair-mirror-doc-id p))
        (define-values (w1 accepted?)
          (write-mirror! world p r-mirror-lines r-mirror-faces))
        (define p*
          (struct-copy pair p
                       [source-version r-version]
                       [mirror-version (and accepted? (q-doc-content-version w1 mdid))]
                       [pending-version #f]
                       [pending-job-id #f]
                       [timer-id #f]
                       [source-lines r-source-lines]
                       [mirror-lines r-mirror-lines]
                       [mirror-faces r-mirror-faces]))
        (values w1 (state-set-pair st p*) '())])]))

(define (handle-edit-job caps world st ev)
  (define id (list-ref ev 1))
  (define result (list-ref ev 3))
  (define tag (list-ref ev 4))
  (define source-doc-id (and (list? tag) (pair? tag) (car tag)))
  (define p (and source-doc-id (pair-for-source st source-doc-id)))
  (cond
    [(not p) (values world st '())]
    [(not (equal? (pair-pending-job-id p) id)) (values world st '())]
    [(job-error? result)
     (values (flash-world
              world
              (i18n:tr caps 'bilingual.flash.translation-failed
                          (job-error-message result)))
             (clear-pending st p) '())]
    [(not (and (list? result) (= (length result) 11)))
     (values world (clear-pending st p) '())]
    [else
     (define r-did (list-ref result 0))
     (define r-version (list-ref result 1))
     (define r-tr-id (list-ref result 2))
     (define r-tr-ver (list-ref result 3))
     (define os (list-ref result 4))
     (define oe (list-ref result 5))
     (define ns (list-ref result 6))
     (define ne (list-ref result 7))
     (define r-source-lines (list-ref result 8))
     (define translated-lines (list-ref result 9))
     (define translated-faces (list-ref result 10))
     (define current-version (q-doc-content-version world source-doc-id))
     (define old-source-lines (pair-source-lines p))
     (define old-mirror-lines (pair-mirror-lines p))
     (define old-mirror-faces (pair-mirror-faces p))
     (cond
       [(or (not (equal? r-did source-doc-id))
            (not (equal? r-version current-version))
            (not (equal? r-tr-id (pair-translator-id p)))
            (not (equal? r-tr-ver (pair-translator-version p)))
            (not (= (length old-source-lines) (length old-mirror-lines)))
            (not (= (length old-mirror-faces) (length old-mirror-lines)))
            (not (and (integer? os) (integer? oe) (integer? ns) (integer? ne)
                      (<= 0 os oe (length old-source-lines))
                      (<= 0 ns ne (length r-source-lines))))
            (not (= (length translated-lines) (length translated-faces)))
            (not (= (length translated-lines) (- ne ns))))
        (values world (clear-pending st p) '())]
       [else
        (define new-mirror-lines
          (append (take old-mirror-lines os)
                  translated-lines
                  (drop old-mirror-lines oe)))
        (define new-mirror-faces
          (append (take old-mirror-faces os)
                  translated-faces
                  (drop old-mirror-faces oe)))
        (define mdid (pair-mirror-doc-id p))
        (define-values (w1 accepted?)
          (write-mirror! world p new-mirror-lines new-mirror-faces))
        (define p*
          (struct-copy pair p
                       [translator-version r-tr-ver]
                       [source-version r-version]
                       [mirror-version (and accepted? (q-doc-content-version w1 mdid))]
                       [pending-version #f]
                       [pending-job-id #f]
                       [timer-id #f]
                       [source-lines r-source-lines]
                       [mirror-lines new-mirror-lines]
                       [mirror-faces new-mirror-faces]))
        (values w1 (state-set-pair st p*) '())])]))

(define (handle-retranslate-job caps world st ev)
  (define id (list-ref ev 1))
  (define result (list-ref ev 3))
  (define tag (list-ref ev 4))
  (define source-doc-id (and (list? tag) (pair? tag) (car tag)))
  (define p (and source-doc-id (pair-for-source st source-doc-id)))
  (cond
    [(not p) (values world st '())]
    [(not (equal? (pair-pending-job-id p) id)) (values world st '())]
    [(job-error? result)
     (values (flash-world
              world
              (i18n:tr caps 'bilingual.flash.line-retranslate-failed
                          (job-error-message result)))
             (clear-pending st p) '())]
    [(not (and (list? result) (= (length result) 8)))
     (values world (clear-pending st p) '())]
    [else
     (define r-did (list-ref result 0))
     (define r-version (list-ref result 1))
     (define r-tr-id (list-ref result 2))
     (define r-tr-ver (list-ref result 3))
     (define r-source-lines (list-ref result 4))
     (define dirty-lines (list-ref result 5))
     (define translated-lines (list-ref result 6))
     (define translated-faces (list-ref result 7))
     (define current-version (q-doc-content-version world source-doc-id))
     (cond
       [(or (not (equal? r-did source-doc-id))
            (not (equal? r-version current-version))
            (not (equal? r-tr-id (pair-translator-id p))))
        (values world (clear-pending st p) '())]
       [else
        (define-values (w1 p*)
          (apply-retranslated-lines!
           world p r-source-lines dirty-lines
           translated-lines translated-faces
           r-version r-tr-ver))
        (values w1
                (if p* (state-set-pair st p*) (clear-pending st p))
                '())])]))

(define (handle-word-job caps world st ev translator)
  (define id (list-ref ev 1))
  (define lex (state-lexicon st))
  (cond
    [(not (equal? (lexicon-job-id lex) id)) (values world st '())]
    [else
     (define result (list-ref ev 3))
     (define lex0 (lexicon-set-job-id (lexicon-clear-all-pending lex) #f))
     (define st0 (state-set-lexicon st lex0))
     (cond
       [(job-error? result)
        (values (flash-world
                 world
                 (i18n:tr caps 'bilingual.flash.word-translation-failed
                              (job-error-message result)))
                st0 '())]
       [(not (and (list? result) (= (length result) 2)))
        (values world st0 '())]
       [else
        (define result-generation (list-ref result 0))
        (define entries (list-ref result 1))
        (cond
          [(not (equal? result-generation (lexicon-generation lex)))
           (values world st0 '())]
          [else
           (define-values (lex* added conflicts)
             (lexicon-merge lex0 entries
                            (translator-forward translator)
                            (translator-inverse translator)))
           (define st1 (state-set-lexicon st0 lex*))
           (cond
             [(null? added)
              (values (flash-world
                       world
                       (if (null? conflicts)
                           (i18n:tr caps 'bilingual.flash.no-word-translations)
                           (i18n:tr caps 'bilingual.flash.word-conflicts
                               (length conflicts))))
                      st1 '())]
             [else
              (define new-tr (lexicon->translator translator lex*))
              (define-values (w1 st2 fx2)
                (update-pairs-after-lexicon! caps world st1 added new-tr))
              (values (flash-world
                       w1
                       (i18n:tr caps 'bilingual.flash.added-words
                               (length added)
                               (if (null? conflicts)
                                   ""
                                   (i18n:tr caps 'bilingual.flash.conflicts-suffix (length conflicts)))))
                      st2 fx2)])])])]))

(define (handle-job caps world ps ev translator)
  (define kind (list-ref ev 2))
  (define st (decode-ps ps))
  (cond
    [(not (bilingual-state? st)) (values world ps '())]
    [(eq? kind 'bilingual-word-translate)
     (define-values (w1 st1 fx1) (handle-word-job caps world st ev translator))
     (values w1 (encode-ps st1) fx1)]
    [(eq? kind 'bilingual-translate)
     (define-values (w1 st1 fx1) (handle-full-job caps world st ev))
     (values w1 (encode-ps st1) fx1)]
    [(eq? kind 'bilingual-translate-edit)
     (define-values (w1 st1 fx1) (handle-edit-job caps world st ev))
     (values w1 (encode-ps st1) fx1)]
    [(eq? kind 'bilingual-retranslate-lines)
     (define-values (w1 st1 fx1) (handle-retranslate-job caps world st ev))
     (values w1 (encode-ps st1) fx1)]
    [else (values world ps '())]))

;;; ════════════════ 动态词翻译请求（公开） ════════════════

(define (bilingual-request-word-translations! caps world ps
                                              [translator default-translator])
  (define st (decode-ps ps))
  (cond
    [(not (bilingual-state? st))
     (values (flash-world world (i18n:tr caps 'bilingual.flash.plugin-state-missing)) ps '())]
    [else
     (define lex (state-lexicon st))
     (cond
       [(lexicon-job-id lex)
        (values (flash-world world (i18n:tr caps 'bilingual.flash.word-translation-running))
                ps '())]
       [else
        (define vid (q-focus-view-id world))
        (define did (and vid (q-view-doc-id world vid)))
        (cond
          [(not did)
           (values (flash-world world (i18n:tr caps 'bilingual.flash.no-focused-view)) ps '())]
          [(not (eq? (q-doc-role world did) 'user))
           (values (flash-world world (i18n:tr caps 'bilingual.flash.focus-not-user-doc))
                   ps '())]
          [else
           (define words (bilingual-word-candidates world did))
           (define known (translator-forward translator))
           (define unknown
             (for/list ([w (in-list words)]
                        #:unless (hash-has-key? known w)
                        #:unless (lexicon-known? lex w)
                        #:unless (lexicon-pending? lex w))
               w))
           (define batch (take unknown (min 200 (length unknown))))
           (cond
             [(null? batch)
              (values (flash-world world (i18n:tr caps 'bilingual.flash.no-new-words)) ps '())]
             [else
              (define lex1 (lexicon-add-pending lex batch))
              (define generation (lexicon-generation lex1))
              (define r (q-resource-for-doc world did))
              (define context (list (cons 'path (and r (resource-path r)))
                                    (cons 'lang 'racket)))
              (define payload
                (list (translator-id translator) generation batch context))
              (define-values (w1 fx1 job)
                (submit-job! caps world 'bilingual-word-translate
                             payload
                             (list (translator-id translator)
                                   generation)))
              (define lex2 (lexicon-set-job-id lex1 (job-id job)))
              (define st1 (state-set-lexicon st lex2))
              (define ps1 (encode-ps st1))
              (values (plugin-state-set
                       (flash-world
                        w1
                        (i18n:tr caps 'bilingual.flash.translating-words (length batch)))
                       'bilingual ps1)
                      ps1
                      fx1)])])])]))

;;; ════════════════ sync ════════════════

(define (sync-bilingual caps world ps)
  (define st0 (decode-ps ps))
  (cond
    [(not st0) (values world ps '())]
    [else
     ;; 清理源 / mirror 已不存在的 pair。
     (define-values (w-pruned st-pruned)
       (for/fold ([w world] [st st0]) ([p0 (in-list (state-pairs st0))])
         (define src-did (pair-source-doc-id p0))
         (define mdid (pair-mirror-doc-id p0))
         (define p (pair-for-source st src-did))
         (cond
           [(not p) (values w st)]
           [(or (not (q-doc w src-did)) (not (q-doc w mdid)))
            (define w* (if (q-doc w mdid)
                           (remove-derived-pair! caps w p #f)
                           w))
            (values w* (state-remove-pair st src-did))]
           [else (values w st)])))
     (define-values (w1 st1 fx1)
       (if (q-async? w-pruned)
           (for/fold ([w w-pruned] [st st-pruned] [fx '()])
                     ([p0 (in-list (state-pairs st-pruned))])
             (define p (pair-for-source st (pair-source-doc-id p0)))
             (cond
               [(not p) (values w st fx)]
               [else
                (define-values (w* st* fx*)
                  (ensure-pair-async! caps w st p))
                (values w* st* (append fx fx*))]))
           (for/fold ([w w-pruned] [st st-pruned] [fx '()])
                     ([p0 (in-list (state-pairs st-pruned))])
             (define p (pair-for-source st (pair-source-doc-id p0)))
             (cond
               [(not p) (values w st fx)]
               [else
                (define-values (w* st*) (project-pair-sync w st p))
                (values w* st* fx)]))))
     (define-values (w2 st2)
       (for/fold ([w w1] [st st1])
                 ([p0 (in-list (state-pairs st1))])
         (define p (pair-for-source st (pair-source-doc-id p0)))
         (cond
           [(not p) (values w st)]
           [else (sync-pair-viewport! w st p)])))
     ;; st2 未变化时直接复用旧 ps，避免每帧对大状态做 encode + equal?。
     (define ps*
       (if (eq? st2 st0)
           ps
           (encode-ps st2)))
     (values w2 ps* fx1)]))

;;; ════════════════ 命令 ════════════════

(define (focus-or-reattach-mirror! caps world st p)
  (define mvid (pair-mirror-view-id p))
  (define mdid (pair-mirror-doc-id p))
  (cond
    [(not (q-doc world mdid))
     (values world st (i18n:tr caps 'bilingual.flash.mirror-missing))]
    [(view-attached? world mvid)
     (define-values (w1 fx1 ok?) (world-focus-view-if-attached! world mvid))
     (values w1 st (if ok?
                           (i18n:tr caps 'bilingual.flash.mirror-focused)
                           (i18n:tr caps 'bilingual.flash.mirror-detached)))]
    [else
     (define src-vid (attached-source-view-id world (pair-source-doc-id p)))
     (cond
       [(not src-vid)
        (values world st (i18n:tr caps 'bilingual.flash.source-view-detached))]
       [else
        (define-values (w1 attached?) (attach-mirror-view! world src-vid mvid))
        (cond
          [(not attached?) (values w1 st (i18n:tr caps 'bilingual.flash.cannot-reattach-mirror))]
          [else
           (define-values (w2 fx2 ok?) (world-focus-view-if-attached! w1 mvid))
           (values w2 st (i18n:tr caps 'bilingual.flash.mirror-reattached))])])]))

(define (toggle-bilingual-command caps world ps translator)
  (define st (decode-ps ps))
  (define vid (q-focus-view-id world))
  (define did (and vid (q-view-doc-id world vid)))
  (cond
    [(not (bilingual-state? st)) (values world ps '())]
    [(not did)
     (values (flash-world world (i18n:tr caps 'bilingual.flash.no-focused-view)) ps '())]
    [else
     (define doc (q-doc world did))
     (define role (and doc (doc-role doc)))
     (cond
       [(eq? role 'user)
        (define r (q-resource-for-doc world did))
        (define mode (and r (resource-mode r)))
        (cond
          [(not (eq? mode 'racket))
           (values (flash-world world (i18n:tr caps 'bilingual.flash.focus-not-racket))
                   ps '())]
          [else
           (define p (pair-for-source st did))
           (cond
             [p
              (define-values (w1 st1 msg)
                (focus-or-reattach-mirror! caps world st p))
              (values (flash-world w1 msg) (encode-ps st1) '())]
             [else
              (define-values (w1 st1 msg opened?)
                (open-pair! caps world st vid did doc r translator))
              (values (flash-world w1 msg)
                      (encode-ps st1)
                      '())])])]
       [(eq? role 'derived)
        (define p (pair-for-mirror st did))
        (cond
          [p
           (define-values (w1 st1)
             (close-pair! caps world st p #:focus-source? #t))
           (values (flash-world w1 (i18n:tr caps 'bilingual.flash.closed)) (encode-ps st1) '())]
          [else
           (values (flash-world world (i18n:tr caps 'bilingual.flash.mirror-not-paired))
                   ps '())])]
       [else
        (values (flash-world world (i18n:tr caps 'bilingual.flash.not-text-buffer)) ps '())])]))

(define (full-translate-command caps world ps)
  (define st (decode-ps ps))
  (define vid (q-focus-view-id world))
  (define did (and vid (q-view-doc-id world vid)))
  (cond
    [(not (bilingual-state? st)) (values world ps '())]
    [else
     (define role (and did (q-doc-role world did)))
     (define p
       (and did
            (case role
              [(user) (pair-for-source st did)]
              [(derived) (pair-for-mirror st did)]
              [else #f])))
     (cond
       [(not p)
        (values (flash-world world (i18n:tr caps 'bilingual.flash.no-pair)) ps '())]
       [else
        (define old-tid (pair-timer-id p))
        (define p1
          (struct-copy pair p
                       [force-full? #t]
                       [timer-id #f]
                       [pending-version #f]
                       [pending-job-id #f]))
        (define st1 (state-set-pair st p1))
        (cond
          [(q-async? world)
           (define-values (w1 st2 fx1)
             (submit-projection-job! caps world st1 p1 #:force-full? #t))
           (values (flash-world w1 (i18n:tr caps 'bilingual.flash.full-translation-started))
                   (encode-ps st2)
                   (append (if old-tid
                               (list (effect 'timer/cancel old-tid))
                               '())
                           fx1))]
          [else
           (define-values (w1 st2) (full-project-pair-sync world st1 p1))
           (values (flash-world w1 (i18n:tr caps 'bilingual.flash.full-translation-done))
                   (encode-ps st2) '())])])]))

;;; ════════════════ services / plugin ════════════════

(define (snapshot-bilingual-state snapshot)
  (sexpr->bilingual-state (q-plugin-state snapshot 'bilingual)))

(define (snapshot-translator snapshot tr-id)
  (define st (snapshot-bilingual-state snapshot))
  (define base (and tr-id (translator-for-id tr-id)))
  (and st base (lexicon->translator base (state-lexicon st))))

(define (bilingual-translate-service snapshot payload i18n)
  (define-values (source-doc-id version tr-id _tr-version)
    (apply values payload))
  (define tr (snapshot-translator snapshot tr-id))
  (define doc (q-doc snapshot source-doc-id))
  (cond
    [(not tr) (job-error (i18n-tr i18n 'bilingual.job.unknown-translator tr-id))]
    [(or (not doc)
         (not (equal? (q-doc-content-version snapshot source-doc-id) version)))
     (job-error (i18n-tr i18n 'bilingual.job.doc-version-mismatch))]
    [else
     (define source-lines (split-lines (doc-text doc)))
     (define source-faces (source-face-lines snapshot source-doc-id source-lines))
     (define translated (translate-lines+faces tr source-lines source-faces))
     (list source-doc-id version tr-id (translator-version tr)
           source-lines
           (map car translated)
           (map cdr translated))]))

(define (bilingual-translate-edit-service snapshot payload i18n)
  (define-values (source-doc-id version tr-id _tr-version)
    (apply values payload))
  (define tr (snapshot-translator snapshot tr-id))
  (define doc (q-doc snapshot source-doc-id))
  (define st (snapshot-bilingual-state snapshot))
  (define p (and st (pair-for-source st source-doc-id)))
  (cond
    [(not tr) (job-error (i18n-tr i18n 'bilingual.job.unknown-translator tr-id))]
    [(or (not doc) (not p)
         (not (equal? (q-doc-content-version snapshot source-doc-id) version)))
     (job-error (i18n-tr i18n 'bilingual.job.doc-pair-version-mismatch))]
    [else
     (define old-lines (pair-source-lines p))
     (define new-lines (split-lines (doc-text doc)))
     (define-values (os oe ns ne) (line-diff old-lines new-lines))
     (define changed (slice new-lines ns ne))
     (define source-faces
       (and changed (source-face-lines snapshot source-doc-id new-lines)))
     (define changed-faces (and source-faces (slice source-faces ns ne)))
     (define translated (translate-lines+faces tr changed changed-faces))
     (list source-doc-id version tr-id (translator-version tr)
           os oe ns ne new-lines
           (map car translated)
           (map cdr translated))]))

(define (bilingual-retranslate-lines-service snapshot payload i18n)
  (define-values (source-doc-id version tr-id _tr-version dirty-lines)
    (apply values payload))
  (define tr (snapshot-translator snapshot tr-id))
  (define doc (q-doc snapshot source-doc-id))
  (cond
    [(not tr) (job-error (i18n-tr i18n 'bilingual.job.unknown-translator tr-id))]
    [(or (not doc)
         (not (equal? (q-doc-content-version snapshot source-doc-id) version)))
     (job-error (i18n-tr i18n 'bilingual.job.doc-version-mismatch))]
    [else
     (define source-lines (split-lines (doc-text doc)))
     (define source-faces (source-face-lines snapshot source-doc-id source-lines))
     (define translated
       (for/list ([i (in-list dirty-lines)])
         (translate-line+face tr
                              (list-ref source-lines i)
                              (and source-faces (list-ref source-faces i)))))
     (list source-doc-id version tr-id (translator-version tr)
           source-lines dirty-lines
           (map car translated)
           (map cdr translated))]))

(define (make-bilingual-plugin #:word-translator [word-translator #f]
                                #:target-language [target-language #f]
                                #:i18n [i18n #f])
  (define translator
    (or (and target-language
             (translator-for-target-language target-language))
        default-translator))
  (define i18n* (or i18n (make-i18n-for-locale "en")))
  (define translate-service-obj
    (service 'bilingual-translate
             (lambda (snapshot payload)
               (bilingual-translate-service snapshot payload i18n*))))
  (define translate-edit-service-obj
    (service 'bilingual-translate-edit
             (lambda (snapshot payload)
               (bilingual-translate-edit-service snapshot payload i18n*))))
  (define retranslate-service-obj
    (service 'bilingual-retranslate-lines
             (lambda (snapshot payload)
               (bilingual-retranslate-lines-service snapshot payload i18n*))))
  (define (word-service payload)
    (define generation (list-ref payload 1))
    (define entries
      (if word-translator
          (word-translator payload)
          '()))
    (list generation (if (list? entries) entries '())))
  (define named-commands
    (list
     (cons 'bilingual/toggle
           (make-guarded-command
            #:when (lambda (caps world ps) (eq? (q-focus-pane-kind world) 'editor))
            #:run (lambda (caps world ps)
                    (toggle-bilingual-command caps world ps translator))))
     (cons 'bilingual/full-translate full-translate-command)))
  (make-plugin
   #:id 'bilingual
   #:state (encode-ps (make-bilingual-state))
   #:theme bilingual-theme
   #:named-commands named-commands
   #:hooks
   (list
    (make-hook #:owner 'bilingual
               #:id 'project-source
               #:operation 'changes
               #:phase 'derive
               #:priority 20
               #:fn project-source-changes)
    (make-hook #:owner 'bilingual
               #:id 'capture-mirror
               #:operation 'changes
               #:phase 'observe
               #:priority 0
               #:fn capture-mirror-changes))
   #:sync sync-bilingual
   #:doc-binding bilingual-doc-binding
   #:services (list translate-service-obj
                    translate-edit-service-obj
                    retranslate-service-obj
                    (service 'bilingual-word-translate word-service))
   #:handle-job (lambda (caps world ps ev)
                  (handle-job caps world ps ev translator))
   #:handle-timer handle-timer
   #:actions (list (cons 'bilingual/replace-source replace-source-action))))

(define bilingual-plugin (make-bilingual-plugin))
