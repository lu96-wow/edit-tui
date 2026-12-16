#lang racket

;;; edit-tui/plugins/bracket-color/plugin.rkt —— 通用文件括号深度 / 配对着色
;;;
;;; 对所有 text mode 的 user 文档生效（Racket / C 分别由各自 color 插件处理）：
;;;   · 括号嵌套深度背景
;;;   · 括号字符提亮
;;;   · 光标所在括号与配对括号高亮
;;;
;;; 与其它 face 插件一样：sync 走主线程，async 走 face worker 整轨一次 swap。

(require "../../editor/api/plugin.rkt"
         "../../editor/api/read.rkt"
         "../../editor/api/state.rkt"
         "../../editor/api/value.rkt"
         "../../editor/api/view.rkt"
         "../../editor/api/face.rkt"
         "../../editor/api/layout.rkt"
         "../../lang/shared/edit.rkt"
         "../../lang/shared/bracket.rkt"
         "../../core/face/api.rkt")

(provide bracket-color-plugin
         (struct-out text-bracket-entry))

(struct text-bracket-entry
  (version bracket-state bracket-pairs-version bracket-pairs)
  #:transparent)

(struct text-bracket-request (version focus) #:transparent)
(struct text-bracket-worker-entry
  (version bracket-state bracket-pairs-version bracket-pairs)
  #:transparent)

(define empty-text-bracket-cache (hash))
(define text-bracket-worker-cache (make-ephemeron-hasheq))

(define (text-doc? ed state did lines)
  (and lines
       (eq? (editor-doc-kind ed did) 'user)
       (let ([mode (state-doc-mode state did)])
         (and (or (eq? mode 'text) (not mode)) #t))))

(define (doc-focus-info ed state did)
  (define vid (editor-focus-view-id state))
  (define fdid (and vid (editor-view-doc-id ed vid)))
  (and (equal? fdid did)
       (let ([line (editor-view-point-line ed vid)]
             [col (editor-view-point-column ed vid)])
         (and line col (cons line col)))))

;;; ════════════════ role -> face ════════════════

(define (role->face-layer role)
  (cond
    [(generic-bracket-glyph-bg-role role)
     (face role (generic-bracket-glyph-bg-role role) '())]
    [(generic-bracket-role? role) (face #f role '())]
    [else (face role #f '())]))

(define (line->faces bracket match-roles line-no)
  (define n (vector-length bracket))
  (for/vector ([i (in-range n)])
    (define br0 (vector-ref bracket i))
    (define br (or (and match-roles
                        (hash-ref match-roles (cons line-no i) #f))
                   br0))
    (and br (role->face-layer br))))

(define (bracket-state->face-track bstate [match-roles #f])
  (define bracket-lines (generic-bracket-state-bracket-roles bstate))
  (for/list ([bracket (in-vector bracket-lines)]
             [ln (in-naturals)])
    (line->faces bracket match-roles ln)))

(define (bracket-state->dirty-face-lines bstate dirty-lines [match-roles #f])
  (define bracket-lines (generic-bracket-state-bracket-roles bstate))
  (for/list ([ln (in-list dirty-lines)]
             #:when (< ln (vector-length bracket-lines)))
    (cons ln (line->faces (vector-ref bracket-lines ln) match-roles ln))))

(define (bracket-match-info bstate pairs-version pairs lines version focus)
  (define roles (generic-bracket-state-bracket-roles bstate))
  (define bpos (generic-bracket-position-at-focus roles focus))
  (cond
    [(not bpos)
     (values #f #f pairs-version pairs)]
    [else
     (define pairs*
       (if (equal? pairs-version version)
           pairs
           (generic-bracket-pair-map/lines lines)))
     (define other (hash-ref pairs* bpos #f))
     (define match (and other (list bpos other)))
     (values (generic-bracket-match-roles roles match)
             bpos
             version
             pairs*)]))

(define (changes->line-edits changes)
  (for/list ([ch (in-list changes)])
    (define before (change-before ch))
    (define after (change-after ch))
    (line-edit (point-line (range-start before))
               (point-line (range-end before))
               (point-line (range-start after))
               (point-line (range-end after)))))

;;; ════════════════ 写回 ════════════════

(define (write-full-track! ed did version vids bstate match-roles)
  (define key (list did version 'bracket-color match-roles))
  (define track (bracket-state->face-track bstate match-roles))
  (for ([vid (in-list vids)])
    (editor-set-view-face-track! ed vid track
                                 #:base-version version
                                 #:key key)))

(define (write-dirty-lines! ed did version vids bstate dirty match-roles)
  (define key (list did version 'bracket-color match-roles
                    (if (eq? dirty 'all) 'all (length dirty))))
  (define lines (bracket-state->dirty-face-lines bstate dirty match-roles))
  (for ([vid (in-list vids)])
    (editor-set-view-face-lines! ed vid lines
                                 #:base-version version
                                 #:key key)))

;;; ════════════════ 后台 face worker ════════════════

(define (worker-bracket-state old lines version base-version changes kind)
  (cond
    [(and old (equal? (text-bracket-worker-entry-version old) version))
     (text-bracket-worker-entry-bracket-state old)]
    [(and (eq? kind 'edit)
          old
          (equal? (text-bracket-worker-entry-version old) base-version))
     (define-values (bs _dirty)
       (generic-bracket-edit*/lines (text-bracket-worker-entry-bracket-state old)
                                    lines
                                    (changes->line-edits changes)))
     bs]
    [else (generic-bracket-open-lines lines)]))

(define (text-bracket-worker-job! target lines version base-version changes focus kind)
  (define buffer (face-target-buffer target))
  (define old (hash-ref text-bracket-worker-cache buffer #f))
  (define bstate (worker-bracket-state old lines version base-version
                                       changes kind))
  (define-values (match-roles bpos pairs-version pairs)
    (bracket-match-info bstate
                        (and old (text-bracket-worker-entry-bracket-pairs-version old))
                        (and old (text-bracket-worker-entry-bracket-pairs old))
                        lines version focus))
  (face-target-set-face-lines! target
                              (bracket-state->face-track bstate match-roles))
  (hash-set! text-bracket-worker-cache buffer
             (text-bracket-worker-entry version bstate
                                        (and bpos pairs-version)
                                        (and bpos pairs))))

;;; ════════════════ changes hook ════════════════

(define (changes-brackets ctx ps)
  (define ed (change-context-editor ctx))
  (define state (change-context-state ctx))
  (define did (change-context-doc-id ctx))
  (define base-version (change-context-base-version ctx))
  (define version (change-context-version ctx))
  (define changes (change-context-changes ctx))
  (define lines (editor-doc-lines ed did))
  (cond
    [(not (text-doc? ed state did lines))
     (values ctx ps '() #t)]
    [(state-async? state)
     (define target (editor-doc-face-target ed did))
     (cond
       [(not target) (values ctx (hash-remove ps did) '() #t)]
       [else
        (define focus (doc-focus-info ed state did))
        (define buffer (face-target-buffer target))
        (face-submit! buffer
                      (λ ()
                        (text-bracket-worker-job!
                         target lines version base-version
                         changes focus 'edit)))
        (values ctx (hash-set ps did (text-bracket-request version focus)) '() #t)])]
    [else
     (define old (hash-ref ps did #f))
     (define incremental?
       (and old (equal? (text-bracket-entry-version old) base-version)))
     (define-values (bstate dirty)
       (if incremental?
           (generic-bracket-edit*/lines (text-bracket-entry-bracket-state old)
                                        lines
                                        (changes->line-edits changes))
           (values (generic-bracket-open-lines lines) 'all)))
     (define focus (doc-focus-info ed state did))
     (define-values (match-roles bpos pairs-version pairs)
       (bracket-match-info bstate
                           (and old (text-bracket-entry-bracket-pairs-version old))
                           (and old (text-bracket-entry-bracket-pairs old))
                           lines version focus))
     (define entry (text-bracket-entry version bstate
                                       (and bpos pairs-version)
                                       (and bpos pairs)))
     (define vids (or (editor-view-ids-for-doc ed did) '()))
     (cond
       [(eq? dirty 'all)
        (write-full-track! ed did version vids bstate match-roles)]
       [(pair? dirty)
        (write-dirty-lines! ed did version vids bstate dirty match-roles)]
       [else (void)])
     (values ctx (hash-set ps did entry) '() #t)]))

;;; ════════════════ sync ════════════════

(define (sync-brackets ed state ps)
  (cond
    [(state-async? state)
     (define ps*
       (for/fold ([ps ps]) ([did (in-list (editor-user-doc-ids ed))])
         (define lines (editor-doc-lines ed did))
         (define version (editor-doc-version ed did))
         (define target (and lines version (editor-doc-face-target ed did)))
         (cond
           [(or (not lines)
                (not version)
                (not target)
                (not (text-doc? ed state did lines)))
            (hash-remove ps did)]
           [else
            (define focus (doc-focus-info ed state did))
            (define req (hash-ref ps did #f))
            (cond
              [(and (text-bracket-request? req)
                    (equal? (text-bracket-request-version req) version)
                    (equal? (text-bracket-request-focus req) focus))
               ps]
              [else
               (define buffer (face-target-buffer target))
               (face-submit! buffer
                             (λ ()
                               (text-bracket-worker-job!
                                target lines version #f '() focus 'sync)))
               (hash-set ps did (text-bracket-request version focus))])])))
     (values state ps*)]
    [else
     (define old-cache (if (hash? ps) ps empty-text-bracket-cache))
     (define (sync-doc cache did)
       (define lines (editor-doc-lines ed did))
       (define version (editor-doc-version ed did))
       (define vids (or (editor-view-ids-for-doc ed did) '()))
       (cond
         [(or (not lines) (not version) (null? vids)) cache]
         [(not (text-doc? ed state did lines)) cache]
         [else
          (define cached (hash-ref old-cache did #f))
          (define entry0
            (if (and cached (equal? (text-bracket-entry-version cached) version))
                cached
                (text-bracket-entry version
                                    (generic-bracket-open-lines lines)
                                    #f #f)))
          (define bstate (text-bracket-entry-bracket-state entry0))
          (define focus (doc-focus-info ed state did))
          (define-values (match-roles bpos pairs-version pairs)
            (bracket-match-info bstate
                                (text-bracket-entry-bracket-pairs-version entry0)
                                (text-bracket-entry-bracket-pairs entry0)
                                lines version focus))
          (define entry
            (if bpos
                (text-bracket-entry version bstate pairs-version pairs)
                entry0))
          (write-full-track! ed did version vids bstate match-roles)
          (hash-set cache did entry)]))
     (define new-cache
       (for/fold ([cache (hash)]) ([did (in-list (editor-user-doc-ids ed))])
         (sync-doc cache did)))
     (values state new-cache)]))

(define bracket-color-plugin
  (make-plugin
   #:id 'bracket-color
   #:state empty-text-bracket-cache
   #:hooks
   (list
    (make-hook #:owner 'bracket-color
               #:id 'incremental-bracket-color
               #:operation 'changes
               #:phase 'derive
               #:fn changes-brackets))
   #:sync sync-brackets))
