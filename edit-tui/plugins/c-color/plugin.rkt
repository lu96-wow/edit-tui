#lang racket

;;; edit-tui/plugins/c-color/plugin.rkt —— C 语法着色 + 通用括号深度/配对
;;;
;;; 两条路径：
;;;   · sync（headless / 测试）：changes 按行增量重扫脏行，sync 全量重扫。
;;;   · async（TUI）：face worker 内计算 color-state / bracket-state，一次 swap
;;;     写完整 face track，再发 paint signal；主线程只记已提交版本 + 焦点。
;;;
;;; 只处理 mode = 'c 的 user doc；其它文档完全不碰 face track。

(require "../../editor/api/plugin.rkt"
         "../../editor/api/read.rkt"
         "../../editor/api/state.rkt"
         "../../editor/api/value.rkt"
         "../../editor/api/view.rkt"
         "../../editor/api/face.rkt"
         "../../editor/api/layout.rkt"
         "../../lang/c/api.rkt"
         "../../lang/shared/bracket.rkt"
         "../../core/face/api.rkt")

(provide c-color-plugin
         (struct-out c-color-entry))

(struct c-color-entry
  (version
   color-state
   bracket-state
   bracket-pairs-version
   bracket-pairs)
  #:transparent)

;; async 路径只记已提交版本 + 焦点；状态在 face worker 内按 buffer 缓存。
(struct c-color-request (version focus) #:transparent)
(struct c-color-worker-entry
  (version color-state bracket-state bracket-pairs-version bracket-pairs)
  #:transparent)

(define empty-c-color-cache (hash))
(define c-color-worker-cache (make-ephemeron-hasheq))

(define (c-doc? state did lines)
  (and lines
       (eq? (state-doc-mode state did) 'c)))

;; 焦点在 doc 内时返回 (cons line col)，否则 #f。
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

(define (role-at roles i)
  (and roles (< i (vector-length roles)) (vector-ref roles i)))

(define (line->faces syntax bracket match-roles line-no)
  (define n (max (vector-length syntax) (vector-length bracket)))
  (for/vector ([i (in-range n)])
    (define br0 (role-at bracket i))
    (define br (or (and match-roles
                        (hash-ref match-roles (cons line-no i) #f))
                   br0))
    (define f (and br (role->face-layer br)))
    (define sr (role-at syntax i))
    (if sr (compose-face f (role->face-layer sr)) f)))

(define (color-state->face-track cs bstate [match-roles #f])
  (define syntax-lines (c-color-syntax-roles cs))
  (define bracket-lines (vector->list (generic-bracket-state-bracket-roles bstate)))
  (for/list ([syntax (in-list syntax-lines)]
             [bracket (in-list bracket-lines)]
             [ln (in-naturals)])
    (line->faces syntax bracket match-roles ln)))

(define (color-state->dirty-face-lines cs bstate dirty-lines [match-roles #f])
  (define syntax (list->vector (c-color-syntax-roles cs)))
  (define bracket (generic-bracket-state-bracket-roles bstate))
  (for/list ([ln (in-list dirty-lines)]
             #:when (and (< ln (vector-length syntax))
                         (< ln (vector-length bracket))))
    (cons ln (line->faces (vector-ref syntax ln)
                          (vector-ref bracket ln)
                          match-roles
                          ln))))

;;; ════════════════ 配对 / 脏行 ════════════════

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

(define (merge-dirty a b)
  (cond
    [(or (eq? a 'all) (eq? b 'all)) 'all]
    [else (sort (remove-duplicates (append a b)) <)]))

;;; ════════════════ changes -> line-edit ════════════════

(define (changes->line-edits changes)
  (for/list ([ch (in-list changes)])
    (define before (change-before ch))
    (define after (change-after ch))
    (line-edit (point-line (range-start before))
               (point-line (range-end before))
               (point-line (range-start after))
               (point-line (range-end after)))))

;;; ════════════════ 写回 ════════════════

(define (write-full-track! ed did version vids cs bstate match-roles)
  (define key (list did version 'c-color match-roles))
  (define track (color-state->face-track cs bstate match-roles))
  (for ([vid (in-list vids)])
    (editor-set-view-face-track! ed vid track
                                 #:base-version version
                                 #:key key)))

(define (write-dirty-lines! ed did version vids cs bstate dirty match-roles)
  (define key (list did version 'c-color match-roles
                    (if (eq? dirty 'all) 'all (length dirty))))
  (define lines (color-state->dirty-face-lines cs bstate dirty match-roles))
  (for ([vid (in-list vids)])
    (editor-set-view-face-lines! ed vid lines
                                 #:base-version version
                                 #:key key)))

;;; ════════════════ 后台 face worker ════════════════

(define (c-worker-color-state old lines version base-version changes kind)
  (cond
    [(and old (equal? (c-color-worker-entry-version old) version))
     (c-color-worker-entry-color-state old)]
    [(and (eq? kind 'edit)
          old
          (equal? (c-color-worker-entry-version old) base-version))
     (define-values (cs _dirty)
       (c-color-edit*/lines (c-color-worker-entry-color-state old)
                            lines
                            (changes->line-edits changes)))
     cs]
    [else (c-color-open-lines lines)]))

(define (c-worker-bracket-state old lines version base-version changes kind)
  (cond
    [(and old (equal? (c-color-worker-entry-version old) version))
     (c-color-worker-entry-bracket-state old)]
    [(and (eq? kind 'edit)
          old
          (equal? (c-color-worker-entry-version old) base-version))
     (define-values (bs _dirty)
       (generic-bracket-edit*/lines (c-color-worker-entry-bracket-state old)
                                    lines
                                    (changes->line-edits changes)))
     bs]
    [else (generic-bracket-open-lines lines)]))

(define (c-color-worker-job! target lines version base-version changes focus kind)
  (define buffer (face-target-buffer target))
  (define old (hash-ref c-color-worker-cache buffer #f))
  (define cs (c-worker-color-state old lines version base-version changes kind))
  (define bstate (c-worker-bracket-state old lines version base-version
                                         changes kind))
  (define-values (match-roles bpos pairs-version pairs)
    (bracket-match-info bstate
                        (and old (c-color-worker-entry-bracket-pairs-version old))
                        (and old (c-color-worker-entry-bracket-pairs old))
                        lines version focus))
  (define face-track (color-state->face-track cs bstate match-roles))
  (face-target-set-face-lines! target face-track)
  (hash-set! c-color-worker-cache buffer
             (c-color-worker-entry version cs bstate
                                   (and bpos pairs-version)
                                   (and bpos pairs))))

;;; ════════════════ changes hook ════════════════

(define (changes-color ctx ps)
  (define ed (change-context-editor ctx))
  (define state (change-context-state ctx))
  (define did (change-context-doc-id ctx))
  (define base-version (change-context-base-version ctx))
  (define version (change-context-version ctx))
  (define changes (change-context-changes ctx))
  (define lines (editor-doc-lines ed did))
  (cond
    [(or (not (eq? (editor-doc-kind ed did) 'user))
         (not (c-doc? state did lines)))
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
                        (c-color-worker-job! target lines version base-version
                                             changes focus 'edit)))
        (values ctx (hash-set ps did (c-color-request version focus)) '() #t)])]
    [else
     (define old (hash-ref ps did #f))
     (define line-edits (changes->line-edits changes))
     (define incremental? (and old (equal? (c-color-entry-version old) base-version)))
     (define-values (cs dirty-color)
       (if incremental?
           (c-color-edit*/lines (c-color-entry-color-state old) lines line-edits)
           (values (c-color-open-lines lines) 'all)))
     (define-values (bstate dirty-bracket)
       (if incremental?
           (generic-bracket-edit*/lines (c-color-entry-bracket-state old)
                                        lines line-edits)
           (values (generic-bracket-open-lines lines) 'all)))
     (define dirty (merge-dirty dirty-color dirty-bracket))
     (define focus (doc-focus-info ed state did))
     (define-values (match-roles bpos pairs-version pairs)
       (bracket-match-info bstate
                           (and old (c-color-entry-bracket-pairs-version old))
                           (and old (c-color-entry-bracket-pairs old))
                           lines version focus))
     (define entry (c-color-entry version cs bstate
                                  (and bpos pairs-version)
                                  (and bpos pairs)))
     (define vids (or (editor-view-ids-for-doc ed did) '()))
     (cond
       [(eq? dirty 'all)
        (write-full-track! ed did version vids cs bstate match-roles)]
       [(pair? dirty)
        (write-dirty-lines! ed did version vids cs bstate dirty match-roles)]
       [else (void)])
     (values ctx (hash-set ps did entry) '() #t)]))

;;; ════════════════ sync ════════════════

(define (sync-colors ed state ps)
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
                (not (c-doc? state did lines)))
            (hash-remove ps did)]
           [else
            (define focus (doc-focus-info ed state did))
            (define req (hash-ref ps did #f))
            (cond
              [(and (c-color-request? req)
                    (equal? (c-color-request-version req) version)
                    (equal? (c-color-request-focus req) focus))
               ps]
              [else
               (define buffer (face-target-buffer target))
               (face-submit! buffer
                             (λ ()
                               (c-color-worker-job! target lines version #f
                                                    '() focus 'sync)))
               (hash-set ps did (c-color-request version focus))])])))
     (values state ps*)]
    [else
     (define old-cache (if (hash? ps) ps empty-c-color-cache))
     (define (sync-doc cache did)
       (define lines (editor-doc-lines ed did))
       (define version (editor-doc-version ed did))
       (define vids (or (editor-view-ids-for-doc ed did) '()))
       (cond
         [(or (not lines) (not version) (null? vids)) cache]
         [(not (c-doc? state did lines)) cache]
         [else
          (define cached (hash-ref old-cache did #f))
          (define entry0
            (if (and cached (equal? (c-color-entry-version cached) version))
                cached
                (let ([cs (c-color-open-lines lines)])
                  (c-color-entry version cs (generic-bracket-open-lines lines)
                                 #f #f))))
          (define cs (c-color-entry-color-state entry0))
          (define bstate (c-color-entry-bracket-state entry0))
          (define focus (doc-focus-info ed state did))
          (define-values (match-roles bpos pairs-version pairs)
            (bracket-match-info bstate
                                (c-color-entry-bracket-pairs-version entry0)
                                (c-color-entry-bracket-pairs entry0)
                                lines version focus))
          (define entry
            (if bpos
                (c-color-entry version cs bstate pairs-version pairs)
                entry0))
          (write-full-track! ed did version vids cs bstate match-roles)
          (hash-set cache did entry)]))
     (define new-cache
       (for/fold ([cache (hash)]) ([did (in-list (editor-user-doc-ids ed))])
         (sync-doc cache did)))
     (values state new-cache)]))

(define c-color-plugin
  (make-plugin
   #:id 'c-color
   #:state empty-c-color-cache
   #:hooks
   (list
    (make-hook #:owner 'c-color
               #:id 'c-incremental-color
               #:operation 'changes
               #:phase 'derive
               #:fn changes-color))
   #:sync sync-colors))
