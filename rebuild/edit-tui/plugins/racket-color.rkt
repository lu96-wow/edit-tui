#lang racket

;;; rebuild/edit-tui/plugins/racket-color.rkt —— Racket 语法 / 同词 / 括号着色（纯）
;;;
;;; 一个 writer 按固定顺序合成 bracket → word → syntax，整轨写回并通过
;;; base-version CAS 校验；光标所在 symbol 抑制 word-color，光标括号高亮配对。
;;; state : hash doc-id -> (list version focus)。

(require (except-in racket/list range)
         racket/string
         "../api/value.rkt"
         "../api/plugin.rkt"
         "../api/query.rkt"
         "../api/doc.rkt"
         "../lang/racket/color/color.rkt"
         (only-in "../lang/racket/color/bracket.rkt" bracket-pair-map)
         (only-in "../lang/shared/bracket.rkt" generic-bracket-position-at-focus)
         (prefix-in cc: "color-common.rkt"))

(provide racket-color-plugin)

(define (racket-doc? world did)
  (or (eq? (q-doc-mode world did) 'racket)
      (let ([lines (q-doc-lines world did)])
        (and (pair? lines)
             (regexp-match? #rx"^[ \t]*#lang[ \t]+racket" (car lines))))))

(define (state-entry ps did)
  (if (hash? ps) (hash-ref ps did #f) #f))

(define (entry-current? e version focus)
  (and (pair? e)
       (equal? (car e) version)
       (equal? (cdr e) focus)))

(define (apply-color world ps did)
  (define doc (q-doc world did))
  (define version (and doc (doc-version doc)))
  (define focus (and doc (cc:doc-focus-info world did)))
  (cond
    [(or (not doc) (not (eq? (doc-role doc) 'user)) (not (racket-doc? world did)))
     (values world (if (hash? ps) ps (hash)) '())]
    [(entry-current? (state-entry (if (hash? ps) ps (hash)) did) version focus)
     (values world (if (hash? ps) ps (hash)) '())]
    [else
     (define lines (doc-lines doc))
     (define cs (color-open-lines lines))
     (define syntax (color-state-syntax-roles cs))
     (define word (color-state-word-roles cs))
     (define bracket (color-state-bracket-roles cs))
     (define suppress (cc:focus-suppress word focus))
     (define match-roles
       (and focus
            (let ([bpos (generic-bracket-position-at-focus bracket focus)])
              (and bpos
                   (cc:bracket-match-roles bracket focus
                                           (bracket-pair-map (string-join lines "\n")))))))
     (define track (cc:faces-track syntax word bracket suppress match-roles))
     (define w*
       (for/fold ([w world]) ([vid (in-list (or (q-view-ids-for-doc world did) '()))])
         (define-values (w1 _accepted?)
           (world-set-view-face-track! w vid track
                                       #:base-version version
                                       #:key (list 'racket-color did version focus match-roles)))
         w1))
     (values w* (hash-set (if (hash? ps) ps (hash)) did (cons version focus)) '())]))

(define (sync-color caps world ps)
  (define vid (q-focus-view-id world))
  (define did (and vid (q-view-doc-id world vid)))
  (if did
      (apply-color world ps did)
      (values world (if (hash? ps) ps (hash)) '())))

(define (changes-color caps world ctx ps)
  (apply-color world ps (change-context-doc-id ctx)))

(define racket-color-plugin
  (make-plugin
   #:id 'racket-color
   #:state (hash)
   #:hooks
   (list (make-hook #:owner 'racket-color #:id 'incremental-color
                    #:operation 'changes #:phase 'derive #:priority 1
                    #:fn changes-color))
   #:sync sync-color))
