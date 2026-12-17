#lang racket

;;; rebuild/edit-tui/plugins/c-color.rkt —— C 语法 + 通用括号着色（纯）
;;;
;;; state : hash doc-id -> (list version focus)。

(require (except-in racket/list range)
         "../api/value.rkt"
         "../api/plugin.rkt"
         "../api/query.rkt"
         "../api/doc.rkt"
         "../lang/c/color/color.rkt"
         (only-in "../lang/shared/bracket.rkt"
                  generic-bracket-open-lines
                  generic-bracket-state-bracket-roles
                  generic-bracket-position-at-focus
                  generic-bracket-pair-map/lines)
         (prefix-in cc: "color-common.rkt"))

(provide c-color-plugin)

(define (c-doc? world did)
  (eq? (q-doc-mode world did) 'c))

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
    [(or (not doc) (not (eq? (doc-role doc) 'user)) (not (c-doc? world did)))
     (values world (if (hash? ps) ps (hash)) '())]
    [(entry-current? (state-entry (if (hash? ps) ps (hash)) did) version focus)
     (values world (if (hash? ps) ps (hash)) '())]
    [else
     (define lines (doc-lines doc))
     (define cs (c-color-open-lines lines))
     (define syntax (list->vector (c-color-syntax-roles cs)))
     (define bstate (generic-bracket-open-lines lines))
     (define bracket (generic-bracket-state-bracket-roles bstate))
     (define match-roles
       (and focus
            (let ([bpos (generic-bracket-position-at-focus bracket focus)])
              (and bpos
                   (cc:bracket-match-roles bracket focus
                                           (generic-bracket-pair-map/lines lines))))))
     (define track (cc:faces-track syntax #f bracket #f match-roles))
     (define w*
       (for/fold ([w world]) ([vid (in-list (or (q-view-ids-for-doc world did) '()))])
         (define-values (w1 _accepted?)
           (world-set-view-face-track! w vid track
                                       #:base-version version
                                       #:key (list 'c-color did version focus match-roles)))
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

(define c-color-plugin
  (make-plugin
   #:id 'c-color
   #:state (hash)
   #:hooks
   (list (make-hook #:owner 'c-color #:id 'c-incremental-color
                    #:operation 'changes #:phase 'derive #:priority 2
                    #:fn changes-color))
   #:sync sync-color))
