#lang racket

;;; rebuild/edit-tui/plugins/c-color.rkt —— C 语法着色（纯语言层）

(require (except-in racket/list range)
         "../api/value.rkt"
         "../api/plugin.rkt"
         "../api/query.rkt"
         "../api/doc.rkt"
         "../lang/c/color/color.rkt")

(provide c-color-plugin)

(define (role-at vec i)
  (and vec (< i (vector-length vec)) (vector-ref vec i)))

(define (state->face-track cs lines)
  (define syn (list->vector (c-color-syntax-roles cs)))
  (for/list ([line (in-list lines)] [i (in-naturals)])
    (define n (string-length line))
    (define sv (and (< i (vector-length syn)) (vector-ref syn i)))
    (for/vector ([j (in-range n)])
      (define r (role-at sv j))
      (and r (face r #f '())))))

(define (c-doc? world did)
  (eq? (q-doc-mode world did) 'c))

(define (apply-color world ps did)
  (define doc (q-doc world did))
  (define version (and doc (doc-version doc)))
  (cond
    [(or (not doc) (not (eq? (doc-role doc) 'user)) (not (c-doc? world did)))
     (values world (if (hash? ps) ps (hash)) '())]
    [(equal? (hash-ref (if (hash? ps) ps (hash)) did #f) version)
     (values world (if (hash? ps) ps (hash)) '())]
    [else
     (define lines (doc-lines doc))
     (define cs (c-color-open-lines lines))
     (define track (state->face-track cs lines))
     (define w*
       (for/fold ([w world]) ([vid (in-list (or (q-view-ids-for-doc world did) '()))])
         (define-values (w1 accepted?)
           (world-set-view-face-track! w vid track
                                       #:base-version version
                                       #:key (list 'c-color did version)))
         w1))
     (values w* (hash-set (if (hash? ps) ps (hash)) did version) '())]))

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
