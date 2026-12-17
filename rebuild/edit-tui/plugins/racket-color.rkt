#lang racket

;;; rebuild/edit-tui/plugins/racket-color.rkt —— Racket 语法着色（纯语言层）
;;;
;;; face 计算是纯函数：lang/racket/color -> face track；写回通过
;;; world-set-view-face-track!（base-version CAS）。state 只记录已着色 version。

(require (except-in racket/list range)
         racket/string
         "../api/value.rkt"
         "../api/plugin.rkt"
         "../api/query.rkt"
         "../api/doc.rkt"
         "../lang/racket/color/color.rkt"
         "../lang/shared/bracket.rkt")

(provide racket-color-plugin)

(define (role->face role)
  (and role (face role #f '())))

(define (role-at vec i)
  (and vec (< i (vector-length vec)) (vector-ref vec i)))

(define (combine-roles syn word br)
  (cond
    [(or syn word br)
     (face (or syn word br) #f '())]
    [else #f]))

(define (state->face-track cs lines)
  (define syn (color-state-syntax-roles cs))
  (define wr (color-state-word-roles cs))
  (define br (color-state-bracket-roles cs))
  (for/list ([line (in-list lines)] [i (in-naturals)])
    (define n (string-length line))
    (define sv (and (< i (vector-length syn)) (vector-ref syn i)))
    (define wv (and (< i (vector-length wr)) (vector-ref wr i)))
    (define bv (and (< i (vector-length br)) (vector-ref br i)))
    (for/vector ([j (in-range n)])
      (combine-roles (role-at sv j) (role-at wv j) (role-at bv j)))))

(define (racket-doc? world did)
  (or (eq? (q-doc-mode world did) 'racket)
      (let ([lines (q-doc-lines world did)])
        (and (pair? lines)
             (regexp-match? #rx"^#lang[ \t]+racket" (car lines))))))

(define (apply-color world ps did)
  (define doc (q-doc world did))
  (define version (and doc (doc-version doc)))
  (cond
    [(or (not doc) (not (eq? (doc-role doc) 'user)) (not (racket-doc? world did)))
     (values world (if (hash? ps) ps (hash)) '())]
    [(equal? (hash-ref (if (hash? ps) ps (hash)) did #f) version)
     (values world (if (hash? ps) ps (hash)) '())]
    [else
     (define lines (doc-lines doc))
     (define cs (color-open-lines lines))
     (define track (state->face-track cs lines))
     (define w*
       (for/fold ([w world]) ([vid (in-list (or (q-view-ids-for-doc world did) '()))])
         (define-values (w1 accepted?)
           (world-set-view-face-track! w vid track
                                       #:base-version version
                                       #:key (list 'racket-color did version)))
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

(define racket-color-plugin
  (make-plugin
   #:id 'racket-color
   #:state (hash)
   #:hooks
   (list (make-hook #:owner 'racket-color #:id 'incremental-color
                    #:operation 'changes #:phase 'derive #:priority 1
                    #:fn changes-color))
   #:sync sync-color))
