#lang racket

;;; rebuild/edit-tui/plugins/bracket-color.rkt —— text mode 通用括号着色（纯）
;;;
;;; 只处理 text mode（或没有 mode）的 user doc；Racket / C 分别由各自 color 插件
;;; 内部合成括号 face，避免两个 writer 互相覆盖整轨。
;;; state : hash doc-id -> (list version focus)。

(require (except-in racket/list range)
         "../api/value.rkt"
         "../api/plugin.rkt"
         "../api/query.rkt"
         "../api/doc.rkt"
         (only-in "../lang/shared/bracket.rkt"
                  generic-bracket-open-lines
                  generic-bracket-state-bracket-roles
                  generic-bracket-position-at-focus
                  generic-bracket-pair-map/lines)
         (prefix-in cc: "color-common.rkt"))

(provide bracket-color-plugin)

(define (text-doc? world did)
  (let ([mode (q-doc-mode world did)])
    (or (eq? mode 'text) (not mode))))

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
    [(or (not doc) (not (eq? (doc-role doc) 'user)) (not (text-doc? world did)))
     (values world (if (hash? ps) ps (hash)) '())]
    [(entry-current? (state-entry (if (hash? ps) ps (hash)) did) version focus)
     (values world (if (hash? ps) ps (hash)) '())]
    [else
     (define lines (doc-lines doc))
     (define bstate (generic-bracket-open-lines lines))
     (define bracket (generic-bracket-state-bracket-roles bstate))
     (define match-roles
       (and focus
            (let ([bpos (generic-bracket-position-at-focus bracket focus)])
              (and bpos
                   (cc:bracket-match-roles bracket focus
                                           (generic-bracket-pair-map/lines lines))))))
     (define track (cc:faces-track #f #f bracket #f match-roles))
     (define w*
       (for/fold ([w world]) ([vid (in-list (or (q-view-ids-for-doc world did) '()))])
         (define-values (w1 _accepted?)
           (world-set-view-face-track! w vid track
                                       #:base-version version
                                       #:key (list 'bracket-color did version focus match-roles)))
         w1))
     (values w* (hash-set (if (hash? ps) ps (hash)) did (cons version focus)) '())]))

(define (sync-color caps world ps)
  (define vid (q-focus-view-id world))
  (define did (and vid (q-view-doc-id world vid)))
  (if did
      (apply-color world (if (hash? ps) ps (hash)) did)
      (values world (if (hash? ps) ps (hash)) '())))

(define (changes-color caps world ctx ps)
  (define did (change-context-doc-id ctx))
  (apply-color world (if (hash? ps) ps (hash)) did))

(define bracket-color-plugin
  (make-plugin
   #:id 'bracket-color
   #:state (hash)
   #:hooks
   (list (make-hook #:owner 'bracket-color #:id 'incremental-bracket-color
                    #:operation 'changes #:phase 'derive #:priority 10
                    #:fn changes-color))
   #:sync sync-color))
