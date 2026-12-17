#lang racket

;;; rebuild/edit-tui/plugins/bilingual.rkt —— 源 user doc ↔ derived mirror（纯演示）
;;;
;;; 插件拥有 derived doc / view：
;;;   M-l 打开 / 关闭 pair；
;;;   changes hook 将 source lines/faces 纯投影到 mirror derived doc；
;;;   mirror 是 read-only derived doc，无 resource / history。

(require (except-in racket/list range)
         racket/string
         "../api/value.rkt"
         "../api/plugin.rkt"
         "../api/query.rkt"
         "../api/layout.rkt"
         "../api/doc.rkt"
         "../api/session.rkt")

(provide make-bilingual-plugin)

;; state = (bilingual-state ((source-did mirror-did mirror-vid) ...))
(define (bstate pairs) (list 'bilingual-state pairs))
(define (bstate? x) (and (list? x) (= (length x) 2) (eq? (car x) 'bilingual-state)))
(define (b-pairs ps) (if (bstate? ps) (cadr ps) '()))

(define (pair-by-source ps did)
  (for/first ([p (in-list (b-pairs ps))] #:when (equal? (car p) did)) p))
(define (pair-by-mirror ps did)
  (for/first ([p (in-list (b-pairs ps))] #:when (equal? (cadr p) did)) p))

(define (source-view world did)
  (or (for/first ([vid (in-list (q-view-ids-for-doc world did))]
                  #:when (equal? (q-view-doc-id world vid) did))
        vid)
      #f))

(define (project-pair world ps pair)
  ;; -> (values world' effects)
  (define-values (did mdid mvid) (apply values pair))
  (define src-doc (q-doc world did))
  (define mir-doc (q-doc world mdid))
  (cond
    [(or (not src-doc) (not mir-doc)) (values world '())]
    [else
     (define lines (doc-lines src-doc))
     (define faces (doc-faces src-doc))
     (define base-ver (doc-version mir-doc))
     (define-values (w1 accepted?)
       (world-set-derived-view-projection! world (caddr pair) lines faces
                                           #:base-version base-ver))
     (values w1 '())]))

(define (close-pair world ps p)
  (define mvid (caddr p))
  (define src-did (car p))
  (define w1 (world-detach-view! world mvid))
  (define w2 (world-remove-view! w1 mvid))
  (define w3 (world-remove-doc! w2 (cadr p)))
  (define ps* (bstate (remove p (b-pairs ps))))
  (values (flash-world w3 "bilingual pair closed") ps* '()))

(define (toggle-pair caps world ps)
  (define vid (q-focus-view-id world))
  (define did (and vid (q-view-doc-id world vid)))
  (define doc (and did (q-doc world did)))
  (cond
    [(not did) (values (flash-world world "bilingual: no focus") ps '())]
    [(pair-by-source ps did) => (lambda (p) (close-pair world ps p))]
    [(pair-by-mirror ps did) => (lambda (p) (close-pair world ps p))]
    [(or (not vid) (not doc) (not (eq? (doc-role doc) 'user)))
     (values (flash-world world "bilingual: focus is not a user document") ps '())]
    [else
     (define lines (doc-lines doc))
     (define faces (doc-faces doc))
     (define-values (w1 mdid mvid)
       (world-create-derived-doc! world 'bilingual did 'read-only
                                  (string-append "*bilingual:" (doc-name doc) "*")
                                  (doc-text doc)))
     (define ps* (bstate (cons (list did mdid mvid) (b-pairs ps))))
     (define-values (w2 accepted?)
       (world-set-derived-view-projection! w1 mvid lines faces))
     (define-values (w3 attached?) (world-attach-view-in-new-split! w2 vid mvid 'right))
     (define w4
       (if attached?
           w3
           (let-values ([(w4a a2) (world-attach-view-as-tab! w2 vid mvid)]) w4a)))
     (values (flash-world w4 "bilingual pair opened") ps* '())]))

(define (changes-bilingual caps world ctx ps)
  (define did (change-context-doc-id ctx))
  (cond
    [(not (bstate? ps)) (values world ps '())]
    [else
     (define pair (pair-by-source ps did))
     (cond
       [(not pair) (values world ps '())]
       [else
        (define-values (w1 fx) (project-pair world ps pair))
        (values w1 ps fx)])]))

(define (make-bilingual-plugin)
  (make-plugin
   #:id 'bilingual
   #:state (bstate '())
   #:commands
   (list
    (command-group
     'global
     (keys
      [(key 'l 'alt)
       (make-guarded-command
        #:when (lambda (caps world ps) (eq? (q-focus-pane-kind world) 'editor))
        #:run (lambda (caps world ps) (toggle-pair caps world ps)))])))
   #:hooks
   (list (make-hook #:owner 'bilingual #:id 'mirror-sync
                    #:operation 'changes #:phase 'derive #:priority 60
                    #:fn changes-bilingual))))
