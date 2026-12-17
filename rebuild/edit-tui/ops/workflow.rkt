#lang racket

;;; rebuild/edit-tui/ops/workflow.rkt —— 纯 host 流程（open/save/close/quit/prompt）
;;;
;;; IO 只产出 effect；结果以 (io-result req-id ok data) 事件回来，按 pending-op
;;; 描述符继续。world/session 中不保存闭包续体。

(require (except-in racket/list range)
         racket/path
         racket/string
         "../core/api.rkt"
         "../core/pane/api.rkt"
         "../core/layout/api.rkt"
         "../model/query.rkt"
         "../model/doc.rkt"
         "../model/view.rkt"
         "../model/store.rkt"
         "../model/resource.rkt"
         "../model/mode.rkt"
         "../model/session.rkt"
         "../model/frame.rkt"
         "../model/world.rkt"
         "../model/text.rkt"
         "../model/world.rkt"
         "layout.rkt"
         "session.rkt"
         "surface.rkt")

(provide effect
         action
         open-file!
         focus-resource!
         close-resource!
         close-buffer-command!
         save-command!
         request-quit!
         handle-io-result!
         handle-input-submit!
         record-io-error!)

(define (effect kind . args) (cons 'effect (cons kind args)))
(define (action kind . args) (cons 'action (cons kind args)))

(define (flash w text)
  (world-with-session w (session-with-flash (world-session w) text)))

(define (record-error! w source owner context msg)
  (world-with-session
   w (session-with-flash
      (session-add-error (world-session w) 'error source owner context msg)
      msg)))

(define (record-io-error! w context msg) (record-error! w 'io #f context msg))

(define (view-ids-of-resource w r)
  (or (store-view-ids-for-doc (world-store w) (resource-doc-id r)) '()))

(define (focus-resource! w r)
  ;; -> (values world effects)
  (define vids (view-ids-of-resource w r))
  (cond
    [(null? vids) (values (record-error! w 'open #f (list 'no-view) "open: resource has no view") '())]
    [else
     (define attached
       (for/first ([vid (in-list vids)]
                   #:when (frame-view-location (world-frame w) vid))
         vid))
     (cond
       [attached
        (define-values (w* fx ok?)
          (world-focus-view-if-attached! w attached))
        (if ok?
            (values w* fx)
            (values (placement-start w* attached) (append fx '())))]
       [else (values (placement-start w (car vids)) '())])]))

(define (open-file! caps w path)
  ;; -> (values world effects)
  (define path* (resource-normalize-path path))
  (define existing (resources-find-path (world-resources w) path*))
  (cond
    [existing (focus-resource! w existing)]
    [else
     (define-values (req sess*) (session-alloc-req-id (world-session w)))
     (define w1 (world-with-session
                 w (session-with-pending-ops sess*
                                             (hash-set (session-pending-ops sess*)
                                                       req (list 'open path*)))))
     (values w1 (list (effect 'fs/read req path*)))]))

(define (close-resource! caps w rid)
  (define r (resources-find-id (world-resources w) rid))
  (cond
    [(not r) (values w '())]
    [else
     (define did (resource-doc-id r))
     (define vids (view-ids-of-resource w r))
     (define w1 (for/fold ([x w]) ([vid (in-list vids)])
                  (world-detach-view! x vid)))
     ;; 若 placement 正在挂载这个 doc 的 view，也取消
     (define w2
       (cond
         [(and (placement-active? w1)
               (memv (placement-view-id w1) vids))
          (world-with-session w1 (session-with-modal (world-session w1) #f))]
         [else w1]))
     (define st* (store-remove-doc (world-store w2) did))
     (define rs* (resources-remove (world-resources w2) rid))
     (define w3 (world-with-resources (world-with-store w2 st*) rs*))
     (values (flash w3 (format "closed: ~a" (or (resource-path r) (resource-name r))))
             '())]))

(define (focus-resource-id w)
  (define vid (q-focus-view-id w))
  (define did (and vid (q-view-doc-id w vid)))
  (and did (q-resource-for-doc w did)))

(define (close-buffer-command! caps w)
  (define r (focus-resource-id w))
  (cond
    [(not r) (values (flash w "close: no resource") '())]
    [else (close-resource! caps w (resource-id r))]))

(define (dirty-resources w)
  (for/list ([r (in-list (resources-list (world-resources w)))]
             #:when (resource-dirty? r (q-doc-version w (resource-doc-id r))))
    r))

(define (resource-label r) (or (resource-path r) (resource-name r)))

(define (request-save-effect! w r path)
  (define path* (resource-normalize-path path))
  (define text (or (q-doc-text w (resource-doc-id r)) ""))
  (define-values (req sess*) (session-alloc-req-id (world-session w)))
  (define w1 (world-with-session
              w (session-with-pending-ops sess*
                                          (hash-set (session-pending-ops sess*)
                                                    req (list 'save (resource-id r) path* text)))))
  (values w1 (list (effect 'fs/write req path* text))))

(define (save-command! caps w)
  (define r (focus-resource-id w))
  (cond
    [(not r) (values (flash w "save: no resource") '())]
    [(resource-path r)
     (values (input-open w 'save-confirm
                         (format "Save ~a? (y/n) " (resource-label r))
                         (list 'save (resource-id r)))
             '())]
    [else
     (values (input-open w 'save-path "Save as: " (list 'save (resource-id r)))
             '())]))

(define (request-quit! caps w save-session?)
  (define w1 (world-with-session w (session-with-save-session (world-session w) save-session?)))
  (define dirty (dirty-resources w1))
  (cond
    [(null? dirty)
     (values (world-with-session w1 (session-with-quit (world-session w1) #t)) '())]
    [else
     (define r (car dirty))
     (values (input-open w1 'quit-confirm
                         (format "Save ~a? (y/n/all/nall) " (resource-label r))
                         (list 'quit (map resource-id dirty)))
             '())]))

(define (remove-pending-op w req)
  (define sess (world-session w))
  (define ops (session-pending-ops sess))
  (define op (hash-ref ops req #f))
  (values op (world-with-session w (session-with-pending-ops sess (hash-remove ops req)))))

(define (handle-io-result! caps w req ok? data)
  (define-values (op w1) (remove-pending-op w req))
  (cond
    [(not op) (values w1 '())]
    [else
     (case (car op)
       [(open)
        (define path (cadr op))
        (cond
          [ok?
           (define text (if (string? data) data (format "~a" data)))
           (define st (world-store w1))
           (define-values (did st1) (store-alloc-doc-id st))
           (define name (let ([n (file-name-from-path path)])
                          (if n (path->string n) path)))
           (define mode (doc-mode-for path text))
           (define d0 (make-doc did 'user name text))
           (define-values (st2 d1) (store-add-doc st1 did d0))
           (define-values (vid st3) (store-alloc-view-id st2))
           (define v0 (make-view vid did))
           (define-values (st4 v1) (store-add-view st3 vid v0))
           (define r (make-resource did did path name mode (doc-version d1)))
           (define rs* (resources-add (world-resources w1) r))
           (define w2 (world-with-store (world-with-resources w1 rs*) st4))
           (values (placement-start w2 vid) '())]
          [else
           (values (record-io-error! w1 (list 'open path)
                                     (format "open failed: ~a: ~a" path data))
                   '())])]
       [(save)
        (define rid (cadr op)) (define path (caddr op)) (define text (cadddr op))
        (cond
          [ok?
           (define r (resources-find-id (world-resources w1) rid))
           (cond
             [(not r) (values w1 '())]
             [else
              (define name (let ([n (file-name-from-path path)])
                             (if n (path->string n) path)))
              (define mode (doc-mode-for path text))
              (define rs* (resources-set-path (world-resources w1) rid path name mode))
              (define rs** (resources-set-saved-version rs* rid
                                                        (q-doc-version w1 (resource-doc-id r))))
              (define w2 (world-with-resources w1 rs**))
              (values (flash w2 (format "saved: ~a" path)) '())])]
          [else
           (values (record-io-error! w1 (list 'save path)
                                     (format "save failed: ~a: ~a" path data))
                   '())])]
       [else (values w1 '())])]))

(define (ident-char? c)
  (or (char-alphabetic? c) (char-numeric? c) (char=? c #\_) (char=? c #\-)))

(define (replace-all-string text src dst mode)
  ;; -> (values text' count)
  (cond
    [(string=? src "") (values text 0)]
    [else
     (define n (string-length text))
     (define m (string-length src))
     (define dst-len (string-length dst))
     (let loop ([i 0] [acc '()] [count 0])
       (cond
         [(> (+ i m) n) (values (apply string-append (reverse (cons (substring text i n) acc))) count)]
         [(string=? (substring text i (+ i m)) src)
          (define full-ok?
            (or (eq? mode 'substring)
                (and (or (= i 0) (not (ident-char? (string-ref text (sub1 i)))))
                     (or (= (+ i m) n) (not (ident-char? (string-ref text (+ i m))))))))
          (if full-ok?
              (loop (+ i m) (cons dst acc) (add1 count))
              (loop (add1 i) (cons (substring text i (add1 i)) acc) count))]
         [else (loop (add1 i) (cons (substring text i (add1 i)) acc) count)]))]))

(define (handle-input-submit! caps w)
  (define seed (q-input-seed w))
  (define kind (and seed (input-state-kind seed)))
  (define text (or (and seed (input-state-text seed)) ""))
  (define context (and seed (input-state-context seed)))
  (case kind
    [(find) (find-submit! caps (input-close w) context text)]
    [(replace)
     (define vid (cadr context))
     (define mode (caddr context))
     (define r (and vid (q-view-primary-range w vid)))
     (define src (and r vid (q-view-range-text w vid r)))
     (define whole (and vid (q-view-text w vid)))
     (cond
       [(or (not vid) (not whole) (not src) (string=? src ""))
        (values (flash (input-close w) "replace: no selected source") '())]
       [else
        (define-values (new-text count) (replace-all-string whole src text mode))
        (define-values (w1 fx)
          (surface-replace-text! caps (input-close w) vid new-text))
        (values (flash w1 (format "replaced ~a" count)) fx)])]
    [(save-path)
     (define rid (if (eq? (car context) 'save) (cadr context) context))
     (define r (resources-find-id (world-resources w) rid))
     (cond
       [(or (not r) (string=? (string-trim text) ""))
        (values (flash w "path required") '())]
       [else
        (define base (input-close w))
        (request-save-effect! base r text)])]
    [(save-confirm)
     (define v (string-downcase (string-trim text)))
     (cond
       [(not (member v '("y" "n"))) (values (flash w "answer: y / n") '())]
       [(string=? v "n") (values (input-close w) '())]
       [else
        (define rid (cadr context))
        (define r (resources-find-id (world-resources w) rid))
        (cond
          [(not r) (values (input-close w) '())]
          [(not (resource-path r))
           (values (input-open w 'save-path "Save as: " (list 'save rid)) '())]
          [else
           (define base (input-close w))
           (request-save-effect! base r (resource-path r))])])]
    [(quit-confirm)
     (define v (string-downcase (string-trim text)))
     (define ids (cadr context))
     (cond
       [(not (member v '("y" "n" "all" "nall")))
        (values (flash w "answer: y / n / all / nall") '())]
       [(string=? v "nall")
        (values (world-with-session (input-close w)
                                    (session-with-quit (world-session (input-close w)) #t))
                '())]
       [(string=? v "n")
        ;; 跳过当前 dirty resource，没有其它 dirty 就退出
        (define rest (cdr ids))
        (define base (input-close w))
        (define dirty (dirty-resources base))
        (if (null? rest)
            (values (world-with-session base (session-with-quit (world-session base) #t)) '())
            (let ([r (resources-find-id (world-resources base) (car rest))])
              (if r
                  (values (input-open base 'quit-confirm
                                      (format "Save ~a? (y/n/all/nall) " (resource-label r))
                                      (list 'quit rest))
                          '())
                  (values (world-with-session base (session-with-quit (world-session base) #t)) '()))))]
       [else
        (define base (input-close w))
        (define rid (car ids))
        (define r (resources-find-id (world-resources base) rid))
        (cond
          [(not r)
           (values (world-with-session base (session-with-quit (world-session base) #t)) '())]
          [(resource-path r)
           (define-values (w* fx) (request-save-effect! base r (resource-path r)))
           ;; 保存完成后暂不自动 quit；这里保留 effect 即可（后续可加 pending op quit）
           (values w* fx)]
          [else (values (input-open base 'save-path "Save as: " (list 'save rid)) '())])])]
    [else (values (flash w (format "input submit: ~a" kind)) '())]))
