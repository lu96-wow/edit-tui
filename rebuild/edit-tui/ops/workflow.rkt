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
         request-close-resource!
         close-buffer-command!
         save-command!
         replace-open-prompt!
         request-quit!
         continue-quit!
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

(define (cleanup-derived-for-source! caps w src-did)
  (define derived
    (for/list ([d (in-list (q-doc-ids w))]
               #:when (and (eq? (q-doc-role w d) 'derived)
                           (equal? (q-doc-source w d) src-did)))
      d))
  (for/fold ([w w]) ([mdid (in-list derived)])
    (define l (q-layout w))
    (define vids (q-view-ids-for-doc w mdid))
    (define panes
      (for/list ([vid (in-list vids)]
                 #:do [(define pid (and l (layout-pane-for-view l vid)))]
                 #:when pid)
        pid))
    (define w1 (for/fold ([x w]) ([vid (in-list vids)])
                 (world-detach-view! x vid)))
    (define w2 (world-with-store w1 (store-remove-doc (world-store w1) mdid)))
    (define w3 w2)
    (for/fold ([x w3]) ([pid (in-list (remove-duplicates panes))])
      (define l* (q-layout x))
      (define pane (and l* (layout-pane l* pid)))
      (define editors (q-visible-editor-panes x))
      (cond
        [(or (not pane) (not (null? (pane-views pane))) (<= (length editors) 1)) x]
        [else
         (define-values (l** ok?)
           (layout-pane-remove l* pid #:config (q-layout-config x)))
         (if ok?
             (world-with-frame x (frame-set-layout (world-frame x) l**))
             x)]))))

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
     (define w2a (cleanup-derived-for-source! caps w2 did))
     (define st* (store-remove-doc (world-store w2a) did))
     (define rs* (resources-remove (world-resources w2a) rid))
     (define w3 (world-with-resources (world-with-store w2a st*) rs*))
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

(define (live-dirty-ids w ids)
  (for/list ([rid (in-list ids)]
             #:when
             (let ([r (resources-find-id (world-resources w) rid)])
               (and r
                    (resource-dirty? r (q-doc-version w (resource-doc-id r))))))
    rid))

(define (resource-label r) (or (resource-path r) (resource-name r)))

;; continuation 是纯 S-expr：
;;   #f
;;   (quit-continue rest-ids mode)   ; mode = ask | all
;;   (close-after-save rid)
(define (request-save-effect! w r path [continuation #f])
  (define path* (resource-normalize-path path))
  (define text (or (q-doc-text w (resource-doc-id r)) ""))
  (define-values (req sess*) (session-alloc-req-id (world-session w)))
  (define w1 (world-with-session
              w (session-with-pending-ops sess*
                                          (hash-set (session-pending-ops sess*)
                                                    req (list 'save (resource-id r)
                                                              path* text continuation)))))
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

(define (quit-now w)
  (values (world-with-session w (session-with-quit (world-session w) #t)) '()))

;; ids 是待处理的 dirty resource 顺序表；mode='all 时不再逐个确认。
(define (continue-quit! caps w ids mode)
  (define live (live-dirty-ids w ids))
  (cond
    [(null? live) (quit-now w)]
    [(eq? mode 'all)
     (define rid (car live))
     (define rest (cdr live))
     (define r (resources-find-id (world-resources w) rid))
     (cond
       [(not r) (continue-quit! caps w rest mode)]
       [(resource-path r)
        (request-save-effect! w r (resource-path r)
                              (list 'quit-continue rest mode))]
       [else
        (values (input-open w 'save-path "Save as: "
                            (list 'save rid (list 'quit-continue rest mode)))
                '())])]
    [else
     (define rid (car live))
     (define r (resources-find-id (world-resources w) rid))
     (values (input-open w 'quit-confirm
                         (format "Save ~a? (y/n/all/nall) " (resource-label r))
                         (list 'quit live mode))
             '())]))

(define (request-quit! caps w save-session?)
  (define w1 (world-with-session w (session-with-save-session (world-session w) save-session?)))
  (continue-quit! caps w1 (map resource-id (dirty-resources w1)) 'ask))

(define (request-close-resource! caps w rid)
  (define r (resources-find-id (world-resources w) rid))
  (cond
    [(not r) (values w '())]
    [(resource-dirty? r (q-doc-version w (resource-doc-id r)))
     (values (input-open w 'close-confirm
                         (format "Save changes to ~a before close? (y/n) " (resource-label r))
                         (list 'close rid))
             '())]
    [else (close-resource! caps w rid)]))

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
        (define cont (if (>= (length op) 5) (list-ref op 4) #f))
        (cond
          [ok?
           (define r (resources-find-id (world-resources w1) rid))
           (cond
             [(not r) (resume-after-save! caps w1 cont)]
             [else
              (define name (let ([n (file-name-from-path path)])
                             (if n (path->string n) path)))
              (define mode (doc-mode-for path text))
              (define rs* (resources-set-path (world-resources w1) rid path name mode))
              (define rs** (resources-set-saved-version rs* rid
                                                        (q-doc-version w1 (resource-doc-id r))))
              (define w2 (flash (world-with-resources w1 rs**)
                                (format "saved: ~a" path)))
              (resume-after-save! caps w2 cont)])]
          [else
           (values (record-io-error! w1 (list 'save path)
                                     (format "save failed: ~a: ~a" path data))
                   '())])]
       [(filetree-op)
        (define op-kind (cadr op))
        (define detail (cddr op))
        (define w2
          (cond
            [(not ok?)
             (record-error! w1 'io #f (list 'filetree op-kind)
                            (format "~a failed: ~a" op-kind data))]
            [(eq? op-kind 'delete)
             (close-affected-filetree-resources! caps w1 (cadr detail) (car detail))]
            [(eq? op-kind 'rename)
             (rename-filetree-resources w1 (car detail) (cadr detail))]
            [else w1]))
        (values w2 (list (action 'filetree/io-done
                                 (list op-kind ok? data detail))))]
       [else (values w1 '())])]))

(define (resume-after-save! caps w cont)
  (cond
    [(not cont) (values w '())]
    [(and (pair? cont) (eq? (car cont) 'quit-continue))
     (continue-quit! caps w (cadr cont) (caddr cont))]
    [(and (pair? cont) (eq? (car cont) 'close-after-save))
     (close-resource! caps w (cadr cont))]
    [else (values w '())]))

(define (ident-char? c)
  (or (char-alphabetic? c)
      (char-numeric? c)
      (memv c '(#\_ #\- #\? #\! #\* #\+ #\/ #\< #\> #\= #\% #\&))))

(define (replace-mode-label mode)
  (case mode
    [(full) "word"]
    [(substring) "substring"]
    [else "substring"]))

(define (replace-prompt-label s)
  (define one-line (string-replace s "\n" "\\n"))
  (define max-len 24)
  (if (> (string-length one-line) max-len)
      (string-append (substring one-line 0 max-len) "...")
      one-line))

(define (replace-open-prompt! caps w mode)
  (define vid (q-focus-view-id w))
  (cond
    [(or (not vid) (not (eq? (q-focus-pane-kind w) 'editor)))
     (values (flash w "replace: no focused view") '())]
    [(not (eq? (q-doc-role w (q-view-doc-id w vid)) 'user))
     (values (flash w "replace: focus is not a user document") '())]
    [else
     (define r (q-view-primary-range w vid))
     (define src (and r (q-view-range-text w vid r)))
     (cond
       [(or (not r) (range-empty? r) (not src) (string=? src ""))
        (values (flash w "replace: no selection") '())]
       [else
        (values (input-open w 'replace-global
                            (format "Replace ~a ~s with: "
                                    (replace-mode-label mode)
                                    (replace-prompt-label src))
                            (list 'replace-global mode vid src))
                '())])]))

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

(define (valid-new-name? name)
  (and (string? name)
       (not (string=? name ""))
       (not (string=? name "."))
       (not (string=? name ".."))
       (not (regexp-match? #rx"[/\\\\]" name))))

(define (filetree-path-within? root path)
  (define root* (resource-normalize-path root))
  (define path* (resource-normalize-path path))
  (or (equal? root* path*)
      (let* ([rel (find-relative-path (string->path root*)
                                      (string->path path*))]
             [rel-str (path->string rel)])
        (and (not (absolute-path? rel))
             (not (regexp-match? #rx"^\\.\\.[/\\\\]" rel-str))))))

(define (affected-filetree-resource? path kind r)
  (define p (resource-path r))
  (and p
       (case kind
         [(file) (equal? (resource-normalize-path p)
                         (resource-normalize-path path))]
         [(dir) (filetree-path-within? path p)]
         [else #f])))

(define (close-affected-filetree-resources! caps w path kind)
  (define affected
    (filter (lambda (r) (affected-filetree-resource? path kind r))
            (resources-list (world-resources w))))
  (for/fold ([x w]) ([r (in-list affected)])
    (define-values (x* _fx) (close-resource! caps x (resource-id r)))
    x*))

(define (rename-filetree-resources w old new)
  (define new-path (string->path new))
  (define kind (if (and (directory-exists? new-path)
                        (not (link-exists? new-path)))
                   'dir 'file))
  (define old* (resource-normalize-path old))
  (define new* (resource-normalize-path new))
  (define rs
    (for/fold ([rs (world-resources w)])
              ([r (in-list (resources-list (world-resources w)))])
      (define p (resource-path r))
      (cond
        [(not p) rs]
        [else
         (define p* (resource-normalize-path p))
         (define affected?
           (case kind
             [(file) (equal? p* old*)]
             [(dir) (filetree-path-within? old* p*)]
             [else #f]))
         (cond
           [(not affected?) rs]
           [else
            (define new-p
              (case kind
                [(file) new*]
                [(dir)
                 (define rel (find-relative-path (string->path old*)
                                                 (string->path p*)))
                 (resource-normalize-path (build-path new-path rel))]))
            (define text (q-doc-text w (resource-doc-id r)))
            (define mode (doc-mode-for new-p text))
            (define name
              (let ([n (file-name-from-path (string->path new-p))])
                (if n (path->string n) new-p)))
            (resources-set-path rs (resource-id r) new-p name mode)])])))
  (world-with-resources w rs))

(define (register-filetree-op! w req op)
  (define sess (world-session w))
  (world-with-session
   w (session-with-pending-ops
      sess (hash-set (session-pending-ops sess) req op))))

(define (alloc-filetree-request! w op)
  (define-values (req sess*) (session-alloc-req-id (world-session w)))
  (define w1 (world-with-session w sess*))
  (values req (register-filetree-op! w1 req op)))

(define (handle-input-submit! caps w)
  (define seed (q-input-seed w))
  (define kind (and seed (input-state-kind seed)))
  (define text (or (and seed (input-state-text seed)) ""))
  (define context (and seed (input-state-context seed)))
  (case kind
    [(find) (find-submit! caps (input-close w) context text)]
    [(filetree-find)
     (define base (input-close w))
     (values base (list (action 'filetree/find-submit (list text context))))]
    [(filetree-create-file filetree-create-dir)
     (define ft-kind (if (eq? kind 'filetree-create-file) 'file 'dir))
     (define parent (caddr context))
     (define name (string-trim text))
     (cond
       [(not (valid-new-name? name))
        (values (flash w "filetree: invalid name") '())]
       [else
        (define target (resource-normalize-path
                        (build-path (string->path parent) name)))
        (define base (input-close w))
        (define op (list 'filetree-op 'create ft-kind target))
        (define-values (req w1) (alloc-filetree-request! base op))
        (define eff (if (eq? ft-kind 'file)
                        (effect 'fs/write req target "")
                        (effect 'fs/mkdir req target)))
        (values w1 (list eff))])]
    [(filetree-rename)
     (define old-path (cadr context))
     (define name (string-trim text))
     (define old-name
       (let ([n (file-name-from-path (string->path old-path))])
         (if n (path->string n) (path->string old-path))))
     (cond
       [(not (valid-new-name? name))
        (values (flash w "filetree: invalid name") '())]
       [(string=? name old-name)
        (values (input-close w) '())]
       [else
        (define parent
          (let-values ([(base _name _dir?) (split-path (string->path old-path))])
            (if (path? base) (path->string base) (q-workspace-root w))))
        (define new-path (resource-normalize-path
                          (build-path (string->path parent) name)))
        (define base (input-close w))
        (define op (list 'filetree-op 'rename old-path new-path))
        (define-values (req w1) (alloc-filetree-request! base op))
        (values w1 (list (effect 'fs/rename req old-path new-path)))])]
    [(filetree-delete-confirm)
     (define answer (string-downcase (string-trim text)))
     (cond
       [(not (member answer '("y" "n")))
        (values (flash w "answer: y / n") '())]
       [(string=? answer "n")
        (values (input-close w) '())]
       [else
        (define kind (cadr context))
        (define path (caddr context))
        (define base (input-close w))
        (define op (list 'filetree-op 'delete kind path))
        (define-values (req w1) (alloc-filetree-request! base op))
        (values w1 (list (effect 'fs/delete req path kind)))])]
    [(replace replace-global)
     (define mode (cadr context))
     (define vid (caddr context))
     (define src (cadddr context))
     (define whole (and vid (q-view-text w vid)))
     (cond
       [(or (not vid) (not whole) (not src) (string=? src ""))
        (values (flash (input-close w) "replace: no selected source") '())]
       [(string=? src text)
        (values (flash (input-close w) "replace: source and target are the same") '())]
       [else
        (define-values (new-text count) (replace-all-string whole src text mode))
        (cond
          [(zero? count)
           (values (flash (input-close w) (format "replace: no match: ~a" src)) '())]
          [else
           (define base (input-close w))
           (define-values (w1 fx)
             (surface-replace-text! caps base vid new-text))
           (values (flash w1
                          (format "replaced ~a occurrence~a"
                                  count (if (= count 1) "" "s")))
                   fx)])])]
    [(save-path)
     (define rid (if (and (pair? context) (eq? (car context) 'save))
                     (cadr context)
                     context))
     (define cont (if (and (pair? context) (>= (length context) 3))
                      (caddr context)
                      #f))
     (define r (resources-find-id (world-resources w) rid))
     (cond
       [(or (not r) (string=? (string-trim text) ""))
        (values (flash w "path required") '())]
       [else
        (define base (input-close w))
        (request-save-effect! base r text cont)])]
    [(save-confirm)
     (define v (string-downcase (string-trim text)))
     (define rid (cadr context))
     (define cont (if (>= (length context) 3) (caddr context) #f))
     (cond
       [(not (member v '("y" "n"))) (values (flash w "answer: y / n") '())]
       [(string=? v "n") (values (input-close w) '())]
       [else
        (define r (resources-find-id (world-resources w) rid))
        (cond
          [(not r) (values (input-close w) '())]
          [(not (resource-path r))
           (values (input-open w 'save-path "Save as: " (list 'save rid cont)) '())]
          [else
           (define base (input-close w))
           (request-save-effect! base r (resource-path r) cont)])])]
    [(close-confirm)
     (define v (string-downcase (string-trim text)))
     (define rid (cadr context))
     (define base (input-close w))
     (cond
       [(not (member v '("y" "n"))) (values (flash w "answer: y / n") '())]
       [(string=? v "n") (close-resource! caps base rid)]
       [else
        (define r (resources-find-id (world-resources base) rid))
        (cond
          [(not r) (values base '())]
          [(resource-path r)
           (request-save-effect! base r (resource-path r)
                                 (list 'close-after-save rid))]
          [else
           (values (input-open base 'save-path "Save as: "
                               (list 'save rid (list 'close-after-save rid)))
                   '())])])]
    [(quit-confirm)
     (define v (string-downcase (string-trim text)))
     (define ids (and (pair? context) (cadr context)))
     (define mode (if (and (pair? context) (>= (length context) 3))
                      (caddr context)
                      'ask))
     (define base (input-close w))
     (cond
       [(null? ids) (quit-now base)]
       [(not (member v '("y" "n" "all" "nall")))
        (values (flash w "answer: y / n / all / nall") '())]
       [(string=? v "nall") (quit-now base)]
       [(string=? v "all") (continue-quit! caps base ids 'all)]
       [(string=? v "n")
        ;; 跳过当前 dirty resource，继续处理剩余的。
        (continue-quit! caps base (cdr ids) mode)]
       [else
        (define rid (car ids))
        (define rest (cdr ids))
        (define r (resources-find-id (world-resources base) rid))
        (cond
          [(not r) (continue-quit! caps base rest mode)]
          [(resource-path r)
           (request-save-effect! base r (resource-path r)
                                 (list 'quit-continue rest mode))]
          [else
           (values (input-open base 'save-path "Save as: "
                               (list 'save rid (list 'quit-continue rest mode)))
                   '())])])]
    [else (values (flash w (format "input submit: ~a" kind)) '())]))
