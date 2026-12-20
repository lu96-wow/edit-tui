#lang racket

;;; edit-tui/ops/workflow.rkt —— 纯 host 流程（open/save/close/quit/prompt）
;;;
;;; IO 只产出 effect；结果以 (io-result req-id ok data) 事件回来，按 pending-op
;;; 描述符继续。world/session 中不保存闭包续体。

(require (except-in racket/list range)
         racket/path
         racket/string
         "../api.rkt"
         "../pane/api.rkt"
         "../layout/api.rkt"
         "../model/query.rkt"
         "../model/doc.rkt"
         "../model/view.rkt"
         "../model/store.rkt"
         "../model/resource.rkt"
         "../model/mode.rkt"
         "../model/session.rkt"
         "../model/error.rkt"
         "../model/frame.rkt"
         "../model/world.rkt"
         "../model/text.rkt"
         "../model/program.rkt"
         "../../rebuild/messages/plugin.rkt"
         "../effect.rkt"
         "./layout.rkt"
         "./session.rkt"
         "./surface.rkt")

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

;;; ════════════════ 纯数据辅助 ════════════════

(define (action kind . args) (cons 'action (cons kind args)))

(define (flash w text)
  (world-with-session w (session-with-flash (world-session w) text)))

(define (record-error! w source owner context msg)
  (define w1 (world-with-errors w (errors-add (world-errors w) 'error source owner context msg)))
  (world-with-session w1 (session-with-flash (world-session w1) msg)))

(define (record-io-error! w context msg) (record-error! w 'io #f context msg))

;;; ════════════════ open / close / focus ════════════════

(define (view-ids-of-resource w r)
  (or (store-view-ids-for-doc (world-store w) (resource-doc-id r)) '()))

(define (focus-resource! w r)
  ;; -> (values world effects)
  (define vids (view-ids-of-resource w r))
  (cond
    [(null? vids) (values (record-error! w 'open #f (list 'no-view) "open: resource has no view") '())]
    [else
     (define fr (world-frame w))
     ;; 优先当前 area 里的 view，其次任意 area 的已附着 view。
     (define attached
       (or (for/first ([vid (in-list vids)]
                       #:when (frame-view-in-current-area? fr vid))
             vid)
           (for/first ([vid (in-list vids)]
                       #:when (frame-view-location fr vid))
             vid)))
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
    (define vids (q-view-ids-for-doc w mdid))
    (define locations
      (for/list ([vid (in-list vids)]
                 #:do [(define loc (q-view-location w vid))]
                 #:when loc)
        loc))
    (define w1 (for/fold ([x w]) ([vid (in-list vids)])
                 (world-detach-view! x vid)))
    (define w2 (world-with-store w1 (store-remove-doc (world-store w1) mdid)))
    (world-cleanup-empty-panes! w2 locations)))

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
     (values (flash w3 (tr caps 'core.flash.closed (or (resource-path r) (resource-name r))))
             '())]))

(define (focus-resource-id w)
  (define vid (q-focus-view-id w))
  (define did (and vid (q-view-doc-id w vid)))
  (and did (q-resource-for-doc w did)))

(define (close-buffer-command! caps w)
  (define r (focus-resource-id w))
  (cond
    [(not r) (values (flash w (tr caps 'core.flash.close-no-resource)) '())]
    [else (close-resource! caps w (resource-id r))]))

(define (dirty-resources w)
  (for/list ([r (in-list (resources-list (world-resources w)))]
             #:when (resource-dirty? r (q-doc-content-version w (resource-doc-id r))))
    r))

(define (live-dirty-ids w ids)
  (for/list ([rid (in-list ids)]
             #:when
             (let ([r (resources-find-id (world-resources w) rid)])
               (and r
                    (resource-dirty? r (q-doc-content-version w (resource-doc-id r))))))
    rid))

(define (resource-label r) (or (resource-path r) (resource-name r)))

;;; ════════════════ save / quit / close prompt ════════════════

;; continuation 是纯 S-expr：
;;   #f
;;   (quit-continue rest-ids mode)   ; mode = ask | all
;;   (close-after-save rid)
(define (request-save-effect! w r path [continuation #f])
  (define path* (resource-normalize-path path))
  (define did (resource-doc-id r))
  (define text (or (q-doc-text w did) ""))
  (define version (q-doc-content-version w did))
  (define-values (req sess*) (session-alloc-req-id (world-session w)))
  (define w1 (world-with-session
              w (session-with-pending-ops sess*
                                          (hash-set (session-pending-ops sess*)
                                                    req (list 'save (resource-id r)
                                                              path* text continuation
                                                              version)))))
  (values w1 (list (effect 'fs/write req path* text))))

(define (save-command! caps w)
  (define r (focus-resource-id w))
  (cond
    [(not r) (values (flash w (tr caps 'core.flash.save-no-resource)) '())]
    [(resource-path r)
     (values (input-open w 'save-confirm
                         (tr caps 'core.prompt.save-confirm (resource-label r))
                         (list 'save (resource-id r)))
             '())]
    [else
     (values (input-open w 'save-path (tr caps 'core.prompt.save-as) (list 'save (resource-id r)))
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
        (values (input-open w 'save-path (tr caps 'core.prompt.save-as)
                            (list 'save rid (list 'quit-continue rest mode)))
                '())])]
    [else
     (define rid (car live))
     (define r (resources-find-id (world-resources w) rid))
     (values (input-open w 'quit-confirm
                         (tr caps 'core.prompt.quit-confirm (resource-label r))
                         (list 'quit live mode))
             '())]))

(define (request-quit! caps w save-session?)
  (define w1 (world-with-session w (session-with-save-session (world-session w) save-session?)))
  (continue-quit! caps w1 (map resource-id (dirty-resources w1)) 'ask))

(define (request-close-resource! caps w rid)
  (define r (resources-find-id (world-resources w) rid))
  (cond
    [(not r) (values w '())]
    [(resource-dirty? r (q-doc-content-version w (resource-doc-id r)))
     (values (input-open w 'close-confirm
                         (tr caps 'core.prompt.close-confirm (resource-label r))
                         (list 'close rid))
             '())]
    [else (close-resource! caps w rid)]))

(define (remove-pending-op w req)
  (define sess (world-session w))
  (define ops (session-pending-ops sess))
  (define op (hash-ref ops req #f))
  (values op (world-with-session w (session-with-pending-ops sess (hash-remove ops req)))))

;; pending-op 形状：
;;   (open path)
;;   (save rid path text continuation saved-version)
;;   (plugin-op action-kind detail)

(define (finish-open! w path data)
  (define text (if (string? data) data (format "~a" data)))
  (define st (world-store w))
  (define-values (did st1) (store-alloc-doc-id st))
  (define name (let ([n (file-name-from-path path)])
                 (if n (path->string n) path)))
  (define mode (doc-mode-for path text))
  (define d0 (make-doc did 'user name text))
  (define-values (st2 d1) (store-add-doc st1 did d0))
  (define-values (vid st3) (store-alloc-view-id st2))
  (define v0 (make-view vid did))
  (define-values (st4 _v1) (store-add-view st3 vid v0))
  (define r (make-resource did did path name mode (doc-content-version d1)))
  (define rs* (resources-add (world-resources w) r))
  (define w2 (world-with-store (world-with-resources w rs*) st4))
  (values (placement-start w2 vid) '()))

(define (handle-open-result! caps w op ok? data)
  (define path (cadr op))
  (cond
    [ok? (finish-open! w path data)]
    [else
     (define w-err (record-io-error! w (list 'open path)
                                     (format "~a" data)))
     (values (flash w-err (tr caps 'core.flash.open-failed path)) '())]))

(define (finish-save! caps w rid path text continuation saved-version)
  (define r (resources-find-id (world-resources w) rid))
  (cond
    [(not r) (resume-after-save! caps w continuation)]
    [else
     (define name (let ([n (file-name-from-path path)])
                    (if n (path->string n) path)))
     (define mode (doc-mode-for path text))
     (define rs* (resources-set-path (world-resources w) rid path name mode))
     ;; 保存完成时把 saved-version 对齐到发起写盘时的内容版本；
     ;; 写盘期间继续编辑的话仍保持 dirty，不能误标为 clean。
     (define version* (or saved-version
                          (q-doc-content-version w (resource-doc-id r))))
     (define rs** (resources-set-saved-version rs* rid version*))
     (define w2 (flash (world-with-resources w rs**)
                       (tr caps 'core.flash.saved path)))
     (resume-after-save! caps w2 continuation)]))

(define (handle-save-result! caps w op ok? data)
  (define rid (cadr op))
  (define path (caddr op))
  (define text (cadddr op))
  (define continuation (if (>= (length op) 5) (list-ref op 4) #f))
  (define saved-version (if (>= (length op) 6) (list-ref op 5) #f))
  (cond
    [ok? (finish-save! caps w rid path text continuation saved-version)]
    [else
     (define w-err (record-io-error! w (list 'save path)
                                     (format "~a" data)))
     (values (flash w-err (tr caps 'core.flash.save-failed path)) '())]))

(define (handle-io-result! caps w req ok? data)
  (define-values (op w1) (remove-pending-op w req))
  (cond
    [(not op) (values w1 '())]
    [else
     (case (car op)
       [(open) (handle-open-result! caps w1 op ok? data)]
       [(save) (handle-save-result! caps w1 op ok? data)]
       [(plugin-op)
        (define action-kind (cadr op))
        (define detail (caddr op))
        (values w1 (list (action action-kind
                                 (list ok? data detail))))]
       [else (values w1 '())])]))

(define (resume-after-save! caps w cont)
  (cond
    [(not cont) (values w '())]
    [(and (pair? cont) (eq? (car cont) 'quit-continue))
     (continue-quit! caps w (cadr cont) (caddr cont))]
    [(and (pair? cont) (eq? (car cont) 'close-after-save))
     (close-resource! caps w (cadr cont))]
    [else (values w '())]))

;;; ════════════════ replace（selection -> prompt -> 全量替换） ════════════════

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
     (values (flash w (tr caps 'core.flash.replace-no-focused-view)) '())]
    [(not (eq? (q-doc-role w (q-view-doc-id w vid)) 'user))
     (values (flash w (tr caps 'core.flash.replace-not-user-doc)) '())]
    [else
     (define r (q-view-primary-range w vid))
     (define src (and r (q-view-range-text w vid r)))
     (cond
       [(or (not r) (range-empty? r) (not src) (string=? src ""))
        (values (flash w (tr caps 'core.flash.replace-no-selection)) '())]
       [else
        (values (input-open w 'replace-global
                            (tr caps 'core.prompt.replace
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

;;; ════════════════ input submit 分派 ════════════════

(define (submit-find! caps w context text)
  (find-submit! caps (input-close w) context text))

(define (submit-replace! caps w context text)
  (define mode (cadr context))
  (define vid (caddr context))
  (define src (cadddr context))
  (define whole (and vid (q-view-text w vid)))
  (cond
    [(or (not vid) (not whole) (not src) (string=? src ""))
     (values (flash (input-close w) (tr caps 'core.flash.replace-no-source)) '())]
    [(string=? src text)
     (values (flash (input-close w) (tr caps 'core.flash.replace-same)) '())]
    [else
     (define-values (new-text count) (replace-all-string whole src text mode))
     (cond
       [(zero? count)
        (values (flash (input-close w) (tr caps 'core.flash.replace-no-match src)) '())]
       [else
        (define base (input-close w))
        (define-values (w1 fx)
          (surface-replace-text! caps base vid new-text))
        (values (flash w1
                       (tr caps 'core.flash.replaced
                               count (if (= count 1) "" "s")))
                fx)])]))

(define (submit-save-path! caps w context text)
  (define rid (if (and (pair? context) (eq? (car context) 'save))
                  (cadr context)
                  context))
  (define cont (if (and (pair? context) (>= (length context) 3))
                   (caddr context)
                   #f))
  (define r (resources-find-id (world-resources w) rid))
  (cond
    [(or (not r) (string=? (string-trim text) ""))
     (values (flash w (tr caps 'core.flash.path-required)) '())]
    [else
     (define base (input-close w))
     (request-save-effect! base r text cont)]))

(define (submit-save-confirm! caps w context text)
  (define v (string-downcase (string-trim text)))
  (define rid (cadr context))
  (define cont (if (>= (length context) 3) (caddr context) #f))
  (cond
    [(not (member v '("y" "n"))) (values (flash w (tr caps 'core.flash.answer-y-n)) '())]
    [(string=? v "n") (values (input-close w) '())]
    [else
     (define r (resources-find-id (world-resources w) rid))
     (cond
       [(not r) (values (input-close w) '())]
       [(not (resource-path r))
        (values (input-open w 'save-path (tr caps 'core.prompt.save-as) (list 'save rid cont)) '())]
       [else
        (define base (input-close w))
        (request-save-effect! base r (resource-path r) cont)])]))

(define (submit-close-confirm! caps w context text)
  (define v (string-downcase (string-trim text)))
  (define rid (cadr context))
  (define base (input-close w))
  (cond
    [(not (member v '("y" "n"))) (values (flash w (tr caps 'core.flash.answer-y-n)) '())]
    [(string=? v "n") (close-resource! caps base rid)]
    [else
     (define r (resources-find-id (world-resources base) rid))
     (cond
       [(not r) (values base '())]
       [(resource-path r)
        (request-save-effect! base r (resource-path r)
                              (list 'close-after-save rid))]
       [else
        (values (input-open base 'save-path (tr caps 'core.prompt.save-as)
                            (list 'save rid (list 'close-after-save rid)))
                '())])]))

(define (submit-quit-confirm! caps w context text)
  (define v (string-downcase (string-trim text)))
  (define ids (and (pair? context) (cadr context)))
  (define mode (if (and (pair? context) (>= (length context) 3))
                   (caddr context)
                   'ask))
  (define base (input-close w))
  (cond
    [(null? ids) (quit-now base)]
    [(not (member v '("y" "n" "all" "nall")))
     (values (flash w (tr caps 'core.flash.answer-quit)) '())]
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
        (values (input-open base 'save-path (tr caps 'core.prompt.save-as)
                            (list 'save rid (list 'quit-continue rest mode)))
                '())])]))

(define (handle-input-submit! caps w)
  (define seed (q-input-seed w))
  (define kind (and seed (input-state-kind seed)))
  (define text (or (and seed (input-state-text seed)) ""))
  (define context (and seed (input-state-context seed)))
  (case kind
    [(find) (submit-find! caps w context text)]
    [(replace replace-global) (submit-replace! caps w context text)]
    [(save-path) (submit-save-path! caps w context text)]
    [(save-confirm) (submit-save-confirm! caps w context text)]
    [(close-confirm) (submit-close-confirm! caps w context text)]
    [(quit-confirm) (submit-quit-confirm! caps w context text)]
    [else (run-plugin-input-handler! caps w kind text context)]))

;;; ════════════════ 插件 input handler ════════════════

(define (run-plugin-input-handler! caps w kind text context)
  (define entry (program-input-handler (caps-program caps) kind))
  (cond
    [(not entry)
     (values (flash w (tr caps 'core.flash.input-submit kind)) '())]
    [else
     (define owner (car entry))
     (define fn (cdr entry))
     (define ps (world-plugin-state w owner))
     (define-values (w2 ps2 fx failed?)
       (with-handlers ([exn:fail? (lambda (e) (values w ps '() (exn-message e)))])
         (define-values (w* ps* fx*) (fn caps w ps (list text context)))
         (values w* ps* fx* #f)))
     (cond
       [failed?
        (values (record-error! w2 'input owner kind
                               (tr caps 'core.flash.plugin-input-failed
                                       owner kind failed?))
                '())]
       [else
        (values (world-set-plugin-state w2 owner ps2) fx)])]))
