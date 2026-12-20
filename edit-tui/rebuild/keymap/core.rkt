#lang racket

;;; edit-tui/rebuild/keymap/core.rkt —— 声明式 keymap -> 有效 keymap（纯）
;;;
;;; 步骤：
;;;   config/keymap/registry.rkt 的声明式模块
;;;   -> 按 settings 中启用插件过滤
;;;   -> 解析按键文本
;;;   -> 同 scope 冲突校验
;;;   -> 不可变有效 keymap（bindings / groups / warnings）

(require (except-in racket/list range)
         racket/string
         "../config/settings.rkt"
         "parse.rkt"
         "loader.rkt")

(provide build-effective-keymap
         keymap-bindings
         keymap-groups
         keymap-warnings
         keymap-binding-keys-label
         keymap-bindings-for-scope
         keymap-bindings-by-scope)

(define (keymap-bindings km) (hash-ref km 'bindings '()))
(define (keymap-groups km) (hash-ref km 'groups '()))
(define (keymap-warnings km) (hash-ref km 'warnings '()))

(define (keymap-binding-keys-label b)
  (key-spec->help-string (hash-ref b 'key-seqs '())))

(define (keymap-bindings-by-scope km)
  (for/fold ([h (hash)]) ([b (in-list (keymap-bindings km))])
    (define scope (hash-ref b 'scope #f))
    (for/fold ([h h]) ([seq (in-list (hash-ref b 'key-seqs '()))])
      (hash-update h scope
                   (lambda (xs)
                     (append xs (list (cons seq (hash-ref b 'command)))))
                   '()))))

(define (keymap-bindings-for-scope km scope)
  (for/list ([b (in-list (keymap-bindings km))]
             #:when (eq? (hash-ref b 'scope #f) scope))
    b))

(define (module-active? settings mod)
  (define plugin (hash-ref mod 'plugin #f))
  (or (not plugin)
      (settings-plugin-enabled? settings plugin)))

(define (add-binding raw seen warnings)
  ;; -> (values binding-or-#f seen' warnings')
  (define id (hash-ref raw 'id #f))
  (define scope (hash-ref raw 'scope #f))
  (define spec (hash-ref raw 'keys '()))
  (define-values (seqs parse-warnings) (parse-key-spec spec))
  (cond
    [(not id)
     (values #f seen (append warnings (list "keymap 条目缺少 id")))]
    [(not scope)
     (values #f seen (append warnings (list (format "~a 缺少 scope" id))))]
    [(pair? parse-warnings)
     (values #f seen
             (append warnings
                     (for/list ([w (in-list parse-warnings)])
                       (format "~a: ~a" id w))))]
    [else
     (define conflict
       (for/first ([seq (in-list seqs)]
                   #:do [(define k (cons scope (key-sequence-key seq)))]
                   #:when (hash-has-key? seen k))
         (values seq (hash-ref seen (cons scope (key-sequence-key seq))))))
     (cond
       [conflict
        (define other (cadr conflict))
        (values #f seen
                (append warnings
                        (list (format "keymap 冲突：~a 与 ~a 在同 scope 使用相同按键"
                                      id other))))]
       [else
        (define seen*
          (for/fold ([h seen]) ([seq (in-list seqs)])
            (hash-set h (cons scope (key-sequence-key seq)) id)))
        (values (hash-set raw 'key-seqs seqs) seen* warnings)])]))

(define (build-effective-keymap settings
                                #:modules [modules #f])
  (define all-modules (or modules (load-keymap-modules)))
  (define active-modules
    (filter (lambda (m) (module-active? settings m)) all-modules))
  (define groups
    (sort
     (append* (for/list ([m (in-list active-modules)])
                (hash-ref m 'groups '())))
     (lambda (a b)
       (define oa (hash-ref a 'order 0))
       (define ob (hash-ref b 'order 0))
       (cond
         [(< oa ob) #t]
         [(> oa ob) #f]
         [else (string<? (format "~a" (hash-ref a 'id ""))
                         (format "~a" (hash-ref b 'id "")))]))))
  (define-values (bindings seen warnings)
    (for/fold ([bs '()] [seen (hash)] [ws '()])
              ([m (in-list active-modules)])
      (define feature (hash-ref m 'feature #f))
      (for/fold ([bs bs] [seen seen] [ws ws])
                ([raw0 (in-list (hash-ref m 'bindings '()))])
        (define raw (hash-set raw0 'feature feature))
        (define-values (b seen* ws*) (add-binding raw seen ws))
        (values (if b (append bs (list b)) bs) seen* ws*))))
  (define km (hash 'bindings bindings
                   'groups groups
                   'warnings warnings))
  (values km warnings))
