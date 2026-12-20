#lang racket

;;; edit-tui/lang/racket/completion/completion.rkt —— Racket 补全候选（纯 / 同步 API）
;;;
;;; 这层只产出“候选字符串”，不碰 UI、键表、焦点。编辑器 / 异步 job 负责：
;;;   · 什么时候调用；
;;;   · 是否放到 worker；
;;;   · 弹出菜单、接受候选后如何插入。
;;;
;;; 共享资源：
;;;   source.rkt       #lang / require / define / provide 扫描
;;;   pool.rkt         require spec -> 最终绑定名 / 模块导出
;;;   module-index.rkt 已安装模块路径（require 补全用）
;;;   lex.rkt          本地词池
;;;
;;; 注意：module-exports 可能较慢，后续可以整体作为 worker service 的 payload。

(provide (struct-out completion-context)
         make-completion-context
         completion-prefix
         completion-at
         completion-candidates
         completion-candidates/local
         completion-candidates/required
         completion-pool
         completion-local-pool
         completion-required-pool
         completion-rank
         completion-filter
         completion-insert-text
         module-path-context?
         module-path-pool)

(require racket/file
         racket/list
         racket/path
         racket/string
         "../base/lex.rkt"
         "../base/keywords.rkt"
         "../parse/analysis.rkt"
         "../parse/source.rkt"
         "../parse/pool.rkt"
         "module-index.rkt"
         "../parse/workspace.rkt"
         "../base/racket.rkt")

;;; ════════════════ 上下文 ════════════════

(struct completion-context
  (path          ; string | #f
   base-dir      ; path
   lang          ; symbol | #f
   specs         ; (listof require-spec)
   open          ; hash 绝对路径字符串 -> 当前缓冲区文本
   locals        ; (listof string)：当前文件顶层定义
   bindings      ; (listof string)：按 Racket 绑定形式收集的局部名
   text          ; 当前缓冲区全文（本地词池用）
   forms         ; 已解析的模块体表单（避免重复 read）
   workspace     ; workspace | #f
   id)           ; workspace 里的当前文档 id | #f
  #:transparent)

(define (path-string p)
  (cond
    [(not p) #f]
    [(path? p) (path->string p)]
    [else (path->string (string->path p))]))

(define (base-dir-of path)
  (cond
    [(not path) (current-directory)]
    [else
     (define p (if (path? path) path (string->path path)))
     (let-values ([(d _f _n) (split-path (path->complete-path p))])
       (if (path? d) d (current-directory)))]))

;; path / text / open -> completion-context | #f
;; 不是 Racket 文件（也没有 #lang racket）时返回 #f。
;;
;; 传 #:workspace + #:id 时，优先使用 workspace 的跨 buffer 分析缓存；
;; 此时 open 映射也由 workspace 提供，调用方不需要自己拼。
(define (make-completion-context path text
                                 #:open [open (hash)]
                                 #:workspace [ws #f]
                                 #:id [id #f]
                                 #:line [line #f])
  (cond
    [(and (not (racket-file? path))
          (not (racket-text? text)))
     #f]
    [else
     (define a (and ws id (workspace-analysis ws id)))
     (define-values (lang forms specs locals bindings open*)
       (cond
         [a
          (define defs (module-analysis-definitions a))
          (values (module-analysis-lang a)
                  (module-analysis-forms a)
                  (module-analysis-specs a)
                  (for/list ([s (in-list defs)]) (symbol->string s))
                  (module-analysis-bindings a)
                  (workspace-open-texts ws))]
         [else
          (define-values (lang forms)
            (module-context text #:max-forms requires-max-forms #:max-chars requires-max-chars))
          (define specs (require-specs-of-forms lang forms))
          (define defs (definitions-of-forms forms))
          (values lang forms specs
                  (for/list ([s (in-list defs)]) (symbol->string s))
                  (local-binding-names text)
                  open)]))
     (define specs* (if (pair? specs) specs (list 'racket/base)))
     ;; 局部绑定 / 本地词只取当前顶层表单；模块级 define / require 仍由
     ;; locals / specs 提供。
     (define scope
       (if line
           (with-handlers ([exn:fail? (λ (_) #f)])
             (let-values ([(b t) (local-scope-at text line)])
               (list b t)))
           #f))
     (define bindings* (if scope (car scope) bindings))
     (define scope-text (if scope (cadr scope) text))
     ;; workspace 里没有当前文档时退回 open / 当前文本，避免 local pool 为空。
     (define ws* (and a ws))
     (define id* (and a id))
     (completion-context (path-string path)
                         (base-dir-of path)
                         lang
                         specs*
                         open*
                         locals
                         bindings*
                         scope-text
                         forms
                         ws*
                         id*)]))

;;; ════════════════ 前缀 ════════════════

(define (line-at text line)
  (define lines (string-split text "\n" #:trim? #f))
  (if (and (exact-nonnegative-integer? line) (< line (length lines)))
      (list-ref lines line)
      ""))

;; 光标前的当前标识符前缀。Racket 标识符字符比一般语言宽，这里沿用 lex 的
;; symbol-char 判定（去掉 token 首尾限制）。
(define (completion-prefix text line col)
  (define s (line-at text line))
  (define c (min (max 0 col) (string-length s)))
  (define start
    (let loop ([i c])
      (if (and (> i 0)
               (let ([ch (string-ref s (sub1 i))])
                 (and (not (char-whitespace? ch))
                      (not (memv ch '(#\( #\) #\[ #\] #\{ #\}
                                      #\" #\; #\' #\` #\,))))))
          (loop (sub1 i))
          i)))
  (substring s start c))

;;; ════════════════ 候选池 ════════════════

(define (cache-get cache key make)
  (if (not cache)
      (make)
      (if (hash-has-key? cache key)
          (hash-ref cache key)
          (let ([v (make)]) (hash-set! cache key v) v))))

(define (distinct-strings ss)
  (define seen (make-hash))
  (reverse
   (for/fold ([acc '()]) ([s (in-list ss)])
     (cond
       [(hash-ref seen s #f) acc]
       [else (hash-set! seen s #t) (cons s acc)]))))

;; 本地词池：按行扫描 token，避免整篇重复切分。
(define (local-words text)
  (symbols-in-text text))

(define (completion-local-pool ctx)
  (define ws (completion-context-workspace ctx))
  (define id (completion-context-id ctx))
  (cond
    ;; 有 workspace：绑定/定义 + 当前 buffer 的 symbol 词 + 直接 require 的本地
    ;; buffer 导出。注释 / 字符串里的词不会进来。
    [(and ws id)
     (distinct-strings
      (append (workspace-local-pool ws id)
              (hash-keys keyword-categories)))]
    [else
     (define from-current
       (append (completion-context-locals ctx)
               (completion-context-bindings ctx)
               (local-words (completion-context-text ctx))))
     ;; 其它打开 buffer 的单词不再进入本地词池；它们的导出名由 require 路径提供。
     (distinct-strings
      (append from-current
              (hash-keys keyword-categories)))]))

;; 慢：require / #lang 引入的模块导出名。
(define (completion-required-pool ctx [cache #f])
  (define ws (completion-context-workspace ctx))
  (define id (completion-context-id ctx))
  (cond
    [(and ws id)
     ;; 跨 buffer：直接 require 的本地文件用 workspace 缓存，而不是重新 parse。
     (workspace-imported-names ws id cache)]
    [else
     (define specs (completion-context-specs ctx))
     (define base-dir (completion-context-base-dir ctx))
     (define open (completion-context-open ctx))
     (distinct-strings
      (append* (for/list ([s (in-list specs)])
                 (spec-names s base-dir open cache))))]))

(define (completion-pool ctx [cache #f])
  (distinct-strings
   (append (completion-required-pool ctx cache) (completion-local-pool ctx))))

;;; ════════════════ 过滤 / 排序 ════════════════

(define (completion-filter pool prefix)
  (define plen (string-length prefix))
  ;; 候选包含 prefix 本身：完全相同的候选也保留，方便用户确认当前输入。
  (for/list ([x (in-list pool)]
             #:when (and (>= (string-length x) plen)
                         (string=? prefix (substring x 0 plen))))
    x))

;; 短的在前（同长按字典序）——让常用短名字先出现。
(define (completion-rank cands)
  (sort cands
        (lambda (a b)
          (cond [(< (string-length a) (string-length b)) #t]
                [(> (string-length a) (string-length b)) #f]
                [else (string<? a b)]))))

;; 完全等于 prefix 的候选取第一：C-o / 自动补全默认选中当前词本身，
;; 这样 docs 查询跟随的是用户正在输入 / 查询的完整词。
(define (exact-prefix-first cands prefix)
  (define (exact? x) (string=? x prefix))
  (append (filter exact? cands)
          (filter (lambda (x) (not (exact? x))) cands)))

(define (completion-candidates ctx prefix [cache #f])
  (exact-prefix-first
   (completion-rank (completion-filter (completion-pool ctx cache) prefix))
   prefix))

;; 只从本地池取（不加载模块），给需要快速首屏的调用方。
(define (completion-candidates/local ctx prefix)
  (exact-prefix-first
   (completion-rank (completion-filter (completion-local-pool ctx) prefix))
   prefix))

;; 只从 require / #lang 的导出取。
(define (completion-candidates/required ctx prefix [cache #f])
  (exact-prefix-first
   (completion-rank
    (completion-filter (completion-required-pool ctx cache) prefix))
   prefix))

;; 候选已经包含 prefix；接受时只插入后缀。
(define (completion-insert-text candidate prefix)
  (substring candidate (min (string-length prefix) (string-length candidate))))

;;; ════════════════ require / #lang 模块路径补全 ════════════════

(define (text-before text line col)
  (define lines (string-split text "\n" #:trim? #f))
  (define n (length lines))
  (string-append
   (string-join (take lines (min line n)) "\n")
   (if (positive? line) "\n" "")
   (let ([l (if (< line n) (list-ref lines line) "")])
     (substring l 0 (min (max 0 col) (string-length l))))))

;; 最近一个未闭合 '(' 的下标；跳过字符串 / 行注释 / 块注释。
(define (last-open-paren s)
  (define n (string-length s))
  (let loop ([i 0] [stack '()] [str? #f] [esc? #f] [line-comment? #f] [blk 0])
    (cond
      [(>= i n) (and (pair? stack) (car stack))]
      [else
       (define c (string-ref s i))
       (cond
         [line-comment?
          (loop (add1 i) stack #f #f (not (char=? c #\newline)) blk)]
         [(> blk 0)
          (cond
            [(and (char=? c #\#) (< (add1 i) n) (char=? (string-ref s (add1 i)) #\|))
             (loop (+ i 2) stack #f #f #f (add1 blk))]
            [(and (char=? c #\|) (< (add1 i) n) (char=? (string-ref s (add1 i)) #\#))
             (loop (+ i 2) stack #f #f #f (sub1 blk))]
            [else (loop (add1 i) stack #f #f #f blk)])]
         [str?
          (cond
            [esc? (loop (add1 i) stack #t #f #f blk)]
            [(char=? c #\\) (loop (add1 i) stack #t #t #f blk)]
            [(char=? c #\") (loop (add1 i) stack #f #f #f blk)]
            [else (loop (add1 i) stack #t #f #f blk)])]
         [(char=? c #\") (loop (add1 i) stack #t #f #f blk)]
         [(char=? c #\;) (loop (add1 i) stack #f #f #t blk)]
         [(and (char=? c #\#) (< (add1 i) n) (char=? (string-ref s (add1 i)) #\|))
          (loop (+ i 2) stack #f #f #f 1)]
         [(memv c '(#\( #\[ #\{)) (loop (add1 i) (cons i stack) #f #f #f blk)]
         [(memv c '(#\) #\] #\})) (loop (add1 i) (if (pair? stack) (cdr stack) '()) #f #f #f blk)]
         [else (loop (add1 i) stack #f #f #f blk)])])))

(define (surface-tokens s)
  (for/list ([t (in-list (string-split s #px"[\\s()\\[\\]{}]+"))]
             #:unless (string=? t ""))
    t))

(define module-heads '(require for-syntax for-template for-label for-meta combine-in))
(define first-arg-heads '(only-in except-in rename-in prefix-in prefix-rename-in submod))

;; 光标是否处于文件开头 `#lang ` 的模块名位置。
(define (lang-context? text line col)
  (define before (text-before text line col))
  (define ln (let loop ([i (string-length before)])
               (cond [(zero? i) before]
                     [(char=? (string-ref before (sub1 i)) #\newline) (substring before i)]
                     [else (loop (sub1 i))])))
  (define n (string-length ln))
  (and (>= n 6)
       (string=? (substring ln 0 5) "#lang")
       (let ([c (string-ref ln 5)]) (or (char=? c #\space) (char=? c #\tab)))
       (for/and ([c (in-string ln 6)])
         (not (or (char-whitespace? c) (char=? c #\() (char=? c #\)))))))

;; 光标是否处于 require 的模块路径位置。
(define (require-context? text line col)
  (define before (text-before text line col))
  (define open (last-open-paren before))
  (and open
       (let* ([inside (substring before (add1 open))]
              [toks (surface-tokens inside)])
         (and (pair? toks)
              (let ([head (string->symbol (car toks))]
                    [rest (cdr toks)])
                (cond
                  [(memq head module-heads) #t]
                  [(memq head first-arg-heads) (<= (length rest) 1)]
                  [else #f]))))))

(define (module-path-context? text line col)
  (or (lang-context? text line col)
      (require-context? text line col)))

(define (module-path-pool [cache #f])
  (cache-get cache 'module-paths module-paths))

;;; ---------- require 字符串里的本地模块路径 ----------

(define module-file-exts '(#".rkt" #".ss" #".rktl" #".rktd"))

(define (module-file? p)
  (and (file-exists? p)
       (member (path-get-extension p) module-file-exts)))

(define (module-name-of-rel rel)
  (define noext (regexp-replace #rx"[.](rkt|ss|rktl|rktd)$" rel ""))
  (regexp-replace #rx"(^|/)main$" noext ""))

;; base-dir 下的本地文件 -> 模块路径字符串；base-dir 外 -> #f。
(define (module-name-from-path base-dir p)
  (define rel (with-handlers ([exn:fail? (λ (_) #f)])
                (find-relative-path base-dir p)))
  (and rel
       (not (absolute-path? rel))
       (let ([s (path->string rel)])
         (and (not (regexp-match? #rx"^\\.\\.[/\\\\]" s))
              (module-name-of-rel s)))))

(define (open-module-names base-dir open)
  (for/list ([(p _text) (in-hash open)]
             #:when (module-file? (string->path p)))
    (define name (module-name-from-path base-dir (string->path p)))
    name))

;; 只扫 base-dir 直接子文件：避免在 UI 线程递归扫描整个项目。
;; 更深层目录里的模块，打开成 buffer 后由 open-module-names 覆盖。
(define (disk-module-names base-dir)
  (with-handlers ([exn:fail? (λ (_) '())])
    (for/list ([name (in-list (directory-list base-dir))])
      (define p (build-path base-dir name))
      (cond
        [(module-file? p) (module-name-from-path base-dir p)]
        [else #f]))))

;; 优先匹配已打开 buffer 的路径；没有命中才扫磁盘。
(define (local-module-candidates base-dir open prefix)
  (define open-hits
    (completion-filter (distinct-strings
                        (filter values (open-module-names base-dir open)))
                       prefix))
  (cond
    [(pair? open-hits) open-hits]
    [else
     (completion-filter (distinct-strings
                         (filter values (disk-module-names base-dir)))
                        prefix)]))

;; 光标是否在 require 的字符串参数里，例如 (require "foo
(define (require-string-context? text line col)
  (and (require-context? text line col)
       (let* ([before (text-before text line col)]
              [open (last-open-paren before)]
              [prefix (completion-prefix text line col)])
         (and open
              (let* ([inside (substring before (add1 open))]
                     [idx (- (string-length inside) (string-length prefix))])
                (and (>= idx 1)
                     (char=? (string-ref inside (sub1 idx)) #\")))))))

;; 高层入口：按光标上下文自动选择模块路径池或普通候选池。
;; #:workspace / #:id 传入时，补全使用跨 buffer 缓存与本地绑定。
(define (completion-at path text line col
                       #:open [open (hash)]
                       #:workspace [ws #f]
                       #:id [id #f]
                       #:local-only? [local-only? #f]
                       #:cache [cache #f])
  (cond
    [(module-path-context? text line col)
     (define prefix (completion-prefix text line col))
     (cond
       [(require-string-context? text line col)
        (exact-prefix-first
         (local-module-candidates (base-dir-of path) open prefix)
         prefix)]
       [else
        (exact-prefix-first
         (completion-filter (module-path-pool cache) prefix)
         prefix)])]
    [else
     (define ctx (make-completion-context path text
                                         #:open open
                                         #:workspace ws
                                         #:id id
                                         #:line line))
     (if ctx
         (let ([prefix (completion-prefix text line col)])
           (if local-only?
               (completion-candidates/local ctx prefix)
               (completion-candidates ctx prefix cache)))
         '())]))
