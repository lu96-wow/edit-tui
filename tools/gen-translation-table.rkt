#lang racket

;;; tools/gen-translation-table.rkt —— 生成 / 回填双语翻译数据表
;;;
;;; 待填表格式（两行 Racket hash，允许多行排版）：
;;;   1. EN symbol  -> #f | 目标语言 symbol/字符串
;;;   2. EN keyword -> #f | 目标语言 keyword/字符串
;;;
;;; 用法：
;;;   从已有语言包生成新语言待填表：
;;;     racket tools/gen-translation-table.rkt \
;;;       --from-pack edit-tui/lang/racket/bilingual/data/zh-CN.rktd \
;;;       --out /tmp/pending-ja.rktd
;;;
;;;   扫描 Racket 源码，只生成已有语言包缺失的条目：
;;;     racket tools/gen-translation-table.rkt \
;;;       --sources edit-tui/lang \
;;;       --exclude-pack edit-tui/lang/racket/bilingual/data/zh-CN.rktd \
;;;       --out /tmp/pending-missing.rktd
;;;
;;;   回填后生成语言包数据文件（目标语言 -> EN）：
;;;     racket tools/gen-translation-table.rkt \
;;;       --apply /tmp/pending-ja.rktd \
;;;       --out edit-tui/lang/racket/bilingual/data/ja-JP.rktd

(require racket/cmdline
         racket/file
         racket/list
         racket/path
         racket/string
         racket/set
         "../edit-tui/lang/racket/base/lex.rkt")

(define (read-pack path)
  (call-with-input-file path
    (lambda (in)
      (define syms (read in))
      (define kws (read in))
      (values (if (hash? syms) syms (hash))
              (if (hash? kws) kws (hash))))))

(define (pack-source-symbols path)
  ;; pack 是 target -> EN；返回 EN 符号 / 关键字集合（去重）。
  (define-values (syms kws) (read-pack path))
  (define en-syms
    (for/set ([(k v) (in-hash syms)]
              #:when (symbol? v))
      v))
  (define en-kws
    (for/set ([(k v) (in-hash kws)]
              #:when (keyword? v))
      v))
  (values en-syms en-kws))

(define (walk-files paths)
  (append*
   (for/list ([p (in-list paths)])
     (define path (if (path? p) p (string->path p)))
     (cond
       [(directory-exists? path)
        (define fname (path->string (file-name-from-path path)))
        (cond
          [(equal? fname "compiled") '()]
          [else
           (append*
            (for/list ([f (in-list (sort (directory-list path) path<?))])
              (walk-files (list (build-path path f)))))])]
       [(file-exists? path)
        (if (regexp-match? #rx"([.](rkt|rktl|rktd|scrbl|ss))$" (path->string path))
            (list path)
            '())]
       [else '()]))))

(define (scan-sources paths)
  (define syms (mutable-set))
  (define kws (mutable-set))
  (for ([file (in-list (walk-files paths))])
    (define text (file->string file))
    (define lines (string-split text "\n" #:trim? #f))
    (for/fold ([state empty-lex-state]) ([line (in-list lines)])
      (define-values (state* tokens) (tokenize-line state line))
      (for ([tok (in-list tokens)])
        (when (eq? (token-kind tok) 'symbol)
          (define s (substring line (token-start tok) (token-end tok)))
          (cond
            [(string-prefix? s "#:")
             (define name (substring s 2))
             (when (positive? (string-length name))
               (set-add! kws (string->keyword name)))]
            [(and (string-prefix? s "#")
                  (not (string-prefix? s "#%")))
             (void)]
            [else
             (when (positive? (string-length s))
               (set-add! syms (string->symbol s)))])))
      state*))
  (values (set->list syms) (set->list kws)))

(define (write-entry out kind key val)
  (display "  (" out)
  (write key out)
  (display " . " out)
  (write val out)
  (display ")" out)
  (newline out))

(define (write-pending path syms kws)
  ;; 先排序，保证重复生成结果稳定。
  (define sym-list (sort (if (set? syms) (set->list syms) syms) symbol<?))
  (define kw-list (sort (if (set? kws) (set->list kws) kws) keyword<?))
  (define (emit out)
    (display ";; Pending translation table: fill #f values. Symbols:\n" out)
    (display "#hash(\n" out)
    (for ([s (in-list sym-list)])
      (write-entry out 'sym s #f))
    (display ")\n" out)
    (newline out)
    (display ";; Keywords:\n" out)
    (display "#hash(\n" out)
    (for ([k (in-list kw-list)])
      (write-entry out 'kw k #f))
    (display ")\n" out))
  (if (equal? path "-")
      (emit (current-output-port))
      (begin
        (make-directory* (path-only (path->complete-path path)))
        (call-with-output-file path #:exists 'replace emit))))

(define (value->symbol v)
  (cond
    [(symbol? v) v]
    [(string? v)
     (define s (string-trim v))
     (if (zero? (string-length s))
         (error 'apply "empty symbol translation")
         (string->symbol s))]
    [else (error 'apply "symbol translation must be symbol or string: ~s" v)]))

(define (value->keyword v)
  (cond
    [(keyword? v) v]
    [(string? v)
     (define s (string-trim v))
     (define s* (if (string-prefix? s "#:") (substring s 2) s))
     (if (zero? (string-length s*))
         (error 'apply "empty keyword translation")
         (string->keyword s*))]
    [(symbol? v)
     (define s (symbol->string v))
     (string->keyword (if (string-prefix? s "#:") (substring s 2) s))]
    [else (error 'apply "keyword translation must be keyword/symbol/string: ~s" v)]))

(define (read-pending path)
  (call-with-input-file path
    (lambda (in)
      (define syms (read in))
      (define kws (read in))
      (values (if (hash? syms) syms (hash))
              (if (hash? kws) kws (hash))))))

(define (apply-pending pending-path base-pack out-path)
  (define-values (pending-syms pending-kws) (read-pending pending-path))
  (define-values (base-syms base-kws)
    (if base-pack (read-pack base-pack) (values (hash) (hash))))
  (define sym-table (make-hash (hash->list base-syms)))
  (define kw-table (make-hash (hash->list base-kws)))
  (define skipped 0)
  (for ([(en target) (in-hash pending-syms)])
    (when target
      (hash-set! sym-table (value->symbol target) en)))
  (for ([(en target) (in-hash pending-kws)])
    (when target
      (hash-set! kw-table (value->keyword target) en)))
  (set! skipped
        (+ (for/sum ([(k v) (in-hash pending-syms)] #:unless v) 1)
           (for/sum ([(k v) (in-hash pending-kws)] #:unless v) 1)))
  (define sym-list (sort (hash->list sym-table) symbol<? #:key car))
  (define kw-list (sort (hash->list kw-table) keyword<? #:key car))
  (define (emit out)
    (write (make-immutable-hash sym-list) out)
    (newline out)
    (write (make-immutable-hash kw-list) out)
    (newline out))
  (make-directory* (path-only (path->complete-path out-path)))
  (call-with-output-file out-path #:exists 'replace emit)
  (printf "wrote: ~a (~a symbols, ~a keywords, skipped ~a unfilled)\n"
          out-path (hash-count sym-table) (hash-count kw-table) skipped))

(module+ main
  (define from-pack (make-parameter #f))
  (define exclude-pack (make-parameter #f))
  (define sources (make-parameter '()))
  (define apply-file (make-parameter #f))
  (define out (make-parameter "-"))

  (command-line
   #:multi
   ["--from-pack" file "已有语言包：提取其中 EN 符号/关键字作为待填表"
    (from-pack file)]
   ["--exclude-pack" file "排除该语言包已经收录的 EN 符号/关键字"
    (exclude-pack file)]
   ["--sources" path "扫描 Racket 源码文件/目录（可重复）"
    (sources (cons path (sources)))]
   ["--apply" file "读取已填好的待填表，输出语言包数据文件"
    (apply-file file)]
   ["--out" file "输出路径（默认 stdout；--apply 时必填）"
    (out file)]
   #:args ()
   (void))

  (cond
    [(apply-file)
     (define out-path (out))
     (when (equal? out-path "-")
       (eprintf "--apply 需要 --out <pack.rktd>\n")
       (exit 1))
     (apply-pending (apply-file) (from-pack) out-path)]
    [(or (from-pack) (pair? (sources)))
     (define-values (base-syms base-kws)
       (cond
         [(from-pack) (pack-source-symbols (from-pack))]
         [else
          (define-values (ss ks) (scan-sources (sources)))
          (values (list->set ss) (list->set ks))]))
     (define-values (ex-syms ex-kws)
       (if (exclude-pack)
           (let-values ([(s k) (pack-source-symbols (exclude-pack))])
             (values s k))
           (values (set) (set))))
     (define syms (set-subtract base-syms ex-syms))
     (define kws (set-subtract base-kws ex-kws))
     ;; 回填已有语言包时，不要丢掉原有已翻译条目。
     (printf "pending: ~a symbols, ~a keywords\n"
             (set-count syms) (set-count kws))
     (write-pending (out) syms kws)]
    [else
     (eprintf "usage:\n")
     (eprintf "  gen:   --from-pack <pack.rktd> [--exclude-pack <pack.rktd>] [--out FILE|-]\n")
     (eprintf "         --sources <path> [--sources ...] [--exclude-pack <pack.rktd>] [--out FILE|-]\n")
     (eprintf "  apply: --apply <pending.rktd> [--from-pack <base.rktd>] --out <pack.rktd>\n")
     (exit 1)]))
