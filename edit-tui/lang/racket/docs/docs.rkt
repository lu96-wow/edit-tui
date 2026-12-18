#lang racket

;;; edit-tui/lang/racket/docs/docs.rkt —— 标识符 → 文档（DrRacket 式：bluebox 优先，HTML 兜底）
;;;
;;; 与 DrRacket 的 check-syntax 蓝框同一套数据：
;;;   setup/xref         按 (模块 符号) 反查定义 tag（会跟到 re-export 的原始定义）
;;;   scribble/blueboxes 取 bluebox 字符串（类别 + 签名 / 契约，已排版对齐）
;;;
;;; bluebox 拿不到时（如 linked 包的文档不在搜索目录），再用 xref 给出的 HTML 路径
;;; 抽正文（lang/doc-html）。DrRacket 浮层本身只画 bluebox，但为了对齐
;;; racket-langserver 的 hover，这里多一层 HTML 正文兜底。
;;;
;;; 本文件只认「标识符 + 候选模块」，不认识 app / editor；候选模块由 lang/source 给出。
;;; 结果全量缓存（tag → doc），xref 懒加载。

(provide (struct-out doc) docs-for docs-local doc->text doc->result result->doc)

(require racket/list racket/string racket/path
         (only-in setup/xref load-collections-xref)
         (only-in scribble/xref xref-binding->definition-tag xref-tag->path+anchor)
         (only-in scribble/blueboxes make-blueboxes-cache fetch-blueboxes-strs)
         "doc-html.rkt"
         "../parse/workspace.rkt")

;; name      : string        查的名字
;; signature : string / #f   bluebox 全部字符串（类别 + 签名 / 契约），已对齐
;; body      : string / #f   HTML 文档页抽出的正文（markdown）；bluebox 缺失时含签名
(struct doc (name signature body) #:transparent)

;;; ================= 查（按模块列表） =================
;;;
;;; 不在模块级持有可变缓存：一次 docs-for 内用局部缓存，shell / worker 需要长期缓存时
;;; 显式持有并按 (id, modules) 存结果；纯函数语义不依赖隐藏状态。

(define (cache-get cache key make)
  (if (not cache)
      (make)
      (if (hash-has-key? cache key)
          (hash-ref cache key)
          (let ([v (make)]) (hash-set! cache key v) v))))

;; 在候选模块里找一个导出该名字的模块，返回它的定义 tag（#f = 找不到）。
(define (tag-for id mods xref)
  (for/or ([m (in-list mods)])
    (with-handlers ([exn:fail? (λ (_) #f)])
      (xref-binding->definition-tag xref (list m id) #f))))

;; id : string。mods : (listof module-path)。返回 doc 或 #f。
;; cache : 可选的 shell / worker 持有可变 hash；#f = 不缓存。
(define (docs-for id #:modules [mods '()] #:cache [cache #f])
  (define xref (cache-get cache 'xref (lambda () (load-collections-xref))))
  (define id* (string->symbol id))
  (define tag (tag-for id* mods xref))
  (and tag
       (cache-get cache (cons 'doc tag)
                  (lambda ()
                    (define sig (tag->bluebox tag xref cache))
                    (define body (tag->html-body tag (not sig) cache))
                    (doc id sig body)))))

(define (fetch-strs tag cache)
  (with-handlers ([exn:fail? (λ (_) #f)])
    (fetch-blueboxes-strs tag #:blueboxes-cache cache)))

;; tag 的 HTML 所在目录（同目录通常就有 blueboxes.rktd）。
(define (tag-dir tag xref)
  (define path
    (with-handlers ([exn:fail? (λ (_) #f)])
      (define-values (p _a) (xref-tag->path+anchor xref tag))
      p))
  (and (path? path)
       (let-values ([(d _f _m) (split-path path)]) d)))

;; bluebox 全部字符串（DrRacket 也是整个列表都显示）；取不到 → #f。
(define (tag->bluebox tag xref cache)
  (define root-cache
    (cache-get cache 'bluebox-root-cache (lambda () (make-blueboxes-cache #t))))
  (define bbs
    (or (fetch-strs tag root-cache)
        (let* ([dir (tag-dir tag xref)])
          (and dir
               (file-exists? (build-path dir "blueboxes.rktd"))
               (let ([dcache (cache-get cache (cons 'bluebox-dir dir)
                                        (lambda ()
                                          (make-blueboxes-cache
                                           #t #:blueboxes-dirs (list dir))))])
                 (fetch-strs tag dcache))))))
  (and (pair? bbs) (string-join bbs "\n")))

;; bluebox 缺失时，由 HTML 文档页抽正文。有 bluebox 就不重复带签名（#:include-signature? #f）。
(define (tag->html-body tag include-signature? cache)
  (define uri (docs-uri-for-tag tag #:cache cache))
  (define body
    (and uri
         (with-handlers ([exn:fail? (λ (_) #f)])
           (extract-documentation-for-selected-element
            uri #:include-signature? include-signature? #:cache cache))))
  (and (string? body) (non-empty-string? body) body))

;;; ================= workspace 本地文档 =================
;;;
;;; 跨 buffer 的本地定义：先当前 buffer，再直接 require 的本地 buffer，
;;; 最后其它已打开 buffer。返回 doc 值，调用方不需要知道来源 buffer。
(define (docs-local ws id name)
  (define hit (workspace-local-def ws id name))
  (and hit
       (doc (format "~a" name) (cdr hit) #f)))

;;; ================= 展示 =================

;; 浮窗内容：bluebox 签名优先；正文（HTML）接在后面。
;; 无签名时正文自带签名（include-signature? #t），不再重复打印名字。
(define (doc->text d)
  (define sig (doc-signature d))
  (define body (doc-body d))
  (string-append
   (cond [sig sig]
         [body ""]
         [else (doc-name d)])
   (if body (string-append (if sig "\n\n" "") body) "")
   "\n"))

;;; ================= 跨 place 编解码（结果只用普通 list，避免 struct 身份问题） =================

(define (doc->result d) (and d (list (doc-name d) (doc-signature d) (doc-body d))))
(define (result->doc r) (and r (apply doc r)))
