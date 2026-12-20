#lang racket

;;; edit-tui/lang/racket/bilingual/translate.rkt —— 双语翻译器 + 语言包加载
;;;
;;; token 级 1:1 行映射：
;;;   · 只替换 symbol / keyword token，不碰字符串 / 注释 / 空白；
;;;   · 每行独立翻译，行号一一对应；
;;;   · 整词词典命中优先；未命中时按原标识符的符号骨架做组合翻译，
;;;     保留 `-` / `/` / `?` / `!` / `->` / `#%` 等原语法结构，逐段
;;;     查出贴合原义的译文后再按原样拼回；有未知段则整个 token 原样保留。
;;;
;;; 数据来源：
;;;   data/<target-language>.rktd（如 data/zh-CN.rktd）
;;;     第一行：目标语言 symbol -> EN symbol
;;;     第二行：目标语言 keyword -> EN keyword
;;;   每个 language-pack 声明 id / target-language / version / 数据文件 / 兜底规则。
;;;
;;; 运行时反转成 EN -> CN 做正向翻译；CN -> EN 直接用于反译。

(require racket/file
         racket/runtime-path
         (only-in "../api.rkt"
                  tokenize-line
                  empty-lex-state
                  token-kind
                  token-start
                  token-end
                  keyword-category)
         (except-in "model.rkt" pair?))

(provide default-translator
         default-translator-id
         translator-for-id
         translator-for-target-language
         make-translator
         translator-rules->translator
         translator-with-overrides)

(struct rule (id source target) #:transparent)

(define default-translator-id 'zh-racket)

;; 兜底用：语言包数据文件缺失 / 损坏时仍然有基本翻译。
(define zh-CN-fallback-rules
  (list
   (rule 'define "define" "定义")
   (rule 'define-values "define-values" "定义-值")
   (rule 'lambda "lambda" "匿名函数")
   (rule 'let "let" "局部绑定")
   (rule 'let* "let*" "局部绑定*")
   (rule 'letrec "letrec" "递归绑定")
   (rule 'if "if" "如果")
   (rule 'cond "cond" "条件")
   (rule 'else "else" "否则")
   (rule 'begin "begin" "顺序执行")
   (rule 'set! "set!" "赋值!")
   (rule 'require "require" "引入")
   (rule 'provide "provide" "提供")
   (rule 'struct "struct" "结构")
   (rule 'match "match" "匹配")
   (rule 'and "and" "且")
   (rule 'or "or" "或")
   (rule 'not "not" "非")
   (rule 'map "map" "映射")
   (rule 'filter "filter" "过滤")
   (rule 'foldl "foldl" "左折叠")
   (rule 'foldr "foldr" "右折叠")
   (rule 'null? "null?" "空?")
   (rule 'cons "cons" "构造序对")
   (rule 'car "car" "取首")
   (rule 'cdr "cdr" "取尾")
   (rule 'list "list" "列表")))

;;; ════════════════ face ════════════════

(define explicit-faces
  (hash "define" 'bilingual-keyword
        "define-values" 'bilingual-keyword
        "lambda" 'bilingual-keyword
        "let" 'bilingual-keyword
        "let*" 'bilingual-keyword
        "letrec" 'bilingual-keyword
        "struct" 'bilingual-keyword
        "match" 'bilingual-keyword
        "cond" 'bilingual-keyword
        "if" 'bilingual-control
        "else" 'bilingual-control
        "begin" 'bilingual-control
        "and" 'bilingual-control
        "or" 'bilingual-control
        "not" 'bilingual-control
        "require" 'bilingual-module
        "provide" 'bilingual-module
        "set!" 'bilingual-binding
        "map" 'bilingual-function
        "filter" 'bilingual-function
        "foldl" 'bilingual-function
        "foldr" 'bilingual-function
        "null?" 'bilingual-function
        "cons" 'bilingual-function
        "car" 'bilingual-function
        "cdr" 'bilingual-function
        "list" 'bilingual-function))

(define (han-char? c)
  (or (<= #x4E00 (char->integer c) #x9FFF)
      (<= #x3400 (char->integer c) #x4DBF)
      (<= #xF900 (char->integer c) #xFAFF)))

(define (latin-char? c)
  (or (<= #x41 (char->integer c) #x5A)
      (<= #x61 (char->integer c) #x7A)
      (<= #xC0 (char->integer c) #x24F)))

;; 不依赖完整 locale 字符串：按 Unicode 字符判断文字体系。
;; 任意中文（Han）字符 -> zh；任意拉丁字母 -> en。
;; 这里只做语言族识别；是否存在对应语言包由 language-packs registry 决定。
(define (language-family-of-text s)
  (cond
    [(not (string? s)) #f]
    [(for/or ([c (in-string s)]) (han-char? c)) 'zh]
    [(for/or ([c (in-string s)]) (latin-char? c)) 'en]
    [else #f]))

(define (en-face en)
  (define s (symbol->string en))
  (or (hash-ref explicit-faces s #f)
      (case (keyword-category s)
        [(def macro) 'bilingual-keyword]
        [(control) 'bilingual-control]
        [(binding) 'bilingual-binding]
        [(module) 'bilingual-module]
        [else #f])))

(define (rule-face id)
  (en-face id))

;;; ════════════════ 符号骨架 / 组合翻译 ════════════════

;; 标识符里的“词”字符：Unicode 字母（含汉字）与数字；其余都视为语法符号，
;; 例如 `-` `/` `?` `!` `->` `*/` `#%` `:` `_`。
(define (word-char? c)
  (or (char-alphabetic? c) (char-numeric? c)))

(define (all-digits? s)
  (and (string? s)
       (positive? (string-length s))
       (for/and ([c (in-string s)]) (char-numeric? c))))

;; → (listof (cons 'word|'punct string))，保留原始顺序与每个符号串。
(define (split-structure s)
  (define n (string-length s))
  (let loop ([i 0] [acc '()])
    (cond
      [(>= i n) (reverse acc)]
      [else
       (define w? (word-char? (string-ref s i)))
       (define j
         (let scan ([k (add1 i)])
           (if (and (< k n)
                    (eq? (word-char? (string-ref s k)) w?))
               (scan (add1 k))
               k)))
       (loop j
             (cons (cons (if w? 'word 'punct)
                         (substring s i j))
                   acc))])))

(define (punct-chunks parts)
  (for/list ([p (in-list parts)] #:when (eq? (car p) 'punct))
    (cdr p)))

(define (word-chunks parts)
  (for/list ([p (in-list parts)] #:when (eq? (car p) 'word))
    (cdr p)))

;; 高频构词片段的人工校正表。优先于从整词语言包反推的片段表，保证
;; 组合词翻译不是生硬的逐字直译。
(define core-component-pairs
  '(("add" . "添加")
    ("all" . "全部")
    ("append" . "追加")
    ("apply" . "应用")
    ("arg" . "参数")
    ("args" . "参数")
    ("array" . "数组")
    ("bool" . "布尔")
    ("boolean" . "布尔")
    ("buffer" . "缓冲区")
    ("byte" . "字节")
    ("bytes" . "字节串")
    ("call" . "调用")
    ("cancel" . "取消")
    ("char" . "字符")
    ("check" . "检查")
    ("class" . "类")
    ("clear" . "清除")
    ("close" . "关闭")
    ("cmd" . "命令")
    ("command" . "命令")
    ("complete" . "补全")
    ("config" . "配置")
    ("copy" . "复制")
    ("count" . "计数")
    ("create" . "创建")
    ("current" . "当前")
    ("data" . "数据")
    ("debug" . "调试")
    ("default" . "默认")
    ("del" . "删除")
    ("delete" . "删除")
    ("dir" . "目录")
    ("directory" . "目录")
    ("doc" . "文档")
    ("docs" . "文档")
    ("drop" . "丢弃")
    ("empty" . "空")
    ("end" . "结束")
    ("entry" . "条目")
    ("error" . "错误")
    ("even" . "偶数")
    ("exact" . "精确")
    ("exists" . "存在")
    ("exit" . "退出")
    ("false" . "假")
    ("file" . "文件")
    ("filter" . "过滤")
    ("find" . "查找")
    ("first" . "第一")
    ("flag" . "标志")
    ("foldl" . "左折叠")
    ("foldr" . "右折叠")
    ("for" . "遍历")
    ("format" . "格式化")
    ("frame" . "帧")
    ("from" . "从")
    ("get" . "获取")
    ("global" . "全局")
    ("hash" . "哈希")
    ("hide" . "隐藏")
    ("host" . "主机")
    ("in" . "在")
    ("index" . "索引")
    ("info" . "信息")
    ("input" . "输入")
    ("insert" . "插入")
    ("install" . "安装")
    ("int" . "整数")
    ("integer" . "整数")
    ("item" . "项")
    ("join" . "连接")
    ("key" . "键")
    ("last" . "最后")
    ("length" . "长度")
    ("line" . "行")
    ("list" . "列表")
    ("load" . "加载")
    ("local" . "局部")
    ("log" . "日志")
    ("make" . "创建")
    ("map" . "映射")
    ("match" . "匹配")
    ("max" . "最大值")
    ("min" . "最小值")
    ("mode" . "模式")
    ("module" . "模块")
    ("name" . "名称")
    ("new" . "新建")
    ("next" . "下一个")
    ("none" . "无")
    ("not" . "非")
    ("number" . "数字")
    ("odd" . "奇数")
    ("open" . "打开")
    ("option" . "选项")
    ("options" . "选项")
    ("or" . "或")
    ("output" . "输出")
    ("package" . "包")
    ("pair" . "序对")
    ("param" . "参数")
    ("parameter" . "参数")
    ("parse" . "解析")
    ("path" . "路径")
    ("plugin" . "插件")
    ("port" . "端口")
    ("prev" . "上一个")
    ("print" . "打印")
    ("process" . "进程")
    ("provide" . "提供")
    ("read" . "读取")
    ("ref" . "引用")
    ("remove" . "移除")
    ("rename" . "重命名")
    ("replace" . "替换")
    ("require" . "引入")
    ("reset" . "重置")
    ("resolve" . "解析")
    ("result" . "结果")
    ("root" . "根")
    ("run" . "运行")
    ("save" . "保存")
    ("search" . "查找")
    ("select" . "选择")
    ("show" . "显示")
    ("size" . "大小")
    ("sort" . "排序")
    ("source" . "源")
    ("split" . "拆分")
    ("start" . "开始")
    ("stop" . "停止")
    ("string" . "字符串")
    ("symbol" . "符号")
    ("syntax" . "语法")
    ("system" . "系统")
    ("target" . "目标")
    ("temp" . "临时")
    ("test" . "测试")
    ("text" . "文本")
    ("thread" . "线程")
    ("time" . "时间")
    ("to" . "到")
    ("trim" . "修剪")
    ("true" . "真")
    ("type" . "类型")
    ("update" . "更新")
    ("user" . "用户")
    ("valid" . "有效")
    ("value" . "值")
    ("values" . "值")
    ("vector" . "向量")
    ("view" . "视图")
    ("warning" . "警告")
    ("window" . "窗口")
    ("with" . "带")
    ("word" . "词")
    ("workspace" . "工作区")
    ("write" . "写入")
    ("zero" . "零")))

(define core-component-forward
  (for/hash ([entry (in-list core-component-pairs)])
    (values (car entry) (cdr entry))))

(define core-component-inverse
  (for/fold ([h (hash)]) ([entry (in-list (reverse core-component-pairs))])
    (define en (car entry))
    (define cn (cdr entry))
    (if (hash-has-key? h cn)
        h
        (hash-set h cn en))))

;; 从整词映射中反推片段映射：只采用符号骨架完全一致的条目，按出现次数
;; 投票选择片段译文；人工表 core-component-forward 优先，不被覆盖。
(define (derive-component-map full-map seeds)
  (define votes (make-hash))
  (for ([(src v) (in-hash full-map)])
    (define dst (car v))
    (when (and (string? src) (string? dst))
      (define sp (split-structure src))
      (define dp (split-structure dst))
      (define sw (word-chunks sp))
      (define dw (word-chunks dp))
      (when (and (pair? sw)
                 (= (length sw) (length dw))
                 (equal? (punct-chunks sp) (punct-chunks dp)))
        (for ([a (in-list sw)] [b (in-list dw)])
          (when (and (> (string-length a) 1)
                     (not (all-digits? a))
                     (> (string-length b) 0))
            (define h (hash-ref votes a (hash)))
            (hash-set! votes a (hash-set h b (add1 (hash-ref h b 0)))))))))
  (for/fold ([result seeds]) ([src (in-list (sort (hash-keys votes) string<?))])
    (cond
      [(hash-has-key? result src) result]
      [else
       (define choices
         (sort (hash->list (hash-ref votes src))
               (lambda (a b)
                 (or (> (cdr a) (cdr b))
                     (and (= (cdr a) (cdr b))
                          (string<? (car a) (car b)))))))
       (hash-set result src (caar choices))])))

;; 语言层保持纯函数：组件表随 translator 构造一起生成，不持有模块级缓存。
(define (forward-component-map forward)
  (derive-component-map forward core-component-forward))

(define (inverse-component-map inverse)
  (derive-component-map inverse core-component-inverse))

;; 逐段翻译一个未整词命中的 token；任何一段查不到就整个 token 保持原样，
;; 这样用户自定义名字不会被误译，同时已识别组合词保留原符号骨架。
(define (translate-composed token component-map)
  (define parts (split-structure token))
  (and (pair? (word-chunks parts))
       ;; 纯单词的未知 token 保持原样（用户自定义名字不误译）；只对带
       ;; 语法分隔符的组合标识符做分段翻译，并按原符号骨架拼回。
       (for/or ([p (in-list parts)]) (eq? (car p) 'punct))
       (let loop ([ps parts] [out '()] [changed? #f])
         (cond
           [(null? ps)
            (and changed? (apply string-append (reverse out)))]
           [else
            (define p (car ps))
            (define s (cdr p))
            (cond
              [(eq? (car p) 'punct)
               (loop (cdr ps) (cons s out) changed?)]
              [(all-digits? s)
               (loop (cdr ps) (cons s out) changed?)]
              [else
               (define tr (hash-ref component-map s #f))
               (and tr
                    (loop (cdr ps) (cons tr out)
                          (or changed? (not (string=? tr s)))))])]))))

(define (lookup-token token mapping component-map)
  (define hit (hash-ref mapping token #f))
  (cond
    [hit hit]
    [else
     (define composed (translate-composed token component-map))
     (and composed (cons composed #f))]))

;;; ════════════════ 行内替换 ════════════════

;; mapping       : hash token-string -> (cons replacement (or/c face #f))
;; component-map : 片段映射，用于未整词命中的组合词（保留原符号骨架）
;; source-faces  : (vectorof (or/c #f symbol? face?)) | #f
;;                 源行逐字符 face；提供时 mirror 按词沿用源的语法 / 同词 /
;;                 注释 / 字符串 / 括号等属性。
;; → (values text spans)
;;   spans 位置基于输出 text 的字符索引，不依赖 source 列。
(define (replace-symbols line mapping component-map [source-faces #f])
  (define-values (_state tokens) (tokenize-line empty-lex-state line))
  (define out '())
  (define out-len 0)
  (define spans '())
  ;; 整行完全没着色时，保持旧的 translator 显式 face 兜底；只要源行有
  ;; 任何非 #f face，就以源属性为准，包括某个 token 自己就是 #f 的情况。
  (define line-colored?
    (and source-faces
         (for/or ([face (in-vector source-faces)]) face)))
  (define (emit! s)
    (set! out (cons s out))
    (set! out-len (+ out-len (string-length s))))
  (define (source-face i)
    (and source-faces
         (< i (vector-length source-faces))
         (vector-ref source-faces i)))
  (define (add-span! start end face)
    (when (and face (> end start))
      (set! spans (cons (list start end face) spans))))
  ;; 未翻译的源区间逐字符复制源 face；相邻同 face 合并成一个 span。
  (define (emit-source! start end)
    (cond
      [(>= start end) (void)]
      [(not source-faces) (emit! (substring line start end))]
      [else
       (let loop ([i start] [run-start start] [run-face (source-face start)])
         (cond
           [(= i end)
            (add-span! out-len (+ out-len (- end run-start)) run-face)
            (emit! (substring line run-start end))]
           [(equal? (source-face i) run-face)
            (loop (add1 i) run-start run-face)]
           [else
            (add-span! out-len (+ out-len (- i run-start)) run-face)
            (emit! (substring line run-start i))
            (loop i i (source-face i))]))]))
  (define pos 0)
  (for ([tok (in-list tokens)])
    (define s (token-start tok))
    (define e (token-end tok))
    (when (> s pos)
      (emit-source! pos s))
    (define text (substring line s e))
    (define mapped
      (and (eq? (token-kind tok) 'symbol)
           (lookup-token text mapping component-map)))
    (define replacement (if mapped (car mapped) text))
    (cond
      [mapped
       ;; 翻译后的词沿用源 token 的 face（取 token 内第一个非 #f 值）。
       ;; 源行有颜色但该 token 无颜色时也保持无颜色，不再强行加
       ;; bilingual-*，这样 mirror 与源逐词一致。
       (define face
         (cond
           [line-colored?
            (let loop ([i s])
              (and (< i e)
                   (or (source-face i) (loop (add1 i)))))]
           [else (cdr mapped)]))
       (add-span! out-len (+ out-len (string-length replacement)) face)
       (emit! replacement)]
      [else (emit-source! s e)])
    (set! pos e))
  (when (< pos (string-length line))
    (emit-source! pos (string-length line)))
  (values (apply string-append (reverse out)) (reverse spans)))

(define (text-only mapping component-map line)
  (define-values (text _spans) (replace-symbols line mapping component-map))
  text)

;;; ════════════════ translator 构造 ════════════════

(define (translator-maps->translator id version forward inverse)
  (define forward-comp (forward-component-map forward))
  (define inverse-comp (inverse-component-map inverse))
  (translator id version
              forward inverse
              (lambda (line) (text-only forward forward-comp line))
              (lambda (line [source-faces #f])
                (replace-symbols line forward forward-comp source-faces))
              (lambda (line) (text-only inverse inverse-comp line))))

;; 在静态 translator 上叠加动态词典。动态 map 形状与 translator 内部 map 一致：
;;   forward : EN string -> (cons CN string face)
;;   inverse : CN string -> (cons EN string #f)
(define (hash-overlay base over)
  (for/fold ([h (make-immutable-hash (hash->list base))])
            ([(k v) (in-hash over)])
    (hash-set h k v)))

(define (translator-with-overrides base dynamic-forward dynamic-inverse
                                  #:version [version (translator-version base)])
  (translator-maps->translator
   (translator-id base)
   version
   (hash-overlay (translator-forward base) dynamic-forward)
   (hash-overlay (translator-inverse base) dynamic-inverse)))

(define (rules->maps rules)
  (values
   (for/fold ([h (hash)]) ([r (in-list rules)])
     (hash-set h (rule-source r)
               (cons (rule-target r) (rule-face (rule-id r)))))
   (for/fold ([h (hash)]) ([r (in-list rules)])
     (hash-set h (rule-target r) (cons (rule-source r) #f)))))

(define (translator-rules->translator id version rules)
  (define-values (forward inverse) (rules->maps rules))
  (translator-maps->translator id version forward inverse))

(define (make-translator #:id id #:version [version 'v1] #:rules rules)
  (translator-rules->translator id version rules))

;;; ════════════════ 数据表 ════════════════

(struct language-pack (id target-language version data-file fallback-rules) #:transparent)

(define-runtime-path zh-CN-data "data/zh-CN.rktd")

(define language-packs
  (list (language-pack default-translator-id "zh-CN" 'v2
                       zh-CN-data zh-CN-fallback-rules)))

(define (read-translation-data path)
  (call-with-input-file path
    (lambda (in)
      (define id-table (read in))
      (define kw-table (read in))
      (values (if (hash? id-table) id-table (hash))
              (if (hash? kw-table) kw-table (hash))))))

;; id-table : CN symbol -> EN symbol
;; kw-table : CN keyword -> EN keyword
(define (tables->maps id-table kw-table)
  (define forward (make-hash))
  (define inverse (make-hash))

  ;; 按 CN key 排序，保证同一 EN 有多个 CN 时选择稳定。
  (for ([entry (in-list (sort (hash->list id-table) symbol<? #:key car))])
    (define cn (symbol->string (car entry)))
    (define en (cdr entry))
    (define en-s (symbol->string en))
    (hash-set! inverse cn (cons en-s #f))
    (hash-set! forward en-s (cons cn (en-face en))))

  (for ([entry (in-list (sort (hash->list kw-table) keyword<? #:key car))])
    (define cn (string-append "#:" (keyword->string (car entry))))
    (define en (string-append "#:" (keyword->string (cdr entry))))
    (hash-set! inverse cn (cons en #f))
    (hash-set! forward en (cons cn #f)))

  (values forward inverse))

(define (load-translator-for-pack pack)
  (define id (language-pack-id pack))
  (define data-file (language-pack-data-file pack))
  (define fallback-rules (language-pack-fallback-rules pack))
  (cond
    [(file-exists? data-file)
     (with-handlers ([exn:fail?
                      (lambda (_)
                        (translator-rules->translator id 'v1 fallback-rules))])
       (define-values (id-table kw-table)
         (read-translation-data data-file))
       (define-values (forward inverse)
         (tables->maps id-table kw-table))
       (translator-maps->translator
        id (language-pack-version pack) forward inverse))]
    [else
     (translator-rules->translator id 'v1 fallback-rules)]))

;; 语言包在模块加载时解析为不可变 registry；不持有可变 cache。
(define translators-by-id
  (for/hash ([pack (in-list language-packs)])
    (values (language-pack-id pack) (load-translator-for-pack pack))))

(define (translator-for-id id)
  (hash-ref translators-by-id id #f))

(define (locale-tag-family s)
  (define lower (string-downcase s))
  (cond
    [(regexp-match? #px"^zh([-_]|$)" lower) 'zh]
    [(regexp-match? #px"^en([-_]|$)" lower) 'en]
    [else #f]))

;; 支持精确 target-language、locale 前缀，以及按 Unicode 文字体系识别：
;; "中文"/"简体中文" 等含中文字符的值 -> zh 语言族，再匹配 registry 中对应语言包。
(define (translator-for-target-language target-language)
  (define raw (format "~a" target-language))
  (define exact
    (for/first ([p (in-list language-packs)]
                #:when (string-ci=? (format "~a" (language-pack-target-language p)) raw))
      p))
  (define family
    (or (locale-tag-family raw)
        (language-family-of-text raw)))
  (define pack
    (or exact
        (and family
             (for/first ([p (in-list language-packs)]
                         #:when (equal?
                                 (or (locale-tag-family (language-pack-target-language p))
                                     (language-family-of-text
                                      (language-pack-target-language p)))
                                 family))
               p))))
  (and pack (hash-ref translators-by-id (language-pack-id pack) #f)))

(define default-translator
  (translator-for-id default-translator-id))
