#lang racket

;;; edit-tui/rebuild/keymap/loader.rkt —— 读取源码 config/keymap/*.rktd（声明式文本）
;;;
;;; 每个功能一个 .rktd；命令、按键、scope、分组、多语言 help 写在同一个条目里。
;;; 读取/规范化只做纯数据转换；语法错误带文件名抛出。

(require racket/runtime-path)

(provide default-keymap-dir
         load-keymap-modules
         load-keymap-file)

(define-runtime-path default-keymap-dir "../../config/keymap")

(define (field entry key [default #f])
  (define p (and (list? entry) (assq key entry)))
  (if p (cdr p) default))

(define (locale-map raw)
  (cond
    [(hash? raw) raw]
    [(list? raw)
     (for/hash ([kv (in-list raw)]
                #:when (and (pair? kv) (symbol? (car kv)) (string? (cdr kv))))
       (values (symbol->string (car kv)) (cdr kv)))]
    [else (hash)]))

(define (norm-keys raw)
  (cond
    [(string? raw) (list raw)]
    [(list? raw) raw]
    [else raw]))

(define (read-form file)
  (with-handlers ([exn:fail?
                   (lambda (e)
                     (error 'keymap-loader "读取 ~a 失败：~a" file (exn-message e)))])
    (with-input-from-file file
      (lambda ()
        (define x (read))
        (if (eof-object? x)
            (error 'keymap-loader "keymap 文件为空：~a" file)
            x)))))

(define (parse-command-entry feature gid order entry file)
  (define command (field entry 'command))
  (define scope (field entry 'scope))
  (define keys (norm-keys (field entry 'keys '())))
  (define help (locale-map (field entry 'help '())))
  (unless (symbol? command)
    (error 'keymap-loader "~a: group ~a 的 command 必须是 symbol：~s" file gid entry))
  (unless (symbol? scope)
    (error 'keymap-loader "~a: 命令 ~a 的 scope 必须是 symbol" file command))
  (hash 'id command
        'command command
        'scope scope
        'keys keys
        'feature feature
        'group gid
        'order order
        'help help))

(define (parse-keymap-form form file)
  (unless (and (pair? form) (eq? (car form) 'keymap))
    (error 'keymap-loader "~a: 顶层必须是 (keymap ...)" file))
  (define fields (cdr form))
  (define feature (field fields 'feature))
  (define plugin (field fields 'plugin #f))
  (unless (symbol? feature)
    (error 'keymap-loader "~a: feature 必须是 symbol" file))
  (unless (or (not plugin) (symbol? plugin))
    (error 'keymap-loader "~a: plugin 必须是 symbol 或 #f" file))
  (define raw-groups (field fields 'groups '()))
  (define groups '())
  (define bindings '())
  (for ([g (in-list raw-groups)])
    (define gid (field g 'id))
    (define order (field g 'order 0))
    (define title (locale-map (field g 'title '())))
    (define notes-raw (field g 'notes #f))
    (define notes (and notes-raw (locale-map notes-raw)))
    (unless (symbol? gid)
      (error 'keymap-loader "~a: group 缺少 symbol id" file))
    (set! groups
          (append groups
                  (list (hash 'id gid
                              'order order
                              'title title
                              'notes notes))))
    (define cmds (field g 'commands '()))
    (for ([cmd (in-list cmds)] [i (in-naturals)])
      (set! bindings
            (append bindings
                    (list (parse-command-entry feature gid i cmd file))))))
  (hash 'feature feature
        'plugin plugin
        'groups groups
        'bindings bindings))

(define (load-keymap-file file)
  (parse-keymap-form (read-form file) file))

(define (load-keymap-modules [dir default-keymap-dir])
  (define index-file (build-path dir "index.rktd"))
  (define form (read-form index-file))
  (unless (and (pair? form) (eq? (car form) 'keymap-index))
    (error 'keymap-loader "~a: 顶层必须是 (keymap-index ...)" index-file))
  (for/list ([entry (in-list (cdr form))]
             #:when (and (list? entry) (pair? entry)))
    (define file (field entry 'file))
    (unless (string? file)
      (error 'keymap-loader "~a: keymap index 项缺少 file" index-file))
    (load-keymap-file (build-path dir file))))
