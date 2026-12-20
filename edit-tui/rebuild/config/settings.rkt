#lang racket

;;; edit-tui/rebuild/config/settings.rkt —— 读取源码 config/settings.rktd
;;;
;;; 配置是源码目录中的纯文本 S-expr，直接编辑、重启生效，不写入 workspace。
;;; 消费方只读取需要的字段；额外字段/插件项静默忽略。

(require racket/runtime-path)

(provide default-settings
         load-settings
         settings-ref
         settings-plugin-enabled?)

(define-runtime-path settings-file "../../config/settings.rktd")

(define default-plugin-flags
  (hash 'pair #t
        'indent #t
        'layout #t
        'resources #t
        'filetree #t
        'workspace #t
        'bracket-color #t
        'racket-color #t
        'c-color #t
        'completion #t
        'docs #t
        'bilingual #f))

(define default-settings
  (hash 'locale "en"
        'theme "default"
        'plugins default-plugin-flags
        'translation (hash 'target-language "zh-CN")))

(define (alist-get raw key default)
  (define p (and (list? raw) (assq key raw)))
  (if p (cdr p) default))

(define (name-value x)
  (cond
    [(and (symbol? x) (positive? (string-length (symbol->string x))))
     (symbol->string x)]
    [(and (string? x) (positive? (string-length x))) x]
    [else #f]))

(define (raw->settings form)
  (cond
    [(not (and (pair? form) (eq? (car form) 'config)))
     default-settings]
    [else
     (define fields (cdr form))
     (define locale (or (name-value (alist-get fields 'locale "en")) "en"))
     (define theme (or (name-value (alist-get fields 'theme "default")) "default"))
     (define raw-plugins (alist-get fields 'plugins '()))
     (define plugins
       (for/hash ([id (in-list (hash-keys default-plugin-flags))])
         (define v (alist-get raw-plugins id (hash-ref default-plugin-flags id)))
         (values id (if (boolean? v) v (hash-ref default-plugin-flags id)))))
     (define raw-trans (alist-get fields 'translation '()))
     (define target (or (name-value (alist-get raw-trans 'target-language "zh-CN"))
                        "zh-CN"))
     (hash 'locale locale
           'theme theme
           'plugins plugins
           'translation (hash 'target-language target))]))

(define (load-settings [file settings-file])
  (with-handlers ([exn:fail? (lambda (_) default-settings)])
    (with-input-from-file file
      (lambda ()
        (define x (read))
        (if (eof-object? x) default-settings (raw->settings x))))))

(define (settings-ref settings key default)
  (hash-ref settings key default))

(define (settings-plugin-enabled? settings id)
  (hash-ref (hash-ref settings 'plugins default-plugin-flags)
            id
            (hash-ref default-plugin-flags id #f)))
