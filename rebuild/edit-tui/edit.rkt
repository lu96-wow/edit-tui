#lang racket

;;; rebuild/edit-tui/edit.rkt —— 可运行终端入口

(require racket/cmdline
         racket/file
         racket/path
         racket/string
         "app/bootstrap.rkt"
         "app/plugins.rkt"
         "model/resource.rkt"
         "model/mode.rkt"
         "model/world.rkt"
         "model/query.rkt"
         "persist/io.rkt"
         "persist/snapshot.rkt"
         "host/tui.rkt")

(provide run-editor)

(define (strip-trailing-separator s)
  (let loop ([s s])
    (define n (string-length s))
    (if (and (> n 1)
             (or (char=? (string-ref s (sub1 n)) #\/)
                 (char=? (string-ref s (sub1 n)) #\\)))
        (loop (substring s 0 (sub1 n)))
        s)))

(define (workspace-root-argument arg)
  (define full (strip-trailing-separator (resource-normalize-path arg)))
  (define p (string->path full))
  (cond
    [(directory-exists? p) full]
    [(file-exists? p)
     (define-values (base _name _dir?) (split-path p))
     (strip-trailing-separator (resource-normalize-path base))]
    [else (error 'edit-tui "路径不存在：~a" full)]))

(define (run-editor [arg #f])
  (define root
    (cond
      [(not arg) (resource-normalize-path (current-directory))]
      [(file-exists? (string->path arg)) (workspace-root-argument arg)]
      [else (workspace-root-argument arg)]))
  (current-directory root)
  (define file (and arg (file-exists? (string->path arg)) (resource-normalize-path arg)))
  (define initial-text (if file (file->string file) ""))
  (define initial-name (if file (or (path->string (file-name-from-path (string->path file))) file) ""))
  (define-values (program world0)
    (bootstrap #:plugins (default-plugins root)
               #:services (default-services)
               #:workspace-root root
               #:initial-text initial-text
               #:initial-name initial-name
               #:initial-path file
               #:async? #t))
  (define sess-dir (default-session-dir root))
  (define sess-file (session-file-path sess-dir))
  (define saved (with-handlers ([exn:fail? (lambda (_) #f)])
                  (load-session-data sess-file)))
  (define world1
    (cond
      [(not saved) world0]
      [else
       (define-values (w ok?) (restore-world world0 saved))
       (if ok? w world0)]))
  (define final (run-tui program world1))
  (when (q-quit? final)
    (cond
      [(q-save-session? final)
       (with-handlers ([exn:fail? (lambda (_) #f)])
         (write-session-data! sess-dir (snapshot-world final)))]
      [(file-exists? sess-file)
       (with-handlers ([exn:fail? (lambda (_) #f)])
         (delete-file sess-file))]))
  final)

(module+ main
  (command-line
   #:program "edit-tui"
   #:args args
   (void (run-editor (and (pair? args) (car args))))))
