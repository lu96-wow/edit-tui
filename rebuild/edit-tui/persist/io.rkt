#lang racket

;;; rebuild/edit-tui/persist/io.rkt —— session 文件读写（shell 边界）

(require racket/file
         racket/path
         "snapshot.rkt")

(provide default-session-dir
         session-file-path
         load-session-data
         write-session-data!)

(define (default-session-dir root)
  (path->string (build-path root ".editdata")))

(define (session-file-path dir)
  (path->string (build-path dir "session.rktd")))

(define (load-session-data file)
  (and (file-exists? file)
       (with-input-from-file file read)))

(define (write-session-data! dir data)
  (make-directory* dir)
  (with-output-to-file (session-file-path dir)
    (lambda () (write data))
    #:exists 'truncate)
  (void))
