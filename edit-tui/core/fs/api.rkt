#lang racket

;;; edit-tui/core/fs/api.rkt —— 通用文件系统只读能力（纯接口面）
;;;
;;; core 提供文件资源/文件系统只读能力；插件只调用这些能力，不自己实现
;;; 与具体面板耦合的 IO。写文件仍通过 effect + workflow。

(require racket/file
         racket/path)

(provide fs-list-directory
         fs-directory-exists?
         fs-file-exists?
         fs-link-exists?)

(define (fs-list-directory dir)
  (directory-list (if (path? dir) dir (string->path dir))))

(define (fs-directory-exists? path)
  (directory-exists? (if (path? path) path (string->path path))))

(define (fs-file-exists? path)
  (file-exists? (if (path? path) path (string->path path))))

(define (fs-link-exists? path)
  (link-exists? (if (path? path) path (string->path path))))
