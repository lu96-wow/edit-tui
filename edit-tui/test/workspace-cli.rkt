#lang racket

;;; 命令行参数：文件夹直接作为 root；文件使用所在文件夹。

(require rackunit
         racket/file
         racket/path
         "../edit.rkt")

(define root (make-temporary-directory))
(define file (build-path root "demo.c"))
(display-to-file "int main(void) { return 0; }
" file #:exists 'replace)

(define root-str (path->string (simplify-path root)))
(define file-str (path->string file))

(check-equal? (workspace-root-argument root-str) root-str)
(check-equal? (workspace-root-argument file-str) root-str)
(check-equal? (workspace-root-argument (string-append root-str "/")) root-str)

(check-exn exn:fail?
           (λ () (workspace-root-argument
                  (path->string (build-path root "missing.txt")))))

(delete-directory/files root)
(displayln "edit-tui/test/workspace-cli.rkt: ok")
