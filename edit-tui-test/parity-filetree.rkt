#lang racket

(require rackunit
         racket/file
         racket/path
         racket/string
         "../edit-tui/app/bootstrap.rkt"
         "../edit-tui/core/model/world.rkt"
         "../edit-tui/core/model/query.rkt"
         "../edit-tui/core/model/program.rkt"
         "../edit-tui/plugins/filetree.rkt"
         "../edit-tui/plugins/layout.rkt"
         "../edit-tui/host/services.rkt"
         "../edit-tui/host/effects.rkt"
         "../edit-tui/core/ops/surface.rkt"
         "../edit-tui/core/api.rkt")

(define root (make-temporary-directory))
(define (write-file rel text)
  (define p (build-path root rel))
  (make-directory* (path-only p))
  (display-to-file text p #:exists 'truncate))
(write-file "alpha.txt" "a")
(write-file ".hidden" "h")
(write-file "dir/beta-alpha.txt" "b")
(write-file "dir/deep/gamma.txt" "g")

(define-values (program w0)
  (bootstrap #:initial-text "" #:initial-name "" #:initial-resource? #f
             #:workspace-root root
             #:plugins (list layout-plugin
                             (make-filetree-plugin #:root root))
             #:services (host-extra-services)
             #:screen (rect 0 0 60 20)))
(define caps (make-caps program))

(define (run w events)
  (run-headless program w events #:max-steps 500))

(define (ft-view-text w) (q-view-text w (q-display-view-id-for w 'filetree 'main)))
(define (ft-state* w) (world-plugin-state w 'filetree))

;; 聚焦 sidebar；首次 scan job 走 service 完成。
(define w1
  (run w0 (list (list 'key (key 'x 'ctrl))
                (list 'key (key 'left)))))
(check-equal? (q-focus-pane-kind w1) 'sidebar)
(define text1 (ft-view-text w1))
(check-true (string-contains? text1 "alpha.txt"))
(check-true (string-contains? text1 "dir"))
(check-false (string-contains? text1 ".hidden"))
(check-false (string-contains? text1 "beta-alpha.txt"))

;; C-h 显示隐藏文件；refresh scan 后出现 .hidden。
(define w2 (run w1 (list (list 'key (key 'h 'ctrl)))))
(check-true (string-contains? (ft-view-text w2) ".hidden"))

;; 目录行 Enter 展开：出现子文件。
(define lines2 (string-split (ft-view-text w2) "\n" #:trim? #f))
(define dir-line
  (for/first ([l (in-list lines2)] [i (in-naturals)]
              #:when (string-contains? l "dir"))
    i))
(define-values (w2p _u1) (surface-set-point! caps w2 (q-display-view-id-for w2 'filetree 'main) dir-line 0))
(define w3 (run w2p (list (list 'key (key 'enter)))))
(check-true (string-contains? (ft-view-text w3) "beta-alpha.txt"))

;; C-f s 递归查找 alpha：命中两个，匹配状态写入。
(define w4b
  (run w3 (list (list 'key (key 'f 'ctrl))
                (list 'key (key 's))
                (list 'key (key 'a))
                (list 'key (key 'l))
                (list 'key (key 'p))
                (list 'key (key 'h))
                (list 'key (key 'a))
                (list 'key (key 'enter)))))
(define ps4 (ft-state* w4b))
(check-equal? (filetree-state-find-query ps4) "alpha")
(check-equal? (length (filetree-state-find-matches ps4)) 2)
(check-equal? (filetree-state-find-index ps4) 0)

;; C-right 移到下一个匹配：展开 dir 并定位到子文件行。
(define w5 (run w4b (list (list 'key (key 'right 'ctrl)))))
(define ps5 (ft-state* w5))
(check-equal? (filetree-state-find-index ps5) 1)
(define lines5 (string-split (ft-view-text w5) "\n" #:trim? #f))
(define beta-line
  (for/first ([l (in-list lines5)] [i (in-naturals)]
              #:when (string-contains? l "beta-alpha.txt"))
    i))
(check-true (and beta-line #t))
(check-equal? (q-view-point-line w5 (q-display-view-id-for w5 'filetree 'main)) beta-line)

;; Esc 清除查找会话。
(define w6 (run w5 (list (list 'key (key 'escape)))))
(define ps6 (ft-state* w6))
(check-false (filetree-state-find-query ps6))
(check-equal? (filetree-state-find-matches ps6) '())
(check-true (string-contains? (q-flash w6) "find cleared"))

(delete-directory/files root)
