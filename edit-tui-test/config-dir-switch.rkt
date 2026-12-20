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
         "../edit-tui/core/api.rkt")

(define workspace (make-temporary-directory))
(define config-dir (make-temporary-directory))
(display-to-file "x" (build-path workspace "workspace-file.txt") #:exists 'truncate)
(display-to-file "y" (build-path config-dir "config-file.rktd") #:exists 'truncate)

(define-values (program w0)
  (bootstrap #:initial-text "" #:initial-name "" #:initial-resource? #f
             #:workspace-root workspace
             #:plugins (list layout-plugin
                             (make-filetree-plugin #:root workspace
                                                   #:config-root config-dir))
             #:services (host-extra-services)
             #:screen (rect 0 0 80 20)))
(define (run w events) (run-headless program w events #:max-steps 500))
(define (ft-text w)
  (q-view-text w (q-display-view-id-for w 'filetree 'main)))

;; 初始 filetree 根是 workspace。
(define w1 (run w0 (list (list 'key (key 'x 'ctrl))
                         (list 'key (key 'left)))))
(check-true (string-contains? (ft-text w1) "workspace-file.txt"))

;; C-x s 临时切到源码 config 目录，并聚焦 filetree。
(define w2 (run w1 (list (list 'key (key 'x 'ctrl))
                         (list 'key (key 's)))))
(check-equal? (q-focus-pane-kind w2) 'sidebar)
(check-true (string-contains? (ft-text w2) "config-file.rktd"))
(check-false (string-contains? (ft-text w2) "workspace-file.txt"))

;; 再按 C-x s 返回 workspace 根。
(define w3 (run w2 (list (list 'key (key 'x 'ctrl))
                         (list 'key (key 's)))))
(check-true (string-contains? (ft-text w3) "workspace-file.txt"))
(check-false (string-contains? (ft-text w3) "config-file.rktd"))

(delete-directory/files workspace)
(delete-directory/files config-dir)
