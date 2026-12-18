#lang racket

(require rackunit
         racket/file
         racket/path
         racket/string
         "../edit-tui/app/bootstrap.rkt"
         "../edit-tui/core/model/world.rkt"
         "../edit-tui/core/model/query.rkt"
         "../edit-tui/core/model/session.rkt"
         "../edit-tui/core/model/program.rkt"
         "../edit-tui/plugins/filetree.rkt"
         "../edit-tui/plugins/layout.rkt"
         "../edit-tui/host/services.rkt"
         "../edit-tui/host/effects.rkt"
         "../edit-tui/core/ops/surface.rkt"
         "../edit-tui/core/api.rkt")

(define root (make-temporary-directory))
(define old-path (build-path root "old.txt"))
(display-to-file "old" old-path #:exists 'truncate)

(define-values (program w0)
  (bootstrap #:initial-text "" #:initial-name "" #:initial-resource? #f
             #:workspace-root root
             #:plugins (list layout-plugin
                             (make-filetree-plugin #:root root))
             #:services (host-extra-services)
             #:screen (rect 0 0 60 20)))
(define caps (make-caps program))
(define (run w events) (run-headless program w events #:max-steps 800))
(define (type-text w s)
  (run w (for/list ([c (in-string s)]) (list 'key (key c)))))
(define (ft-text w) (q-view-text w (q-display-view-id-for w 'filetree 'main)))

(define w1
  (run w0 (list (list 'key (key 'x 'ctrl))
                (list 'key (key 'left)))))
(check-equal? (q-focus-pane-kind w1) 'sidebar)
(check-true (string-contains? (ft-text w1) "old.txt"))

;; ── 新建文件 ────────────────────────────────────────────────────
(define w2 (run w1 (list (list 'key (key 'f 'ctrl)) (list 'key (key 'n)))))
(check-equal? (input-state-kind (q-input-seed w2)) 'filetree-create-file)
(check-equal? (input-state-prompt (q-input-seed w2)) "New file: ")
(define w3 (type-text w2 "new.txt"))
(define w4 (run w3 (list (list 'key (key 'enter)))))
(check-true (file-exists? (build-path root "new.txt")))
(check-true (string-contains? (ft-text w4) "new.txt"))
(check-true (string-contains? (q-flash w4) "created:"))

;; ── 新建目录 ────────────────────────────────────────────────────
(define w5 (run w4 (list (list 'key (key 'f 'ctrl))
                         (list 'key (key 'f 'ctrl))
                         (list 'key (key 'n)))))
(check-equal? (input-state-kind (q-input-seed w5)) 'filetree-create-dir)
(check-equal? (input-state-prompt (q-input-seed w5)) "New directory: ")
(define w6 (type-text w5 "newdir"))
(define w7 (run w6 (list (list 'key (key 'enter)))))
(check-true (directory-exists? (build-path root "newdir")))
(check-true (string-contains? (ft-text w7) "newdir"))

;; ── 非法名字：保持输入栏打开、flash、不创建文件 ──────────────────
(define w8 (run w7 (list (list 'key (key 'f 'ctrl)) (list 'key (key 'n)))))
(define w9 (type-text w8 "bad/name"))
(define w10 (run w9 (list (list 'key (key 'enter)))))
(check-equal? (q-flash w10) "filetree: invalid name")
(check-equal? (input-state-kind (q-input-seed w10)) 'filetree-create-file)
(check-false (file-exists? (build-path root "bad" "name")))
;; 取消输入栏。
(define w11 (run w10 (list (list 'key (key 'escape)))))
(check-false (q-modal w11))

;; ── 重命名（输入栏预填旧名）─────────────────────────────────────
(define lines (string-split (ft-text w11) "\n" #:trim? #f))
(define old-line
  (for/first ([l (in-list lines)] [i (in-naturals)]
              #:when (string-contains? l "old.txt"))
    i))
(define-values (w11p _u1) (surface-set-point! caps w11 (q-display-view-id-for w11 'filetree 'main) old-line 0))
(define w12 (run w11p (list (list 'key (key 'f 'ctrl)) (list 'key (key 'r)))))
(check-equal? (input-state-kind (q-input-seed w12)) 'filetree-rename)
(check-equal? (input-state-text (q-input-seed w12)) "old.txt")
(check-true (string-contains? (input-state-prompt (q-input-seed w12)) "Rename old.txt to:"))
(define w13 (run w12 (for/list ([_u (in-range 7)]) (list 'key (key 'backspace)))))
(define w14 (type-text w13 "renamed.txt"))
(define w15 (run w14 (list (list 'key (key 'enter)))))
(check-false (file-exists? old-path))
(check-true (file-exists? (build-path root "renamed.txt")))
(check-true (string-contains? (ft-text w15) "renamed.txt"))
(check-true (string-contains? (q-flash w15) "renamed:"))

;; ── 删除：n 取消，y 真删 ────────────────────────────────────────
(define lines2 (string-split (ft-text w15) "\n" #:trim? #f))
(define new-line
  (for/first ([l (in-list lines2)] [i (in-naturals)]
              #:when (string-contains? l "new.txt"))
    i))
(define-values (w15p _u2) (surface-set-point! caps w15 (q-display-view-id-for w15 'filetree 'main) new-line 0))
(define w16 (run w15p (list (list 'key (key 'f 'ctrl)) (list 'key (key 'd)))))
(check-equal? (input-state-kind (q-input-seed w16)) 'filetree-delete-confirm)
(define w17 (type-text w16 "n"))
(define w18 (run w17 (list (list 'key (key 'enter)))))
(check-false (q-modal w18))
(check-true (file-exists? (build-path root "new.txt")))

(define w19 (run w18 (list (list 'key (key 'f 'ctrl)) (list 'key (key 'd)))))
(define w20 (type-text w19 "y"))
(define w21 (run w20 (list (list 'key (key 'enter)))))
(check-false (file-exists? (build-path root "new.txt")))
(check-false (string-contains? (ft-text w21) "new.txt"))
(check-true (string-contains? (q-flash w21) "deleted:"))

(delete-directory/files root)
