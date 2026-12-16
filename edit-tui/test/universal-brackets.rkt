#lang racket

;;; 通用括号能力：任意文件都有括号深度 / 配对高亮 + 输入自动配对。

(require rackunit
         racket/file
         racket/path
         "../core/api.rkt"
         "../core/face/api.rkt"
         "../editor/host-api.rkt"
         "../edit.rkt"
         "../features/placement/api.rkt"
         "../host/open.rkt"
         "../lang/shared/edit.rkt"
         "../lang/shared/bracket.rkt")

;;; ════════════════ 纯扫描：字符串 / 注释里的括号不参与配对 ════════════════

(define pairs (generic-bracket-pair-map "(a \"[\" b) // )\n"))
(check-equal? (hash-ref pairs (cons 0 0)) (cons 0 8))
(check-false (hash-ref pairs (cons 0 4) #f))

(define block-pairs (generic-bracket-pair-map "(a /* [ */ b)\n"))
(check-equal? (hash-ref block-pairs (cons 0 0)) (cons 0 12))

;; 增量编辑后的括号状态与全量一致。
(define text0 "(a [b] c)\n(d)\n")
(define st0 (generic-bracket-open-lines (split-lines text0)))
(define text1 "(a [b c)\n(d)\n")
(define-values (st1 _dirty)
  (generic-bracket-edit*/lines st0 (split-lines text1)
                               (list (line-edit 0 1 0 1))))
(define st1-full (generic-bracket-open-lines (split-lines text1)))
(check-equal? (generic-bracket-state-bracket-roles st1)
              (generic-bracket-state-bracket-roles st1-full))

;;; ════════════════ 文本文件：色块 + 配对高亮 + 自动配对 ════════════════

(define root (make-temporary-directory))

(define (sync-frame! ed state)
  (call-with-values (λ () (render-frame ed state #f)) void))

(define (open-file name text)
  (define path (build-path root name))
  (display-to-file text path #:exists 'replace)
  (define-values (ed s0) (make-editor-app #:workspace-root root))
  (define s1 (state-with-screen s0 (rect 0 0 60 12)))
  (define-values (s2 _a) (editor-open-file! ed s1 path))
  (define vid (editor-placement-view-id s2))
  (define-values (s3 _b) (editor-placement-commit ed s2))
  (values ed s3 vid))

(define txt "(a [b] c)\nx\n")
(define-values (ed-text s-text vid-text)
  (open-file "demo.txt" txt))
(define did-text (editor-view-doc-id ed-text vid-text))
;; 光标放到第二行，避免 match 覆盖普通括号色。
(engine-set-view-cursor! (editor-engine ed-text) vid-text 1 #:column 0)
(sync-frame! ed-text s-text)
(define (face-at ed vid line col)
  (editor-view-face-at ed vid line col))
(check-equal? (face-bg (face-at ed-text vid-text 0 0)) 'bracket-depth-0)
(check-equal? (face-fg (face-at ed-text vid-text 0 0)) 'bracket-depth-0-bracket)
(check-equal? (face-bg (face-at ed-text vid-text 0 3)) 'bracket-depth-1)
(check-equal? (face-fg (face-at ed-text vid-text 0 3)) 'bracket-depth-1-bracket)
(check-equal? (face-bg (face-at ed-text vid-text 0 1)) 'bracket-depth-0)
(check-false (face-fg (face-at ed-text vid-text 0 1)))

;; 光标到外层 (：它和配对的 ) 都变成 match role。
(engine-set-view-cursor! (editor-engine ed-text) vid-text 0 #:column 0)
(sync-frame! ed-text s-text)
(check-equal? (face-fg (face-at ed-text vid-text 0 0)) 'bracket-depth-0-match)
(check-equal? (face-fg (face-at ed-text vid-text 0 8)) 'bracket-depth-0-match)
(check-equal? (face-fg (face-at ed-text vid-text 0 3)) 'bracket-depth-1-bracket)

;; 文本文件输入括号自动配对。
(define-values (ed-pair s-pair vid-pair)
  (open-file "pair.txt" ""))
(define-values (s-pair1 _p1) (editor-insert! ed-pair s-pair vid-pair "("))
(check-equal? (editor-view-text ed-pair vid-pair) "()")
(define-values (s-pair2 _p2) (editor-insert! ed-pair s-pair1 vid-pair "["))
(check-equal? (editor-view-text ed-pair vid-pair) "([])")
(define-values (s-pair3 _p3) (editor-delete! ed-pair s-pair2 vid-pair 'backspace))
(check-equal? (editor-view-text ed-pair vid-pair) "()")

;; 其它文本扩展名（非 .txt）同样生效。
(define-values (ed-py s-py vid-py)
  (open-file "demo.py" "(x)\n"))
(engine-set-view-cursor! (editor-engine ed-py) vid-py 1 #:column 0)
(sync-frame! ed-py s-py)
(check-equal? (face-bg (face-at ed-py vid-py 0 0)) 'bracket-depth-0)

;;; ════════════════ C 文件：语法 + 括号深度 / 配对共存 ════════════════

(define ctext "int main(void) {\n  (x);\n}\n")
(define-values (ed-c s-c vid-c)
  (open-file "demo.c" ctext))
(engine-set-view-cursor! (editor-engine ed-c) vid-c 1 #:column 6)
(sync-frame! ed-c s-c)
(check-equal? (face-fg (face-at ed-c vid-c 0 0)) 'syntax-type)
(check-equal? (face-bg (face-at ed-c vid-c 1 2)) 'bracket-depth-1)
(check-equal? (face-fg (face-at ed-c vid-c 1 2)) 'bracket-depth-1-bracket)
(engine-set-view-cursor! (editor-engine ed-c) vid-c 0 #:column 15)
(sync-frame! ed-c s-c)
(check-equal? (face-fg (face-at ed-c vid-c 0 15)) 'bracket-depth-0-match)
(check-equal? (face-fg (face-at ed-c vid-c 2 0)) 'bracket-depth-0-match)

(delete-directory/files root)
(displayln "edit-tui/test/universal-brackets.rkt: ok")
