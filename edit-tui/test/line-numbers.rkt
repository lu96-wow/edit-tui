#lang racket

;;; C-x n：开关当前 buffer（同一 doc 的所有 view）的行号显示。

(require rackunit
         "../editor/host-api.rkt"
         "../core/command/api.rkt"
         "../host/event.rkt"
         "../edit.rkt"
         "fixture.rkt")

(define-values (ed state) (make-test-editor))

;; 初始关闭；C-x n 开启。
(check-false (editor-view-line-numbers? ed 1))
(define s-cx (handle-editor-event ed state (key-event (key 'x 'ctrl))))
(check-equal? (state-pending s-cx) (list (key 'x 'ctrl)))
(define s-on (handle-editor-event ed s-cx (key-event (key 'n))))
(check-true (editor-view-line-numbers? ed 1))
(check-equal? (state-flash s-on) "line numbers: on")

;; 再按一次关闭。
(define s-cx2 (handle-editor-event ed s-on (key-event (key 'x 'ctrl))))
(define s-off (handle-editor-event ed s-cx2 (key-event (key 'n))))
(check-false (editor-view-line-numbers? ed 1))
(check-equal? (state-flash s-off) "line numbers: off")

;; 同一 doc 的克隆 view 继承行号开关，并随当前 buffer 一起切换。
(void (engine-create-view-from-view! (editor-engine ed) 50 1))
(check-false (editor-view-line-numbers? ed 50))
(define s-cx3 (handle-editor-event ed s-off (key-event (key 'x 'ctrl))))
(define s-on2 (handle-editor-event ed s-cx3 (key-event (key 'n))))
(check-true (editor-view-line-numbers? ed 1))
(check-true (editor-view-line-numbers? ed 50))

(displayln "edit-tui/test/line-numbers.rkt: ok")
