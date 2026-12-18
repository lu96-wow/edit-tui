#lang racket

;;; edit-tui/host/tui.rkt —— 终端 shell（事件循环 + 异步 runtime + 增量绘制）

(require (except-in racket/list range)
         (prefix-in tui: tui)
         "../api/value.rkt"
         "../core/model/world.rkt"
         "../core/model/query.rkt"
         "../core/model/session.rkt"
         "../core/model/program.rkt"
         "../core/ops/step.rkt"
         "../core/ops/runtime.rkt"
         "../render/bridge.rkt"
         "../render/paint.rkt"
         "../config/theme.rkt"
         "event.rkt"
         "render.rkt"
         "runtime.rkt")

(provide run-tui)

(define (draw-world! caps state-box render-box runtime)
  (define w (unbox state-box))
  (define-values (w* overlays) (run-plugin-overlays caps w))
  (when (not (eq? w* w))
    (set-box! state-box w*))
  (define-values (rs* render selection screen cold?)
    (world->render-frame (unbox state-box) (unbox render-box) overlays))
  (set-box! render-box rs*)
  (unless (and (not cold?) (null? render) (null? selection))
    ;; 冷启动 / 尺寸变化：clear + 全量 pieces；否则只画差量 pieces。
    ;; 默认纯软件光标：cursor overlay 在 pieces 里，硬件光标保持隐藏。
    (define ops (frame->paint-ops render selection screen #:clear? cold?))
    (define out (paint-ops->tui-bytes ops))
    (unless (zero? (bytes-length out))
      (tui:put-bytes out)
      (tui:flush!))))

(define (run-tui program world
                 #:initial-events [initial-events '()]
                 #:job-workers [job-workers 2]
                 #:io-workers [io-workers 1])
  (install-theme! (append default-theme (program-theme program)))
  (define caps (make-caps program))
  (define state-box (box world))
  (define render-box (box empty-render-state))
  (define runtime (start-runtime program
                                 #:job-workers job-workers
                                 #:io-workers io-workers))

  (define (process-event ev)
    (define-values (w1 fx1) (step caps (unbox state-box) ev))
    (set-box! state-box w1)
    (dispatch-effects! runtime fx1))

  (define (draw!)
    (draw-world! caps state-box render-box runtime))

  (define (on-async-source ev)
    (when ev
      (process-event ev)
      (draw!)))

  (dynamic-wind
   void
   (lambda ()
     (tui:with-tui
      (lambda ()
        (tui:cursor-hide)
        (tui:enable-mouse!)
        (tui:enable-bracketed-paste!)
        (define-values (rows cols) (tui:get-window-size))
        (when (and rows cols (positive? rows) (positive? cols))
          (process-event (list 'resize cols rows)))
        (tui:on-source (runtime-event-channel runtime) on-async-source)
        (for ([ev (in-list initial-events)]) (process-event ev))
        (draw!)
        (let loop ()
          (cond
            [(q-quit? (unbox state-box)) (unbox state-box)]
            [else
             (define-values (type data mods) (tui:read-event/raw))
             (define ev (tui-event->app type data mods))
             (when ev (process-event ev))
             (draw!)
             (loop)])))))
   (lambda ()
     (stop-runtime runtime))))
