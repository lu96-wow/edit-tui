#lang racket

;;; rebuild/edit-tui/host/tui.rkt —— 最小终端 shell（事件循环 + 渲染/effects 解释）

(require racket/async-channel
         (except-in racket/list range)
         racket/port
         (prefix-in tui: tui)
         "../api/value.rkt"
         "../model/world.rkt"
         "../model/query.rkt"
         "../model/session.rkt"
         "../model/program.rkt"
         "../ops/step.rkt"
         "../ops/runtime.rkt"
         "../render/bridge.rkt"
         (prefix-in br: "../../core/api/render.rkt")
         "event.rkt"
         "effects.rkt")

(provide run-tui core-screen->tui-bytes pieces->tui-bytes)


(define (screen-row-string scr row)
  (define out (open-output-string))
  (define col 0)
  (for ([rn (in-list (br:screen-row scr row))])
    (define txt (br:run-text rn))
    (when (> (br:run-column rn) col)
      (display (make-string (- (br:run-column rn) col) #\space) out))
    (display txt out)
    (set! col (+ (br:run-column rn) (string-display-width txt))))
  (get-output-string out))

;; tui 的终端坐标从 1 1 开始：core screen (row=0, col=0) 画在 (1, 1)。
(define (core-screen->tui-bytes scr)
  (define body
    (for/list ([row (in-range (br:screen-height scr))])
      (bytes-append (tui:format-cursor-move (add1 row) 1)
                    (tui:format-content (screen-row-string scr row)))))
  (define cur (br:screen-primary-cursor scr))
  (define tail
    (cond
      [cur
       (list (tui:format-cursor-move (add1 (br:cursor-row cur))
                                      (add1 (br:cursor-column cur)))
             tui:format-cursor-show)]
      [else (list tui:format-cursor-hide)]))
  (apply bytes-append (append (list tui:format-screen-clear) body tail)))

;; 增量：把 core patch pieces 写成终端 bytes（当前 TUI face 仍为纯文本，先忽略 attr）。
(define (cursor-tail-bytes scr)
  (define cur (br:screen-primary-cursor scr))
  (cond
    [cur
     (bytes-append (tui:format-cursor-move (add1 (br:cursor-row cur))
                                            (add1 (br:cursor-column cur)))
                   tui:format-cursor-show)]
    [else tui:format-cursor-hide]))

(define (piece->bytes p)
  (bytes-append (tui:format-cursor-move (add1 (br:piece-row p))
                                        (add1 (br:piece-column p)))
                (tui:format-content (br:piece-text p))))

(define (piece-before? a b)
  (define ra (br:piece-row a)) (define rb (br:piece-row b))
  (cond [(< ra rb) #t]
        [(> ra rb) #f]
        [else (< (br:piece-column a) (br:piece-column b))]))

(define (pieces->tui-bytes render selection screen)
  (define all (sort (append render selection) piece-before?))
  (if (null? all)
      (cursor-tail-bytes screen)
      (apply bytes-append
             (append (for/list ([p (in-list all)]) (piece->bytes p))
                     (list (cursor-tail-bytes screen))))))

(define (run-tui program world
                 #:initial-events [initial-events '()])
  (define caps (make-caps program))
  (define registry (program-service-registry program))
  (define event-chan (make-async-channel))
  (define timers (make-hash)) ; id -> thread
  (define state-box (box world))
  (define render-box (box empty-render-state))
  (define quit? (box #f))

  (define (draw!)
    (define w (unbox state-box))
    (define-values (w* overlays) (run-plugin-overlays caps w))
    (when (not (eq? w* w))
      (set-box! state-box w*))
    (define-values (rs* render selection screen cold?)
      (world->render-frame (unbox state-box) (unbox render-box) overlays))
    (set-box! render-box rs*)
    (define out
      (if cold?
          (core-screen->tui-bytes screen)
          (pieces->tui-bytes render selection screen)))
    (unless (and (not cold?) (null? render) (null? selection))
      (tui:put-bytes out)
      (tui:flush!)))

  (define (schedule-timer! id delay-ms)
    (define t
      (thread (lambda ()
                (sleep (/ (max 0 delay-ms) 1000.0))
                (hash-remove! timers id)
                (async-channel-put event-chan (list 'timer id)))))
    (hash-set! timers id t))

  (define (cancel-timer! id)
    (define t (hash-ref timers id #f))
    (when t (kill-thread t) (hash-remove! timers id)))

  (define (execute-effects! effects)
    (define events '())
    (for ([e (in-list effects)])
      (cond
        [(and (pair? e) (eq? (car e) 'effect))
         (case (cadr e)
           [(timer/schedule)
            (schedule-timer! (list-ref e 2) (list-ref e 3))]
           [(timer/cancel) (cancel-timer! (list-ref e 2))]
           [else
            (set! events (append events (run-effect e registry)))])]))
    events)

  (define (process-event ev)
    (define-values (w1 fx1) (step caps (unbox state-box) ev))
    (set-box! state-box w1)
    (define immediate (execute-effects! fx1))
    (for ([e (in-list immediate)])
      (process-event e)))

  (define (on-async-source ev)
    (when (and ev (list? ev) (eq? (car ev) 'timer))
      (process-event ev)
      (draw!)))

  (tui:with-tui
   (lambda ()
     (tui:cursor-hide)
     (tui:enable-mouse!)
     (tui:enable-bracketed-paste!)
     (define-values (rows cols) (tui:get-window-size))
     (when (and rows cols (positive? rows) (positive? cols))
       (process-event (list 'resize cols rows)))
     (tui:on-source event-chan on-async-source)
     (dynamic-wind
      void
      (lambda ()
        (for ([ev initial-events]) (process-event ev))
        (draw!)
        (let loop ()
          (cond
            [(or (unbox quit?) (q-quit? (unbox state-box)))
             (unbox state-box)]
            [else
             (define-values (type data mods) (tui:read-event/raw))
             (define ev (tui-event->app type data mods))
             (when ev (process-event ev))
             (draw!)
             (loop)])))
      (lambda ()
        (for ([t (in-hash-values timers)])
          (kill-thread t)))))))
