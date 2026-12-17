#lang racket

;;; rebuild/edit-tui/host/tui.rkt —— 最小终端 shell（事件循环 + 渲染/effects 解释）

(require racket/async-channel
         racket/port
         (prefix-in tui: tui)
         "../api/value.rkt"
         "../model/world.rkt"
         "../model/query.rkt"
         "../model/session.rkt"
         "../model/program.rkt"
         "../ops/step.rkt"
         "../render/bridge.rkt"
         (prefix-in br: "../../core/api/render.rkt")
         "event.rkt"
         "effects.rkt")

(provide run-tui core-screen->tui-bytes)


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

(define (draw! program caps world)
  (tui:put-bytes (core-screen->tui-bytes (world->core-screen world)))
  (tui:flush!))

(define (run-tui program world
                 #:initial-events [initial-events '()])
  (define caps (make-caps program))
  (define registry (program-service-registry program))
  (define event-chan (make-async-channel))
  (define timers (make-hash)) ; id -> thread
  (define state-box (box world))
  (define quit? (box #f))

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
      (draw! program caps (unbox state-box))))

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
        (draw! program caps (unbox state-box))
        (let loop ()
          (cond
            [(or (unbox quit?) (q-quit? (unbox state-box)))
             (unbox state-box)]
            [else
             (define-values (type data mods) (tui:read-event/raw))
             (define ev (tui-event->app type data mods))
             (when ev (process-event ev))
             (draw! program caps (unbox state-box))
             (loop)])))
      (lambda ()
        (for ([t (in-hash-values timers)])
          (kill-thread t)))))))
