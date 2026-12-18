#lang racket

;;; edit-tui/host/event.rkt —— tui raw event -> 纯 data event

(require racket/match
         (prefix-in tui: tui)
         "../core/api.rkt"
         "../core/event.rkt")

(provide tui-event->app)

(define (raw-mouse->app data)
  (match data
    [(list 'press _b x y _m)
     (mouse-event 'press (max 0 (sub1 y)) (max 0 (sub1 x)))]
    [(list 'release _b x y _m)
     (mouse-event 'release (max 0 (sub1 y)) (max 0 (sub1 x)))]
    [(list 'move _b x y _m)
     (mouse-event 'move (max 0 (sub1 y)) (max 0 (sub1 x)))]
    [(list 'scroll _btn dir x y _m)
     (mouse-event (if (eq? dir 'up) 'scroll-up 'scroll-down)
                   (max 0 (sub1 y)) (max 0 (sub1 x)))]
    [_ #f]))

(define (tui-event->app type data _mods)
  (case type
    [(null) #f]
    [(resize) (resize-event (cdr data) (car data))] ; data = (rows . cols)
    [(paste) (paste-event data)]
    [(mouse) (raw-mouse->app data)]
    [else (key-event (raw-key-token type data))]))
