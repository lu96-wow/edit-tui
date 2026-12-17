#lang racket

;;; rebuild/edit-tui/host/event.rkt —— tui raw event -> 纯 data event

(require racket/match
         (prefix-in tui: tui)
         "../core/api.rkt")

(provide tui-event->app)

(define (raw-mouse->app data)
  (match data
    [(list 'press _b x y _m)
     (list 'mouse 'press (max 0 (sub1 y)) (max 0 (sub1 x)))]
    [(list 'release _b x y _m)
     (list 'mouse 'release (max 0 (sub1 y)) (max 0 (sub1 x)))]
    [(list 'move _b x y _m)
     (list 'mouse 'move (max 0 (sub1 y)) (max 0 (sub1 x)))]
    [(list 'scroll _btn dir x y _m)
     (list 'mouse (if (eq? dir 'up) 'scroll-up 'scroll-down)
           (max 0 (sub1 y)) (max 0 (sub1 x)))]
    [_ #f]))

(define (tui-event->app type data _mods)
  (case type
    [(null) #f]
    [(resize) (list 'resize (cdr data) (car data))] ; data = (rows . cols)
    [(paste) (list 'paste data)]
    [(mouse) (raw-mouse->app data)]
    [else (list 'key (raw-key-token type data))]))
