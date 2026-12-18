#lang racket

;;; edit-tui/host/render.rkt —— theme 安装 + paint ops -> tui bytes
;;;
;;; 唯一解释 face / style / 颜色的地方。纯数据在 config/theme.rkt 与 render/paint.rkt；
;;; 这里只调用 tui 的 style-define! / style->bytes / format-*。

(require (prefix-in tui: tui)
         racket/match
         "../core/face/api.rkt"
         "../config/theme.rkt"
         "../render/paint.rkt")

(provide install-theme!
         install-default-theme!
         paint-ops->tui-bytes
         attr->tui-bytes)

;;; ════════════════ theme 安装 ════════════════

(define (color-fg-thunk c)
  (cond [(rgb? c) (tui:color-rgb-fg (rgb-r c) (rgb-g c) (rgb-b c))]
        [(exact-nonnegative-integer? c) (tui:color256-fg c)]
        [else #f]))

(define (color-bg-thunk c)
  (cond [(rgb? c) (tui:color-rgb-bg (rgb-r c) (rgb-g c) (rgb-b c))]
        [(exact-nonnegative-integer? c) (tui:color256-bg c)]
        [else #f]))

(define (attr-thunk a)
  (case a
    [(bold) tui:attr-bold]
    [(dim) tui:attr-dim]
    [(italic) tui:attr-italic]
    [(underline) tui:attr-underline]
    [(blink) tui:attr-blink]
    [(reverse) tui:attr-reverse]
    [else #f]))

(define (install-style! name st)
  (apply tui:style-define! name
         (filter values
                 (append (list (color-fg-thunk (style-fg st))
                               (color-bg-thunk (style-bg st)))
                         (for/list ([a (in-list (style-attrs st))])
                           (attr-thunk a))))))

(define (install-theme! entries)
  (for ([e (in-list entries)])
    (install-style! (car e) (cadr e))))

(define (install-default-theme!)
  (install-theme! default-theme))

;;; ════════════════ attr -> tui bytes ════════════════

(define (fragment . parts)
  (apply bytes-append (filter values parts)))

(define (style-fragment name)
  (and name
       (with-handlers ([exn:fail? (lambda (_) #f)])
         (tui:style->bytes name))))

(define (face-fragment f)
  (cond
    [(not f) #f]
    [(symbol? f) (style-fragment f)]
    [(face? f)
     (fragment
      (style-fragment (face-fg f))
      (style-fragment (face-bg f))
      (apply fragment (map style-fragment (face-attrs f))))]
    [else #f]))

;; attr : #f | symbol | face | (overlay . face)
(define (attr->tui-bytes attr)
  (cond
    [(pair? attr)
     (fragment (face-fragment (cdr attr)) (style-fragment (car attr)))]
    [else (face-fragment attr)]))

(define (paint-op->tui-bytes op)
  (match op
    [(list 'clear) tui:format-screen-clear]
    [(list 'draw row col text attr)
     (fragment
      (tui:format-cursor-move (add1 row) (add1 col))
      (attr->tui-bytes attr)
      (tui:format-content text)
      tui:format-reset)]
    [(list 'cursor-move row col)
     (tui:format-cursor-move (add1 row) (add1 col))]
    [(list 'cursor row col)
     (fragment (tui:format-cursor-move (add1 row) (add1 col))
               tui:format-cursor-show)]
    [(list 'cursor-hide) tui:format-cursor-hide]
    [_ #f]))

(define (paint-ops->tui-bytes ops)
  (apply fragment (map paint-op->tui-bytes ops)))
