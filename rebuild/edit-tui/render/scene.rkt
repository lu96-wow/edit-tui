#lang racket

;;; rebuild/edit-tui/render/scene.rkt —— world -> 纯文本 scene
;;;
;;; 通过 view-buffer/panel core 渲染路径得到 screen，再转成纯文本 scene。

(require racket/string
         (prefix-in br: "../../core/api/render.rkt")
         "bridge.rkt")

(provide (struct-out scene)
         world->scene
         scene->string)

(struct scene (cols rows lines) #:transparent)

(define (world->scene world)
  (define scr (world->core-screen world))
  (define text (br:screen->string scr))
  (define lines (string-split text "\n" #:trim? #f))
  (scene (br:screen-width scr) (br:screen-height scr) lines))

(define (scene->string sc)
  (string-join (scene-lines sc) "\n"))
