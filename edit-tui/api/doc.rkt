#lang racket

;;; api/doc.rkt —— doc/view/derived 生命周期、face 写回（插件公开面）
;;;
;;; 显示资源的 projection 内容 / 光标写入属于 api/display.rkt；
;;; core 内部 projection sync 不在插件公开面。
;;; 纯读取见 api/query.rkt。

(require (only-in "../core/ops/projection.rkt"
                  world-set-view-face-track!
                  world-set-view-face-lines!
                  world-set-view-anchor-point!
                  world-toggle-line-numbers!
                  world-set-derived-view-content!
                  world-set-derived-view-projection!
                  world-set-derived-view-cursor!
                  world-create-derived-doc!
                  world-create-view-for-doc!
                  world-remove-doc!
                  world-remove-view!
                  world-set-doc-readonly!))

(provide world-set-view-face-track!
         world-set-view-face-lines!
         world-set-view-anchor-point!
         world-toggle-line-numbers!
         world-set-derived-view-content!
         world-set-derived-view-projection!
         world-set-derived-view-cursor!
         world-create-derived-doc!
         world-create-view-for-doc!
         world-remove-doc!
         world-remove-view!
         world-set-doc-readonly!)
