#lang racket

;;; api/buffer.rkt —— buffer 公开能力：生命周期 / 编辑 / 历史 / face / 文本查询
;;;
;;; 写操作都经 ops.rkt 的提交壳；document / history / edit-op 的内部表示不暴露。

(require "../editor/state.rkt"
         "../editor/ops.rkt"
         "../editor/query.rkt"
         "../editor/attributes.rkt"
         "../text/document.rkt"
         "../text/base/track.rkt")

(provide
 ;; 生命周期
 make-buffer buffer? buffer-name buffer-views buffer-close!
 buffer-set-name!
 buffer-readonly-flag buffer-set-readonly-flag!
 ;; 版本 token（opaque，比较用 buffer-version=?）
 buffer-version buffer-version=?
 ;; 编辑
 op-type op-backspace op-delete op-paste
 buffer-edit! buffer-replace-range! buffer-set-document!
 buffer-with-undo-step
 ;; 历史
 buffer-undo! buffer-redo! buffer-clear-history! buffer-reset-history!
 buffer-set-history-enabled!
 buffer-can-undo? buffer-can-redo? buffer-depth buffer-history-enabled?
 buffer-history-limit buffer-undo-target buffer-redo-target
 ;; face 属性
 buffer-face-range! buffer-face-all! buffer-face-line! buffer-face-range-batch!
 buffer-face-target buffer-face-target-set-lines!
 ;; 文本 / face 查询
 buffer-string buffer-lines buffer-range-text buffer-char-at buffer-line
 buffer-face-at buffer-face-row buffer-face-any?)

;;; ---------- 版本 token ----------

(define (buffer-version b) (buffer-document b))
(define (buffer-version=? a b) (eq? a b))

;;; ---------- face 全轨写回（后台 worker 用） ----------

;; target 捕获「buffer + 写入时的 document 版本」。文本编辑会生成新的 document，
;; 旧目标写入只影响旧 document，不会污染新版本。
(struct face-target (buffer document))
;; 内部结构不导出 document 字段；对外只给构造 / 写入口。
(define (buffer-face-target b) (face-target b (buffer-document b)))
(define (buffer-face-target-set-lines! target face-lines)
  (document-set-face! (face-target-document target)
                      (track-of-list face-lines))
  (void))
