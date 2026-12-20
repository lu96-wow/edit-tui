#lang racket

;;; edit-tui/config/bilingual/help.rkt —— 双语功能帮助文本（纯）

(provide bilingual-help-lines)

(define bilingual-help-lines
  (list
   "Bilingual"
   "  M-l              双语：打开 / 聚焦 / 关闭 Racket buffer 的 mirror"
   "  C-x t            手动全量翻译当前 bilingual pair"))
