#lang racket

;;; edit-tui/config/doc/help.rkt —— docs 面板帮助文本（纯）

(provide docs-help-lines)

(define docs-help-lines
  (list
   "Docs"
   "  C-x d            显 / 隐 docs pane"
   "  M-d              查看光标处标识符文档"
   "  C-d w            查询当前光标词的文档"
   "  C-d left / right 文档 FIFO 历史前 / 后切换"
   "  C-d l            锁定 / 解锁当前文档"
   "  C-d f            查询当前括号内第一个词并锁定"))
