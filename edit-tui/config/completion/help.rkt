#lang racket

;;; edit-tui/config/completion/help.rkt —— 补全帮助文本（纯）

(provide completion-help-lines)

(define completion-help-lines
  (list
   "Completion"
   "  C-o              手动打开补全（Racket / C）"
   "  Up / Down        移动候选"
   "  Tab              下一个候选"
   "  Enter            接受候选"
   "  Esc / C-g        关闭补全"))
