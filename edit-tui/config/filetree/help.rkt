#lang racket

;;; edit-tui/config/filetree/help.rkt —— 文件树帮助文本（纯）

(provide filetree-help-lines)

(define filetree-help-lines
  (list
   "filetree"
   "  Enter            打开文件 / 展开目录"
   "  C-r / C-f l      刷新"
   "  C-h              显 / 隐 dotfile"
   "  C-f s            递归查找"
   "  Esc              清除查找会话"
   "  C-up / C-down    上一个 / 下一个查找结果"
   "  C-f n            新建文件"
   "  C-f C-f n        新建目录"
   "  C-f r            重命名"
   "  C-f d            删除文件 / 目录"))
