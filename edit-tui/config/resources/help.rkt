#lang racket

;;; edit-tui/config/resources/help.rkt —— resources 面板帮助文本（纯）

(provide resources-help-lines)

(define resources-help-lines
  (list
   "resources panel"
   "  行含义：buffer 行显示 path / name + dirty *；view 行缩进显示 \"view N\""
   "  Enter            聚焦 buffer 的第一个 view / 选中的 view"
   "                   已挂载直接聚焦；detached 进入 placement，选目标 editor 后 Enter 放入"
   "  C-v n            为当前行所属 buffer 新建 view"
   "  C-v d            删除选中的 view（buffer 行上提示先选 view）"
   "  C-f d            关闭当前行所属文件（dirty 需确认）"
   "  C-r              刷新提示（列表随编辑自动同步）"))
