#lang racket

;;; edit-tui/config/help/default.rkt —— 默认帮助 buffer 数据
;;;
;;; 这是 configuration / 静态数据；buffer 创建和打开由 app/bootstrap + host/help 负责。

(provide help-doc-id
         help-view-id
         help-buffer-name
         help-text)

(define help-doc-id 9)
(define help-view-id 9)
(define help-buffer-name "*help*")

(define help-text
  #<<HELP
edit 快捷键
===========

帮助
  C-x h            打开 / 聚焦本帮助 buffer

编辑
  直接打字         插入
  Enter            换行 + 当前行对齐
  Tab              插入两个空格
  Backspace        删前
  Delete           删后
  ←→↑↓ Home End    移动
  Shift+方向       扩选
  PageUp/Down      翻页
  C-a              行首
  C-f              右移
  C-k              删到行尾
  C-x n            开关当前 buffer 的行号显示
  C-z / C-y        撤销 / 重做

查找 / 替换
  C-x f            查找当前 buffer
  C-left / C-right 上一个 / 下一个匹配
  C-x c f          选中文本作为源，完整匹配全局替换
  C-x c s          选中文本作为源，子字符串全局替换

布局
  C-w ←→↑↓         拆分当前 editor（新 pane 为空）
  C-x ←→↑↓         焦点在 editor pane 间移动
  C-w d            关闭当前 editor pane
  C-w c            进入 resize 模式
    ←→↑↓           变窄 / 变宽 / 变高 / 变矮
    C-b / Esc      退出 resize 模式
  C-b              显 / 隐 sidebar（resize 模式外）
  C-x b            切换 sidebar tab（filetree / resources）
  C-x ] / C-x [    下一个 / 上一个 editor tab（C-x p 也可上一个）

文件 / 会话
  C-s              保存 / save-as / 确认
  C-q q            退出并删除已保存会话
  C-q s            保存会话状态并退出
  M-0..M-9         切到编辑区 0..9

面板 / 文档 / 双语
  C-e              开关 error pane
  M-E              清空 error pane
  C-x d            显 / 隐 docs pane
  M-d              查看光标处标识符文档
  C-d w            查询当前光标词的文档
  C-d ← / →        在文档队列中前 / 后切换
  C-d l            锁定 / 解锁当前文档
  C-d f            查询当前括号内第一个词并锁定（光标离开括号自动解锁）
  M-l              双语：打开 / 聚焦 / 关闭当前 Racket buffer 的 mirror
  C-x t            手动全量翻译当前 bilingual pair

补全
  C-o              手动打开补全
  Up / Down        移动候选
  Tab              下一个候选
  Enter            接受候选
  Esc / C-g        关闭补全

filetree
  Enter            打开文件 / 展开目录
  C-r              刷新
  C-f l            显式刷新（C-r 兼容保留）
  C-h              显 / 隐 dotfile
  C-f s            递归查找
  Esc              清除查找会话
  C-left / C-right 上一个 / 下一个查找结果
  C-f n            新建文件
  C-f C-f n        新建目录
  C-f r            重命名
  C-f d            删除文件 / 目录

sidebar / 资源管理
  sidebar 和 filetree 不同：filetree 浏览磁盘，资源管理只列已打开
  buffer / resource 以及它们的 view。

  进入
    C-b              显示 / 隐藏 sidebar
    C-x b            切换 sidebar tab：filetree ↔ resources
    C-x ← / →        焦点在相邻 pane 间移动；sidebar 在左侧时用 C-x ←
    鼠标点 sidebar   直接聚焦
    ↑↓ Home End PgUp/PgDn
                     在资源面板内移动选中行

  行含义
    buffer 行        path / name；未保存时显示 *
    view 行          缩进的 "view N"，属于上面的 buffer

  功能
    Enter            打开 / 聚焦：
                       buffer 行 -> 第一个 view
                       view 行   -> 该 view
                     已挂载的直接聚焦；detached 的进入 placement，
                     选目标 editor 后按 Enter 放入
    C-v n            为当前行所属 buffer 新建 view
    C-v d            删除选中的 view 行（buffer 行上会提示先选 view）
    C-f d            关闭当前行所属文件 / resource；dirty 会进入确认
    C-r              刷新提示；资源列表本身随编辑自动同步

输入栏
  Enter            确认 / 提交
  Esc / C-g        取消
  ←→ Home End      移动
  C-a / C-h        行首
  C-e / C-t        行尾
  C-b / C-f        左移 / 右移
  Backspace        删前
  Delete           删后

placement
  ←→↑↓             换目标 editor
  Enter            放入
  Esc              取消
  点 editor        放入

鼠标
  点 pane         聚焦 + 光标落点
  拖接缝           resize
  滚轮             滚动指针下 pane
HELP
  )
