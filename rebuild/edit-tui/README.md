# rebuild/edit-tui

按 `DESIGN.md` 实现的第一阶段：纯函数式 world + 纯 S-expr 状态 + 极薄 shell。

## 测试

按需求已删除本轮临时测试目录 `rebuild/edit-tui-test/`。
运行时可用：

```sh
racket rebuild/edit-tui/edit.rkt [文件或目录]
```

旧 `edit-tui/` 测试保留在原目录作为行为参考。

## 已实现

- `model/world.rkt`：完整纯 `world` 与 `world<->sexpr` roundtrip；没有任何
  procedure/box/线程/可变对象进语义状态。
- `model/doc.rkt` / `view.rkt` / `store.rkt`：不可变 document（role/text/faces/
  history/version/meta）、view、store；纯编辑 / undo / redo；version 由 store 递增分配。
- `ops/edit.rkt`：raw 编辑、选区替换、多光标、导航、kill-line、replace-text/lines。
- `ops/hook.rkt` / `surface.rkt`：纯 before/after/changes hook pipeline；owner ps 写回；
  异常转 error/flash。
- `ops/step.rkt`：纯事件 `step(caps, world, event) -> (values world' effects)`；
  key/paste/resize/quit/timer/job-result/io-result/face-result/mouse。
- `ops/input.rkt`：纯命令查找、pending 前缀、guard fallthrough、mode command、
  input/placement modal、key dispatch。
- `ops/layout.rkt`：pane split/close/focus/resize/toggle/cycle、view attach/detach。
- `ops/workflow.rkt`：open/save/save-as/quit/close 纯状态机 + effect/pending-op，
  没有续体闭包。
- `ops/action.rkt` / `runtime.rkt`：可注册 action handler、纯 job ledger / timer /
  overlay / service registry。
- `ops/projection.rkt`：projection / derived / face 写回（带 base-version CAS）、
  status/errors/input 基础投影。
- `api/*`：按能力拆分的插件公开面（value/query/edit/doc/layout/session/runtime/
  action/plugin/state）。
- 插件：pair、indent、layout、resources、filetree（effectful scan job）、bracket-color
  （纯 face + changes hook）、completion（timer/job/overlay/key-owner/guard）、docs
  （action owner + UI projection）、bilingual（derived doc/view + changes 投影）。
- `ops/area.rkt`：多编辑区 area-slot / checkout / switch（M-0..M-9）。
- `render/scene.rkt`：world -> 纯文本 scene。
- `host/effects.rkt`：fs/read/write/job service effect 解释器 + headless loop。
- `host/services.rkt`：host-owned filetree scan service（IO 只留在 shell）。
- `host/event.rkt` + `host/tui.rkt` + `edit.rkt`：终端事件适配、最小 TUI 循环、
  timer effect 线程与 session 读写；可直接 `racket rebuild/edit-tui/edit.rkt`。
- `ops/step.rkt` 鼠标：点击落点、拖选、seam drag、滚轮。
- `plugins/workspace.rkt`：纯 workspace/source 切片、changes debounce timer、
  `workspace-analysis` job + version CAS。
- `plugins/racket-color.rkt` / `c-color.rkt`：使用复制到 `lang/` 的纯语言层词法/
  着色/缩进；`plugins/indent.rkt` 使用真实语言层缩进；`plugins/completion.rkt`
  的 Racket/C 候选接入 `lang/*/completion`，`docs` 本地定义接入语言层解析
  （无 `#lang` 片段退回行匹配）。
- `persist/snapshot.rkt` / `io.rkt`：纯 session 快照/恢复 + 文件读写边界。

## 尚未迁移（下一阶段）

- 完整语言层服务：Racket/C 跨 buffer 补全/文档/man 服务（基础词法/着色/缩进已接入）。
- docs/completion 的完整行为（文档队列/锁定/异步库文档/跨 buffer workspace）。
- workspace 真实 AST 分析（当前是纯 token/symbol 索引 + async timer/job 框架）。
- bilingual 行级翻译/反译/动态词典/异步 job。
- 终端 TUI 的增量渲染 / 鼠标拖动 seam 细节 / 插件浮层渲染（当前是整屏重绘 + 纯 scene）。
- 旧 `edit-tui/` 行为全量 parity 迁移与切换入口。
