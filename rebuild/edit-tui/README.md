# rebuild/edit-tui

按 `DESIGN.md` 实现的纯函数式 world + 纯 S-expr 状态 + 极薄 shell。

## 测试

```sh
bash rebuild/edit-tui-test/run.sh
```

覆盖 world roundtrip / snapshot、纯 edit + hook（pair / undo / redo）、
workflow（open/save/quit/close + canned io-result）、增量渲染 / overlay、
以及语义层与语言层无 host/IO 依赖、无模块级可变缓存的静态检查。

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
  没有续体闭包；quit-confirm 的 y/all/n/nall 与 save/close 后续流程都通过纯
  continuation descriptor 串联（保存成功后自动继续 quit / close）。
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
- `render/bridge.rkt`：壳持有的 `render-state`（core buffer/view 复用 + core
  `render-display-patch` 缓存）；纯 doc version 未变时复用对象，变化时同步；插件
  overlay 作为额外 core panel 叠加；输出 render / selection 增量 pieces。
- `host/tui.rkt`：使用增量 pieces 写终端（冷启动全量清屏一次），支持异步 timer /
  overlay；face/theme 渲染仍是最小纯文本实现。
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
- 模块级隐式缓存已清理：语言层的 man / doc-html / docs / pool / module-index 不再在
  module top 持有可变 cache / delay，需要缓存的调用方自行显式持有。

## 尚未迁移（下一阶段）

- 完整语言层服务：Racket/C 跨 buffer 补全/文档/man 服务（基础词法/着色/缩进已接入）。
- docs/completion 的完整行为（文档队列/锁定/异步库文档/跨 buffer workspace）。
- workspace 真实 AST 分析（当前是纯 token/symbol 索引 + async timer/job 框架）。
- bilingual 行级翻译/反译/动态词典/异步 job。
- 终端 TUI 的 face/theme 渲染、浮层交互细节（增量 patch 与 overlay panel 已接通）。
- 旧 `edit-tui/` 行为全量 parity 迁移与切换入口；真实异步 job worker 池。
