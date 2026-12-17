# rebuild/edit-tui

按 `DESIGN.md` 实现的纯函数式 world + 纯 S-expr 状态 + 极薄 shell。

## 文档

- [`DESIGN.md`](DESIGN.md)：总体架构与实施阶段
- [`RENDER.md`](RENDER.md)：渲染层 / 增量渲染 / theme / paint 管线
- [`ASYNC.md`](ASYNC.md)：异步 runtime / job worker / timer / IO worker
- [`PARITY.md`](PARITY.md)：原 edit-tui 功能细节清单 / 重构不丢功能基线

## 测试

```sh
bash rebuild/edit-tui-test/run.sh
```

覆盖 world roundtrip / snapshot、纯 edit + hook（pair / undo / redo）、
workflow（open/save/quit/close + canned io-result）、增量渲染 / 软件光标 / overlay /
theme、异步 job/timer/io、color 合成与 focus/bracket parity、输入栏 / placement /
docs face / error 格式 / mode 判定，以及语义层与语言层无 host/IO 依赖、无模块级可变
缓存的静态检查。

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
- 插件：pair（完整 lexer/ownership/#include 规则）、indent、layout、resources、
  filetree（异步 scan / search / 创建 / 重命名 / 删除、查找会话与祖先展开定位）、bracket-color
  （纯 face + changes hook）、completion（timer/job/overlay/key-owner/guard）、docs
  （action owner + UI projection）、bilingual（derived doc/view + changes 投影）。
- `ops/area.rkt`：多编辑区 area-slot / checkout / switch（M-0..M-9）。
- `render/scene.rkt`：world -> 纯文本 scene。
- `render/bridge.rkt`：壳持有的 `render-state`（core buffer/view 复用 + core
  `render-display-patch` 缓存）；纯 doc version 未变时复用对象，变化时同步；插件
  overlay 作为额外 core panel 叠加；输出 render / selection 增量 pieces。
- `render/paint.rkt`（纯）：pieces + screen -> paint ops
  `(clear) | (draw row col text attr) | (cursor row col) | (cursor-hide)`。
- `config/theme.rkt`（纯）：默认 theme 数据；`host/render.rkt` 安装 tui 样式并把
  face / overlay attr 翻译为带颜色 / 属性的终端 bytes。
- `host/tui.rkt`：冷启动 / resize 时 clear + 全量，其余写增量 paint bytes；
  通过 `tui:on-source` 接收异步 job / timer / io 事件并重绘。
- `host/runtime.rkt`：异步 shell runtime —— job worker 线程池、IO worker、timer
  运行时与幂等派发；结果统一进 event-channel，再送回纯 `step`。
- `host/effects.rkt`：同步 effect 解释器 + headless loop（同一 effect/event 协议，
  可注入 mock IO，供脚本 / 单测使用）。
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
- `persist/snapshot.rkt` / `io.rkt`：durable 子集快照/恢复（layout / areas / resources 相对路径 / user 文本与 view 选区/视口 / id 计数器；不保存 undo 历史、UI 内容、session 瞬时态、插件请求 id），旧 schema 直接拒绝；纯文件读写边界。
- 模块级隐式缓存已清理：语言层的 man / doc-html / docs / pool / module-index 不再在
  module top 持有可变 cache / delay，需要缓存的调用方自行显式持有。

## 当前完成状态

`rebuild/edit-tui/` 已与旧 `edit-tui/` 功能对齐（详见 [`PARITY.md`](PARITY.md)），
并且是安装脚本 / 顶层 README 的活跃运行入口；旧 `edit-tui/` 保留作行为对照。

- Racket workspace 使用真实源码/模块分析（`analysis.rkt` + `analysis-edit` +
  async full/edit job + `(doc-id, version)` CAS），completion / docs / bilingual
  共享跨 buffer 分析结果。
- docs：本地定义优先、require wrapper 解析、C 本地 + libc/man、FIFO 历史 / 锁定 /
  自动锁定 / 异步 job / 状态栏 `doc-lock`。
- completion：180ms debounce、`C-o`、workspace/require 候选、C `#include` 空 prefix、
  popup 几何与宽字符截断、docs/show 联动、accept suffix + suppress-next。
- bilingual：默认翻译表 + 动态词典、源/镜像双向翻译、debounce + translate /
  translate-edit / retranslate / word job、viewport 同步、detach/reattach、关闭清理。
- color/face：sync dirty-line 增量重算（缓存放 `world.analysis`，可重建、不进 snapshot）
  与 async face worker（`face/compute` effect、按 doc 合并最新请求、`face-result`
  version CAS 整轨 swap、重绘）。
- layout split/close/focus hook 扩展点；resource 级纯 `command-stack` 动态键表；
  预建 0..9 多编辑区；行号开关 / help / status / error 格式 / restore 细节对齐。
- 所有语义状态保持可序列化 S-expr；插件状态、pending-op、job/timer/face 结果协议
  都不保存 closure 或可变对象。
