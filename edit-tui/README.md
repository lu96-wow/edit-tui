# edit-tui

按 `DESIGN.md` 实现的纯函数式 world + 纯 S-expr 状态 + 极薄 shell。

## 文档

- [`DESIGN.md`](DESIGN.md)：总体架构与实施阶段
- [`API.md`](API.md)：插件公开面 / core 边界 / 显示资源
- [`DATA.md`](DATA.md)：数据形状 / revision / 插件状态 codec / 线程边界
- [`RENDER.md`](RENDER.md)：渲染层 / 增量渲染 / theme / paint 管线
- [`ASYNC.md`](ASYNC.md)：异步 runtime / job worker / timer / IO worker
- [`PARITY.md`](PARITY.md)：原 edit-tui 功能细节清单 / 重构不丢功能基线

## 测试

```sh
bash edit-tui-test/run.sh
```

覆盖 world roundtrip / snapshot、纯 edit + hook（pair / undo / redo）、
workflow（open/save/quit/close + canned io-result）、增量渲染 / 软件光标 / overlay /
theme、异步 job/timer/io、color 合成与 focus/bracket parity、输入栏 / placement /
docs face / error 格式 / mode 判定，以及语义层与语言层无 host/IO 依赖、无模块级可变
缓存的静态检查。

运行时可用：

```sh
racket edit-tui/edit.rkt [文件或目录]
```

## 已实现

- `core/model/world.rkt`：完整纯 `world` 与 `world<->sexpr` roundtrip；没有任何
  procedure/box/线程/可变对象进语义状态。
- `core/model/doc.rkt` / `view.rkt` / `store.rkt`：不可变 document（role/text/faces/
  history/version/meta）、view、store；纯编辑 / undo / redo；version 由 store 递增分配。
- `core/ops/edit.rkt`：raw 编辑、选区替换、多光标、导航、kill-line、replace-text/lines。
- `core/ops/hook.rkt` / `surface.rkt`：纯 before/after/changes hook pipeline；owner ps 写回；
  异常转 error/flash。
- `core/ops/step.rkt`：纯事件 `step(caps, world, event) -> (values world' effects)`；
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
- `api/*`：按能力拆分的插件公开面（value/query/edit/doc/resource/workspace/display/
  layout/session/runtime/action/plugin/state-codec + `api/lang/*`）；旧 `api/state.rkt` 已删除，
  统一保留 `api/session.rkt`。插件不再直接 require `lang/` 内部模块。
- `core/model/display.rkt` + `core/ops/display.rkt` + `api/display.rkt`：core 显示资源
  （owner + key 定位，doc + primary view，内容写入 / 关闭级联）；bootstrap 按显示资源装配默认面板。
  插件构造器不再接收固定 `#:view`；插件在 sync 中按需 `display-ensure!` 自己的显示资源，
  内容/光标统一走 `display-write!` / `display-set-cursor!`；`#:display-scopes` 每帧按
  display owner/key 解析成 frame view-scopes（支持运行时新建显示资源）。插件状态不再保留
  固定 view-id 字段；bootstrap 不再导出显示面板固定 ID 常量。
- 插件：pair（完整 lexer/ownership/#include 规则）、indent、layout、resources、
  filetree（插件自有异步 scan/search service、输入栏提交、创建/重命名/删除 action、
  查找会话与祖先展开定位；不依赖 core 认识 filetree）、bracket-color
  （纯 face + changes hook）、completion（timer/job/overlay/key-owner/guard）、docs
  （action owner + UI projection）、bilingual（derived doc/view + changes 投影）。
- `ops/area.rkt`：多编辑区 area-slot / checkout / switch（M-0..M-9）。
- `render/scene.rkt`：world -> 纯文本 scene。
- `render/bridge.rkt`：壳持有的 `render-state`（core buffer/view 复用 + core
  `render-display-patch` 缓存）；纯 doc version 未变时复用对象，变化时同步；插件
  overlay 作为额外 core panel 叠加；输出 render / selection 增量 pieces。
- `render/paint.rkt`（纯）：pieces + screen -> paint ops
  `(clear) | (draw row col text attr) | (cursor row col) | (cursor-hide)`。
- `config/`（纯数据/源码配置）：`config/settings.rktd` 总开关；`config/messages/{en,zh-CN}.rkt` 唯一文案 catalog；`config/keymap/<feature>.rktd` 声明命令绑定与多语言 help；
  `config/theme/*.rkt` 与 `<feature>/theme.rkt` 颜色配置；`rebuild/` 中完成启动装配、
  有效 keymap 构建、help 自动生成与插件过滤。`host/render.rkt` 安装 tui 样式并把
  face / overlay attr 翻译为带颜色 / 属性的终端 bytes。
- `host/tui.rkt`：冷启动 / resize 时 clear + 全量，其余写增量 paint bytes；
  通过 `tui:on-source` 接收异步 job / timer / io 事件并重绘。
- `host/runtime.rkt`：异步 shell runtime —— job worker 线程池、IO worker、timer
  运行时与幂等派发；结果统一进 event-channel，再送回纯 `step`。
- `host/effects.rkt`：同步 effect 解释器 + headless loop（同一 effect/event 协议，
  可注入 mock IO，供脚本 / 单测使用）。
- `host/services.rkt`：仅保留与插件无关的通用 host service 扩展点；具体插件的 service 由插件自己声明。
- `api/fs.rkt` / `api/resource.rkt`：core 提供文件系统只读能力与文件资源管理能力，插件通过 API 组合调用。
- `host/event.rkt` + `host/tui.rkt` + `edit.rkt`：终端事件适配、最小 TUI 循环、
  timer effect 线程与 session 读写；可直接 `racket edit-tui/edit.rkt`。
- `core/ops/step.rkt` 鼠标：点击落点、拖选、seam drag、滚轮。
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

`edit-tui/` 已完成全部重建（详见 [`PARITY.md`](PARITY.md)），
是安装脚本 / 顶层 README 的唯一运行入口；旧 `edit-tui/` 已从仓库移除。

- Racket workspace 使用真实源码/模块分析（`analysis.rkt` + `analysis-edit` +
  async full/edit job + `(doc-id, version)` CAS），completion / docs / bilingual
  共享跨 buffer 分析结果。
- docs：本地定义优先、require wrapper 解析、C 本地 + libc/man、FIFO 历史 / 锁定 /
  自动锁定 / 异步 job / 状态栏 `doc-lock`；翻译 mirror 通过 `doc-binding`
  按 翻译词 -> 原词 复用源文档查询。
- completion：停顿 600ms 后自动弹出（继续输入会立即收起）、`C-o`、workspace/require 候选、C `#include` 空 prefix、
  popup 几何与宽字符截断、docs/show 联动、accept suffix + suppress-next；支持通过
  插件 `doc-binding` 扩展绑定对翻译文档补全（候选按 mirror 词形翻译/过滤）。
- bilingual：语言包（`lang/racket/bilingual/data/<target-language>.rktd`，按 settings
  `translation.target-language` 选择）+ 动态词典、源/镜像双向翻译、debounce + translate /
  translate-edit / retranslate / word job、viewport 同步、detach/reattach、关闭清理；
  为 mirror 注册独立 `doc-binding`（source did / mode / 双向词映射）。
- color/face：sync dirty-line 增量重算（缓存放 `world.derived.face-cache`，可重建、不进 snapshot）
  与 async face worker（`face/compute` effect、按 doc 合并最新请求、`face-result`
  doc face-key + delta 行 / full 回退、version CAS、重绘）。
- layout split/close/focus hook 扩展点；resource 级纯 `command-stack` 动态键表；
  预建 0..9 多编辑区；行号开关 / help / status / error 格式 / restore 细节对齐。
- 插件组合能力：插件 spec 可贡献 hook / command / action / input-handler / service /
  overlay / theme / help-lines / doc-binding / projection 查询；core 只管窗口、面板、文件资源、
  world 状态、接口与显示能力。文件树的服务、输入流程、IO 完成 action、主题 face 和
  帮助文本都在 `plugins/filetree.rkt` 内，不进入 `ops/workflow` / `host/services` /
  `config/*`。
- 事件 / 副作用协议显式化为 `core/event.rkt` + `core/effect.rkt` + `api/event.rkt`；
  errors 从 session 拆成独立 `world.errors` core slice。
- `api-contract.rkt` 锁定每个 `api/*` 模块的公开导出集合，导出面变化必须显式更新测试。
- `plugin-migration.rkt` 验证自定义插件不依赖默认装配：自己 ensure 显示资源、写内容/光标、
  挂载 view，并让 display-scopes 生效。
- 所有语义状态保持可序列化 S-expr；插件状态、pending-op、job/timer/face 结果协议
  都不保存 closure 或可变对象。
- worker 读不隔离：effect/job 携带只读不可变 snapshot，service 用同一套 `q-*` 查询
  直接读对应版本文档/workspace/open texts；写回只通过纯结果 + `step` 版本 CAS。
  `session.jobs` 只保存 request descriptor，不保存 snapshot。
