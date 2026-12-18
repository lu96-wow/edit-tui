# edit-tui API 边界

## 分层

```text
core/                      纯文本引擎：document / view / panel / render
  ↑
edit-tui/core/             编辑器内核：model / ops / 资源 / 全局状态 / 显示资源 / 事件 / 扩展协议
  ↑
edit-tui/api/              插件 / 自定义装配唯一公开面
  ↑
plugins/ + config/         具体功能组合
  ↑
app/ + host/               装配、终端、IO、timer / job shell
```

约定：

- `edit-tui/core/` 是 core 内部实现；插件不得直接 require `core/` 内部模块。
- 插件只 require `edit-tui/api/*`；语言能力后续只走 `api/lang/*`。
- `edit-tui/core/model` 持有纯 state，`edit-tui/core/ops` 持有纯操作。
- `core/event.rkt` / `core/effect.rkt` 定义纯数据事件与副作用协议；errors 是独立 core slice（`world.errors`）。
- 根 `core/` 不依赖 edit-tui；edit-tui 只通过根 `core/api/*` 使用纯值 / buffer / view / panel / render。

## 插件公开面

| API | 职责 |
|---|---|
| `api/value.rkt` | 纯值、key/command DSL、face/style |
| `api/plugin.rkt` | `make-plugin` / hook / command / guard / 插件状态读写 |
| `api/query.rkt` | 只读查询：`q-*` 与纯 doc/view/resource 访问器、坐标查询 |
| `api/edit.rkt` | 用户编辑操作面 |
| `api/doc.rkt` | doc/view/derived 生命周期与 face 写回（不含 projection 内容/光标写口） |
| `api/resource.rkt` | 文件资源写操作与路径匹配 |
| `api/workspace.rkt` | workspace 全局状态视图 / derived 切片 |
| `api/display.rkt` | core 显示资源：open/ensure/close/write/cursor |
| `api/layout.rkt` | layout / pane / view 挂载 |
| `api/session.rkt` | input / placement / find / flash / session 操作 |
| `api/runtime.rkt` | job / timer / overlay / action / effect |
| `api/event.rkt` | core event 构造器与 predicate（key/paste/resize/mouse/timer/job/io/face） |
| `api/action.rkt` | action 构造 |
| `api/fs.rkt` | 只读文件系统能力（job / worker 侧） |
| `api/state-codec.rkt` | 插件纯状态记录 / alist 辅助 |
| `api/lang/shared.rkt` | 语言层共享 edit / bracket 纯算法 |
| `api/lang/racket.rkt` | Racket 语言能力、source/codec |
| `api/lang/c.rkt` | C 语言能力 |
| `api/lang/bilingual.rkt` | Racket 双语模型 / 词典 / 翻译器 |
| `api/lang/source.rkt` | 语言无关 source snapshot/store |

已删除重复入口：
- 旧 `api/state.rkt`（与 `api/session.rkt` 重复）
- `api/doc.rkt` 中原 projection 内容 / 光标写入口（统一收口到 `api/display.rkt`）
- `api/workspace.rkt` 中 `world-analysis-*` 兼容入口
- `app/bootstrap.rkt` 的显示面板固定 ID 常量（测试改用 `q-display-*-for`）
- `session.errors` 旧位置（迁到 `world.errors` 独立 slice）

## 显示资源

显示资源是 core 管理的运行时资源，通过 owner + key 定位：

- 身份：`display-id`，由 `world.displays` 分配；
- 定位：`(owner . key)`，owner 为 `'core` 或插件 id，key 是该 owner 的纯数据命名空间；
- 内容：`doc-id`（projection / derived / system）；
- 挂载：默认 `view-id` 是 primary view，布局层可再挂额外 view；
- 生命周期：`display-open!` / `display-ensure!` / `display-close!`；
- 写入：`display-write!` / `display-write-lines!` / `display-set-cursor!`；
- 插件内容 / 光标写入只走 display API，不再直接调用 `world-set-view-content!` / `world-set-view-cursor!`。

core 不认识 `status` / `docs` / `completion` 等具体功能名；默认装配在 `app/bootstrap.rkt`
按 owner + key 创建，具体功能应在自己的 owner 命名空间中 ensure 显示资源。

## 自定义入口

当前是代码级装配：

```racket
(bootstrap #:plugins (list ...)
           #:services (list ...))
```

默认装配在 `app/plugins.rkt` + `bootstrap`；`config/*.rkt` 是纯配置数据。
当前没有运行时用户插件发现 / 配置文件加载。
