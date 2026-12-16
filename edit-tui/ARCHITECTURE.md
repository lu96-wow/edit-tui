# edit-tui 架构：能力清单、逻辑分区与核心冲突

这份文档从 repo core 的能力出发，反过来整理 edit-tui 需要什么、这些能力应该落在哪一层，
以及当前实现里仍然存在的核心冲突。目标不是保留旧结构，而是让每一层只有一种变化原因。

---

## 1. edit-tui 到底需要哪些能力

按“谁拥有数据 / 谁解释变化”列出完整清单：

| 能力 | 必须解决的问题 | 现有主要模块 |
|---|---|---|
| 纯值词汇 | point / range / selection / change / rect / key / command-table | `edit-tui/core/*`、`editor/api/value.rkt` |
| 文档运行时 | buffer / view / document / history / face 的唯一可变拥有者；user / ui(host projection) / derived 三类文档 | `editor/engine/*` |
| 文档查询 | doc/view 文本、版本、kind、point、viewport、face、id 集合 | `editor/engine/read.rkt`、`editor/api/read.rkt` |
| 用户编辑 | insert / delete / paste / undo / redo / replace / selection / viewport；before/after hook 与 changes 流 | `editor/ops/*`、`editor/engine/user-write.rkt`、`editor/api/edit.rkt` |
| 宿主投影写回 | status / filetree / resources / input / completion / docs / errors 等 UI view 内容 | `editor/engine/ui-write.rkt`、`editor/api/view.rkt` |
| derived 文档 | 插件拥有的派生文本、doc 级投影基线、按行增量 / full fallback、CAS、face track | `editor/engine/derived-write.rkt`、`editor/derived.rkt`、`editor/api/derived.rkt` |
| 后台 face | 捕获 document 版本的 face target；整轨 swap；单 writer；paint signal | `editor/face-target.rkt`、`editor/face-submit.rkt`、`editor/api/face.rkt`、`host/face-jobs.rkt` |
| 资源与文件 | 已打开文档元数据（path / name / mode / dirty / saved-version / command-stack）；view 成员关系归 engine；打开 / 保存 / 关闭 / 新建 view | `editor/resource.rkt`、`editor/mode.rkt`、`host/open.rkt`、`host/close.rkt`、`host/prompt.rkt`、`host/views.rkt` |
| 布局与焦点 | split tree、layout pane 值、tabs、sidebar / docs / errors 显隐、resize / seam、方向焦点 | `edit-tui/core/layout/*`、`core/pane/*`、`core/projection/*`、`core/focus/*`、`editor/layout.rkt`、`host/layout.rkt` |
| 多编辑区 | current frame = chrome + current area；inactive area 只存 editor-only layout；跨 area view 定位 / 切换 | `editor/area.rkt`、`app/layout.rkt`、`host/open.rkt` |
| 命令与输入 | key token、command-table、scope、pending 前缀、command mode、input / placement / mouse 模式 | `edit-tui/core/command/*`、`host/keymap.rkt`、`host/input/*`、`features/{input,placement,mouse}/*` |
| 扩展点 | hook（validate / transform / derive / observe）+ contributions（sync / overlay / timer / job-service / job-result / command / key-owner） | `editor/points.rkt`、`hooks.rkt`、`contributions.rkt`、`plugin.rkt`、`plugin-runtime.rkt` |
| 插件与功能 | pair / indent / color / layout / filetree / resources / completion / docs / workspace / bilingual | `plugins/*`、`lang/*` |
| 异步运行时 | job ledger + worker runtime；timer runtime；workspace analysis；source-store（buffer 优先于 disk） | `core/job/*`、`editor/job.rkt`、`editor/timer.rkt`、`host/{jobs,timers,source,workspace}.rkt` |
| 会话与持久化 | flash / pending / modal / pointer / find / errors / jobs / async / quit；`.editdata` 最小会话缓存 | `editor/state.rkt`、`editor/error.rkt`、`persist/*`、`host/persist.rkt` |
| 渲染与宿主 | layout panes -> core render panels -> render patch；theme / style -> tui；事件循环；action 解释 | `app/*`、`host/render/*`、`config/theme/*`、`edit.rkt` |

---

## 2. 从能力倒推出的逻辑分区

依赖方向必须单向：

```text
repo core (text / buffer / view / render panel / render 值)
        ↑
edit-tui/core (layout tree / layout pane / projection / focus / command / job / face 纯值)
        ↑
editor/engine (文档运行时：read / edit / ui projection / derived / viewport / lifecycle)
        ↑
editor/state + editor/ops + editor/layout + editor/area + editor/resource
        ↑
editor/plugin + editor/api/* （插件能力边界）
        ↑
features + plugins （领域能力）
        ↑
host/* + app/* （装配、IO、runtime、事件、渲染）
```

### 2.1 `core`：纯应用模型，不碰 state / engine / IO

- layout tree / solve / ops；layout pane 资源值；layout pane → core render panel 投影；焦点导航；
- command key / table / mode；job ledger / service；face / style 纯值。
- **两个词汇固定区分**：
  - `pane`（`edit-tui/core/pane`）：宿主布局资源（id / kind / views / active / fixed / hidden / restore / borders / face / weight）；
  - `render panel`（`rebuild/core` 的 panel）：渲染输入值（view / rect / borders / deep / face / weight）。
  投影层负责把 layout pane 转成 core render panel；`rebuild/core` 的 panel API 在投影文件里统一用 `r:` 前缀，避免与 pane 混淆。

### 2.2 `editor/engine`：唯一可变文档拥有者

- 只做对象生命周期、读写能力、投影 / face / 版本 / 缓存；
- 不碰 state、插件、layout、host IO；
- 能力模块单向依赖内部 `store.rkt`，不反向把 store 变成公开聚合面。

### 2.3 `editor/state`：纯 State 按轴组合

- `editor-core`：文档 / 资源 / 布局 / 插件状态等“编辑器核心”；
- `editor-session`：输入 / placement / 命令模式 / 指针 / find / job / error / flash 等宿主会话；
- `app-state = editor-core + editor-session`；
- editor 操作只改 core，会话层只改 session；
- `editor` 实例与 State 分离：`editor` 只保存 wiring + engine；host-owned services / caches
  放在独立的 `editor-host` 子结构，不伪装成 editor 固有状态。

### 2.4 `editor/plugin` + `editor/api/*`：插件能力边界

插件只拿“能力”，不拿内部对象：

- `api/value.rkt`：纯值 / command 词汇；
- `api/state.rkt`：State 查询 + 有限会话更新；
- `api/resource.rkt`：resource 只读查询 + mode；
- `api/read.rkt`：doc/view 只读查询；
- `api/edit.rkt`：编辑操作面；
- `api/view.rkt`：UI view / viewport / face track 写回；
- `api/derived.rkt`：derived 投影写 / 查询；
- `api/face.rkt`：后台 face target / submit；
- `api/layout.rkt`：布局操作面 + 焦点 / pane 查询；
- `api/runtime.rkt`：job / timer / overlay / workspace 只读；
- `api/action.rkt`：跨层 action 值；
- `api/plugin.rkt`：plugin / hook / context 构造面。

每个插件只 require 自己需要的 api 模块；`host-api.rkt` 是宿主装配面，额外暴露
engine 生命周期、state / resource 写入口、plugin runtime、area、timer service、render。

### 2.5 `features` / `plugins`：领域逻辑

- `features/*`：app / chrome 级交互（input / placement / mouse / sidebar / find / replace /
  open-buffers）；
- `plugins/*`：编辑扩展点 / 命令 / 面板 / 异步能力；
- 两者都不能直接摸 engine / host / IO（插件需要的跨层请求通过 action / contribution）。

### 2.6 `host` / `app`：组装与副作用

- `host/*`：IO、runtime、source / workspace 同步、布局挂载、prompt、持久化；
- `app/*`：bootstrap 装配、事件循环、action 解释、每帧投影；
- `persist/*`：只读写纯数据，不认识插件内部对象。

---

## 3. 已解决的核心冲突

### 3.1 engine 的“能力拆分”曾只是表面，`store.rkt` 实际是 god module

**问题**：`store.rkt` 同时定义结构、创建、删除、只读查询，`read.rkt` / `lifecycle.rkt`
只是把 store 的名字重新 provide；能力模块之间互相通过 store 拿到一切。

**解决**：`store.rkt` 收为内部存储层，只提供结构 + `store-*` 底层查找 / 写入 /
缓存失效原语。真正的对外能力重新落位：

- `read.rkt` 定义全部 `engine-*` 查询与文本 / 行缓存；
- `lifecycle.rkt` 定义 `make-engine`、buffer / view / derived buffer 创建删除；
- `apply.rkt` / `user-write.rkt` 只依赖 read + store 原语；
- `ui-write.rkt`（原 `ui-projection.rkt` 合并进来）与 `derived-write.rkt` 共享
  `projection-write.rkt`；
- `viewport-write.rkt` 只依赖 read。

### 3.2 `editor/api.rkt` 是新的单体门面，插件被迫拿到全部能力

**问题**：core 已经拆成 `rebuild/core/api/*`，但 edit-tui 仍用一个 340 行的
`editor/api.rkt` 导出 state、resource、query、edit、view、layout、runtime、plugin 所有名字；
插件全部 require 同一个文件，边界无法检查。

**解决**：拆为 `editor/api/{value,state,resource,read,edit,view,derived,face,layout,
runtime,action,plugin}.rkt`；插件与 features 按需 require；`host-api.rkt` 聚合宿主面。
`test/layers.rkt` 改为扫描全部 `editor/api/*` 并禁止插件回到旧的 `editor/api.rkt`。

### 3.3 `editor` 实例把不可变 wiring 和宿主可变 cache 混在一起

**问题**：`editor` 同时存 plugins / hook registry / contributions / engine 和
`timer-service` / `command-table-cache` / `workspace` / `sources`，让 host-owned
派生缓存看起来像 editor 固有状态。

**解决**：`editor` 只保留 wiring（engine / registry / contributions / plugins）和内部
`host` 槽；`editor-services` 单独保存 host-owned services / caches。对外 helper
（`editor-workspace` / `editor-sources` / `editor-timer-service` /
`editor-command-table-cache`）保持原调用形状，但数据归属明确。

### 3.4 State 的 core 字段曾平铺在一个大 struct 里

**问题**：`editor-core` 把 plugin-states / workspace-root / resources / layout / areas /
current-area / area-slot / layout-config / view-scopes / screen / id 计数器放在同一层，
“多个状态组合”只能靠注释和 accessor 命名区分。

**解决**：`editor-core` 拆成 `plugin-states + editor-documents + editor-frame`：
`editor-documents` 管 workspace-root / resources / doc+view id 分配器；
`editor-frame` 管 layout / areas / current-area / layout-config / view-scopes / screen /
pane id。对外 `state-*` 查询与更新 API 保持不变，调用点不扩散。

### 3.5 `next-view-id` 同时分配 doc-id 与 view-id

**问题**：打开文件 / 创建 derived 文档时，`open.rkt` 与 `derived-buffer.rkt` 用
`state-next-view-id` 同时作为 doc-id 和 view-id；新建 view（`host/views.rkt`）又只消耗
view id，导致两个 id 空间事实上混在一起。

**解决**：State 增加独立的 `next-doc-id`（与 `next-view-id`、`next-pane-id` 并列）；
打开文档 / 创建 derived 文档分别分配 did 与 vid，新建 view 只分配 view id；最小会话快照
同时保存 / 恢复两个计数器，并兼容旧 session 缺省值。

### 3.6 `resource.views` 与 `buffer.views` 两份拷贝

**问题**：`resource.views` 与 core `buffer.views` 是同一事实的两份拷贝，需要在
open / views / close / persist 手工同步，任何漏同步都会产生漂移。

**解决**：`resource` 删除 `views` 字段，只保留 id / doc-id / path / name / mode /
command-stack / saved-version。view 成员关系唯一真相归 engine：
- `engine-view-ids-for-doc` 按 `buffer.views` 顺序返回 view id；
- 新增 `editor-resource-for-view`（由 view 找 doc-id，再由 doc-id 找 resource）；
- resources 面板、open / close / views / bilingual / persist 全部改走 engine 查询；
- 最小会话快照不再重复保存 resource.views。

### 3.7 两套 panel / layout 词汇同名不同义

**问题**：`edit-tui/core/panel`（布局资源）和 `rebuild/core` 的 panel（渲染值）同名不同义，
调用点依赖 `p:` 前缀猜测，阅读时容易混淆。

**解决**：
- edit-tui 布局资源统一命名为 `pane`：`core/pane/*`、`pane?`、`pane-id`、`pane-kind`、
  `make-pane`、`layout-pane-*`、`editor-focus-pane-id`、`state-next-pane-id` 等；
- `layout` 树的 `panel-map` / `leaf-panel-id` 等同步改为 `pane-map` / `leaf-pane-id`；
- projection / focus / app 中凡使用 `rebuild/core` render panel API 的地方统一
  `(prefix-in r: ...)` 显式标成 `r:make-panel` / `r:empty-panel` / `r:panel-view`；
- 序列化字段与旧 session 读取保留 `panels` / `next-panel-id` 兼容回退。

---

## 4. 接受的设计（不再作为冲突）

1. **插件拥有编辑器全部能力**
   - 插件设计目标是能像编辑器自身一样操作编辑器；`editor/api/*` 按能力拆模块只是为了让
     require 关系清晰，不是权限沙箱。插件通过公开能力面拿到 state 查询 / 操作面即可，
     不额外增加运行时权限守卫。

2. **host 直接调用 docs / bilingual 的 owner API**
   - `host/docs.rkt` 调 `docs-show-name!`、`host/bilingual.rkt` 调 `bilingual-bind!/unbind!`
     是 host 对插件显式 owner API 的编排调用：输入输出都是纯值 `(state / ps / actions)`，
     host 只负责按 owner 写回一次。
   - 与“插件 -> 插件”需要解耦的跨插件请求（走 action）不同，这类 host 编排调用改为通用
     action 分发只会增加 payload 定义和间接层，当前直接调用更简洁。

---

## 4b. 仍需解决的核心冲突（按优先级）

1. **文档角色词汇冲突**
   - `'ui` 既表示 status/filetree 这类宿主投影，也承载 help 这种可放进 editor pane 的
     只读文档；`'derived` 是插件拥有文本，但“投影 view”和“doc kind”混在一起叫。
   - 方向：把“宿主投影文档”和“可展示的只读文档 / derived 文档”在词汇与生命周期上分开，
     明确哪些 pane kind 可以挂哪些 doc role。

2. **宿主缓存仍通过 editor handle 访问**
   - `workspace` / `sources` 已移到 `editor-services`，但仍通过 `ed` 访问；
     后续可进一步成为 host runtime 显式参数，让插件只通过只读 capability 拿到 workspace。

## 5. 推进原则

- 每次只解决一个核心冲突，先改结构 / 边界，再改调用点，最后更新 `test/layers.rkt`；
- 公开能力按 `api/*` 拆分，内部模块不反向聚合；
- State 是纯值，engine 是唯一可变文档对象图，host 才做 IO / 线程 / channel；
- 新增能力先问：属于 engine 读写、纯 State、插件 capability、feature，还是 host runtime？
- 不为单一实现保留通用抽象；能删的机制先删，再补必要边界。
