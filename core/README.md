# core —— 设计与分层

文本引擎 + 显示（buffer / view / panel）+ 渲染值（screen / piece）。

## 设计决策

1. **无 did/vid、无中央 `editor`**：`buffer` / `view` 对象本身就是身份；`panel` 是无身份的值（见 6）。宿主直接持有对象，core 不集中管理多个文档。
2. **操作 = 纯函数 + `compose`/`map`**；状态对象（buffer / view / document / history）可以不纯（functional core / imperative shell）。
3. **多 view 共享一份 document + history**：`buffer` 持 `history`（含当前 document）与 `views`；`view` 指回 `buffer`。
4. **显示单位是 `panel`**：`panel = (view rect borders deep face weight)`。几何（位置 + 大小 + 四条边 + 深度 + 边框 face / 权重）在 panel 上，渲染只吃 `(listof panel)`。
5. **尺寸真相在 `panel.rect`**：view 的 viewport 尺寸是派生量，只能由 `editor/sync.rkt` 的 `panels-sync!` 从 `panel-content` 写进去。换 view 后再 sync。
6. **panel 无身份**：view 可替换，不能拿 view 当身份。命中 / 布局树 / 增删去重由宿主自己记 id。
7. **focus 在宿主**：core 不存 focus；渲染时作为参数传入（`#f | view | (listof view)`）。绘制支持多焦点；取焦点光标位置按单焦点模型。
8. **history 是纯文档版本栈**：不含 who / selections，撤销不回发起视图。
9. **合并完全显式**：编辑本身不含合并策略；一组操作合成一步用 `buffer-with-undo-step`（可嵌套的显式事务）。
10. **写回只有一条路径**：宿主只通过 `api/*` 的公开操作改 `buffer` / `view`；`editor/state.rkt` 的裸 setter 仅在 core 内部模块使用。
11. **三个面分别有操作词汇**：buffer 面 = `buffer-*`（文本 / 历史）；view 面 = `view-*`（选区 / 视口）；panel 面 = `editor/panel-ops.rkt` 的 `panel-with-*` / `panel-shift` / `panel-resize`（值变换，因为 panel 无身份、不可变）+ `panel-set-point!`。空面板的 view 槽是 `#f`：几何 / 命中 / 导航 / 边框照常，内容 / 光标路径跳过。
12. **整 buffer 只读是 buffer 标志位**：`buffer-readonly-flag` 是 O(1) 用户编辑 guard；没有逐字符 readonly 属性轨。显式程序化写（`buffer-replace-range!` / UI 投影）仍可绕过。
13. **文档只有 face 属性轨**：`document = text + face box + revision box`；face 写回就地改盒、不进 history，文本编辑将同一个 row edit 施加到文本轨与 face 轨，保持字符对齐。
14. **无扩展槽机制**：不提供 slot / fork-ctx / 可插拔属性轨；扩展能力由宿主层自行维护。

## 分层

| 层 | 模块 | 性质 |
|---|---|---|
| 值 | `text/base/*`、`view/base/*` | 纯值（含 `view/base/rect.rkt` 几何） |
| 文档 | `text/document.rkt`、`text/command.rkt`、`text/rebase.rkt` | 文本编辑纯；face 盒可含盒；`document` 带渲染 revision |
| 历史 | `editor/history.rkt` | 纯文档版本栈（record / merge / set-current） |
| 对象 | `editor/state.rkt` | buffer / view 可变数据；生命周期与访问器（宿主写只经壳） |
| 操作 / 提交 | `editor/ops.rkt` | 纯算子构造 + buffer / view 提交壳 + 显式事务 |
| panel 操作 | `editor/panel-ops.rkt` | panel 值变换（纯）+ `panel-set-point!`；view 槽可 `#f` |
| 读 | `editor/query.rkt` | 按对象读 |
| 写回 | `editor/attributes.rkt` | face 写回（就地改盒，不进 history） |
| 面板 | `view/panel.rkt` | `panel` 值 + `panel-content` + `panel-at`/`panel-at-all`（命中/命中栈）+ `panel-move`（六向：4 同层 + 2 跨层）+ 屏幕↔内容坐标（都纯） |
| 边框 | `view/border.rkt` | panel 边 → run（owner-first + 同向延续，固定 Unicode 框线） |
| 布局骨架 | `view/layout.rkt` | panels → placements + border-runs（纯；注意与 `view/base/layout.rkt` 的文本折行无关） |
| 渲染 | `view/compose.rkt` `view/patch.rkt` `editor/render.rkt` | pane 合成 → screen → 增量 piece；含分层缓存 / 脏区 |
| 同步 | `editor/sync.rkt` | `panel.rect` → view 尺寸（唯一的尺寸写入口）+ `buffer-add-panel!` |
| 公开 API | `api/{value,buffer,view,panel,render}.rkt` | 按能力拆分的稳定对外层；实现模块不直接暴露给宿主 |

**依赖方向**：`text ← view ← editor ← api/*`；`view/*` 不依赖 `editor/*`。

## 公开 API 分层

`api/` 是唯一对外使用层，按能力拆成五个模块：

| 模块 | 内容 |
|---|---|
| `api/value.rkt` | 纯值：point / range / selection(s) / change / rect |
| `api/buffer.rkt` | buffer 生命周期、编辑提交、历史、face、文本与 face 查询、版本 token、后台 face target |
| `api/view.rkt` | view 生命周期、选区导航、视口操作与查询 |
| `api/panel.rkt` | panel 值 / 值变换 / 命中 / 导航 / 同步 / panel↔文档坐标 |
| `api/render.rkt` | screen / piece 值、全量与增量渲染、焦点光标定位 |
| `api/track.rkt` | 持久化行序列 track 的公开能力（供宿主快照 / 增量行编辑，不暴露 document 内部） |

约定：

- 对外只 require `api/*`；内部实现模块（`text/*`、`view/*`、`editor/*`）不属于公开面。
- 不再使用单一 `editor.rkt` 聚合所有 200+ 名字；不同消费者只拿自己需要的能力。
- 实现函数直接使用公开意图名（如 `view-scroll-to-point!`），不再靠 `rename-out` 改词序。
- `buffer-version` 是 opaque token；document / history / edit-op 的内部结构对外不可见。
- `buffer-face-target` 给后台 worker 一个窄而稳定的整轨写入目标，不暴露 document 对象。

## panel（显示单位）

```racket
(struct panel (view rect borders deep face weight))
;; view    : 显示槽，可替换（换 view = 造新 panel 值）| #f（空面板：无内容，只留几何 + 边框）
;; rect    : 外框矩形（尺寸真相）；内容区 = 按存在的边各内缩 1 = panel-content
;; borders : (listof 'up 'down 'left 'right)，每边可选
;; deep    : 越大越在上；浮窗 = deep 高的 panel（决定内容遮挡 / 命中）
;; face    : 边框 face 符号（#f | symbol | face），宿主设，core 不解释颜色
;; weight  : 边框 face 权重（默认 0）。deep 相同时大的边框格赢；不影响内容 / 命中。
;;           焦点框：焦点 panel 给个大 weight 即可（同层压邻居，仍让位于高 deep 浮窗）。
```

宿主操作（panel 面）：

| 想干什么 | 怎么做 |
|---|---|
| 移动 | `(panel-shift p dx dy)` → 新 panel；调 `panels-sync!` |
| 改大小 | `(panel-resize p w h)` → 新 panel；调 `panels-sync!` |
| 改外框（一次） | `(panel-with-rect p rect)` → 新 panel；调 `panels-sync!` |
| 加 / 删 | 往 `panels` 列表里加 / 去掉 |
| 换 view | `(panel-with-view p v)`（`v` 可为 `#f`）→ 新 panel；调 `panels-sync!` |
| 空面板（占位槽） | `(empty-panel rect borders …)` 或 `(panel-with-view p #f)`：命中/导航/边框照常，**内容透明**（不产出内容 pane），光标 / sync 跳过 |
| 改边框 / 深度 / face / 权重 | `panel-with-borders` / `panel-with-deep` / `panel-with-face` / `panel-with-weight` → 新 panel |
| 焦点框抬边框 | 焦点 panel 的 `#:weight` 调大（同 deep 时边框 face 赢）；`deep` 不变，命中 / 导航不受影响 |
| 分屏 / 切分 / 拖分隔条 | **在 core 外**：算 rect → 产出 `(listof panel)`（core 只吃结果） |
| 命中（鼠标/拖拽） | `(panel-at panels row col)` → 最上 panel \| #f；栈用 `(panel-at-all panels row col)` → 上→下全部（首个 = `panel-at`） |
| 方向导航（焦点） | `(panel-move panels from dir)`，`dir ∈ left/right/up/down`（同层平铺，`panel-neighbor`）+ `front/back`（跨层前后，`panel-depth-neighbor`）→ panel \| #f |
| 屏坐标 → 文档 point（鼠标） | `(panel-screen-position->point panel row col)`；反向 `(panel-point->screen-position panel pt)`（editor 层，要解包 panel.view） |
| 身份 / 增删去重 | **在 core 外**：panel 是值，宿主持有 id ↔ panel 映射 |

## 存在集 vs 可见集（分工）

| | 在哪 | 含义 | 谁维护 |
|---|---|---|---|
| **存在集** | `buffer.views` | 这个文档一共有哪些 view（含未显示的） | core |
| **可见集 / 位置** | 宿主的 `(listof panel)` | 现在屏幕上显示哪些 view、在哪、多深 | 宿主 |

一条不变量：**一个 view 至多属于一个 panel**（不会同时出现在两处），所以 viewport 的 w / h 就是它那个 panel 的内容尺寸，渲染无歧义。

渲染只认可见集（panels），**完全不看 `buffer.views`**。

## 渲染与增量

```
view → screen（文本层 project + overlay 光标/选区）
panels → layout（placements + 边框 run）
       → 逐行合成（按 deep 遮挡）
       → screen
screen-patch(old, new) → piece（render / selection）
```

- `render-display panels focus w h` → screen（全量）
- `render-display-patch panels focus w h cache` → `(values cache render selection)`
  - 缓存是**值**、宿主持有、core 无状态；`#f` = 冷启动
  - 分层：布局层（panels 不变就复用）、内容层（`(document-revision, viewport)` 命中就复用）、合成屏
  - 脏区：只重合成「文本变化行」+ 只 patch 变化行；整帧无变化直接空差量
- 定位（单焦点）：`panel-cursor-position`（几何）/ `panel-cursor-position/visible`（几何 ∩ 已画光标）/ `screen-primary-cursor`
- 坐标：`panel-screen->content` / `panel-content->screen`（纯几何，`view/panel.rkt`）；`panel-screen-position->point` / `panel-point->screen-position`（要解包 view，`editor/query.rkt`）

## 合并与写入口

- 文本提交返回 `#f | (listof change)`（`#f` = 整 buffer 只读拒绝，`'()` = 无变更）；`buffer-edit!` 每次调用 = 一个新撤销步。
- 合成一步：用 `buffer-begin-undo-step!` / `buffer-end-undo-step!` 或 `buffer-with-undo-step`。
- 视图尺寸只经 `panels-sync!`（不要直接 `view-resize!`，那是内部写口）。
- panel 没有 `panel-*!`：位置 / 大小 / view / 边框 / 深度 / face / 权重都走 `editor/panel-ops.rkt` 的 `panel-with-*`（纯），宿主替换自己的 panel 列表项；面板的增删 / 去重 / 身份仍由宿主记。
