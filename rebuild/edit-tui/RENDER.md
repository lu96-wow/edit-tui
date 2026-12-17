# 渲染层设计（rebuild/edit-tui）

渲染层只做一件事：把权威的纯 `world` 投影成终端可执行的绘制片段。
**语义状态永远在 world；shell 只持有可丢弃的渲染缓存与终端 IO。**

## 1. 分层

```text
world（纯，可序列化）
   │
   ├─ render/bridge.rkt       world + shell render-state + overlays
   │                          -> core buffer/view/panel
   │                          -> core render-display-patch
   │                          -> (render-state', render-pieces, selection-pieces, screen, cold?)
   │
   ├─ render/paint.rkt        纯：pieces + screen -> paint ops（S-expr 描述）
   │                          (clear) | (draw row col text attr) | (cursor row col) | (cursor-hide)
   │
   ├─ render/scene.rkt        world -> 纯文本 scene（文本/测试后端用）
   │
   └─ host/render.rkt         impure：安装 theme（tui style 表）并
                              paint ops -> tui bytes（带颜色/属性/光标）
```

依赖方向严格向下：

```text
config/theme.rkt (纯数据)
    ↑
render/paint.rkt (纯)
    ↑
host/render.rkt (tui 后端；唯一解释颜色/属性处)
    ↑
host/tui.rkt (事件循环；只消费 bytes)
```

## 2. 数据与不变量

### 2.1 shell render-state（不是语义状态）

```racket
(render-state
  doc-versions  ; did -> 上次同步的纯 doc version
  buffers       ; did -> core buffer
  views         ; vid -> core view
  core-cache)   ; core render-display-patch 的缓存（含旧 screen / lay / content）
```

不变量：

- 丢掉 `render-state` 后，从同一 world 重新物化必须得到相同 screen。
- `world->sexpr` 永远不包含 `render-state` / core buffer / view / hash 对象。
- 纯 doc version 未变时复用 core buffer，变化时整文档重装并重铺 face；
  不把渲染差量写回 world。
- 模块级不持有可变缓存；`render-state` 由 shell 显式传递。

### 2.2 投影输入

- layout pane → core render panel：`layout->render-panels`（含焦点框）。
- 插件 overlay（`editor-overlay`）→ 额外 core panel：按 view-id 取内容，
  rect/borders/deep/face/weight 来自 overlay 值，最后追加到 panels 末尾。
- 焦点 view 由 `q-focus-view-id` 决定；多 view 共享 doc 时 core buffer 复用。

### 2.3 增量与全量

- `core render-display-patch` 负责格级 diff：
  - 整帧无变化 → 空 pieces；
  - 仅内容 / overlay 变 → 只 patch 变化行；
  - 布局 / 尺寸变 / 冷启动 → 全量合成 + diff。
- `cold?` 为真（首次渲染或屏幕尺寸变化）时，shell 先发 `(clear)`，
  再把全量 pieces 画出；否则只画差量 pieces。
- **软件光标（默认）**：硬件光标始终隐藏；光标由 selection pieces 中
  `attr = (cursor . face)` 的 draw op 绘制（`cursor` style = reverse）。
  `hardware-cursor?` 模式才会输出 `(cursor row col)` + `format-cursor-show`，
  仅作调试/兼容，不作为默认。

### 2.4 face / theme

- 纯 doc/view 的 face 轨是 symbol / `face` 结构；core screen/piece 的 attr 是：
  - `#f`：默认；
  - symbol / `face`：普通文本 face；
  - `(overlay . face)`：overlay 格（cursor/selection/cursor-secondary）叠加底层 face。
- `config/theme.rkt` 只产出纯 `(name style)` 表；不 require tui。
- `host/render.rkt` 启动时把 theme 安装进 tui 样式表，并把 attr 翻译为
  tui 颜色 / 属性 bytes；`render/paint.rkt` 本身不碰 tui。
- 未安装的 face symbol 安全降级为默认样式。

## 3. 测试要点

- 冷启动 / 无变化 / 局部编辑的 pieces 数量与 screen 一致性。
- 丢缓存重新物化与增量物化 screen 文本一致。
- overlay panel 出现在最终 screen。
- paint ops 是纯 S-expr；theme 安装与 attr -> bytes 在 host 层测试。
