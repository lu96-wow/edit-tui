# edit-tui

这是按“core 纯数据 → editor 操作面 + 扩展点 → plugins → host”模型重建的第一阶段。
能力清单、逻辑分区与核心冲突见 [ARCHITECTURE.md](ARCHITECTURE.md)。

目标不是复制旧 `edit-tui`，而是先立住 **操作面 / 裸 API / 扩展点 / 插件状态** 这四条边界，
继续把 workspace / analysis / 多进程等能力接进来。

---

## 当前实现范围

已经完成：

- `core/`：复用 repo 的纯 core（document / view / panel / rect / render 值）。
- `editor/engine/`：core buffer / view 的唯一可变拥有者；user / ui / derived 文档与 view 分开存储；按 read / user-write / ui-write / derived-write / viewport-write / lifecycle 拆分能力。
- `engine-doc-kind`：用户文档 `'user`、UI 投影文档 `'ui`、插件派生文档 `'derived` 分开；插件默认查询 `editor-user-doc-ids`，derived 用 `editor-derived-*`。
- 整 buffer 只读：`buffer-readonly-flag` / `editor-doc-readonly?`；O(1) 用户编辑 guard，不 materialize 每字符 readonly 属性轨；默认帮助 buffer 使用它。
- 插件 sync / overlay / hook / timer / job / command 抛异常时由 runtime 捕获并 flash，不打断整帧。
- `editor/ops/raw.rkt`：裸操作，不跑扩展点。
- `editor/ops/surface.rkt`：编辑操作面，负责 before / after hooks、plugin-state 线程化。
- `editor/layout.rkt`：布局操作面（split / close / focus / resize / mouse）+ layout 扩展点。
- `C-w ←→↑↓` split 只创建空 panel：不创建新 view，也不复用源 panel 的 view。
- `editor/area.rkt`：多编辑区 checkout / checkin；当前 layout = chrome frame + current editor area，`areas` 只保存非当前 editor-only 布局。
- `editor/resource.rkt` / `editor/mode.rkt`：已打开文档 / path / mode / opened 集合。
- `features/placement/`：打开文件后的目标 editor 选择。
- `features/input/`：输入栏状态 / 编辑接口。
- `features/replace/`：`C-x c f` / `C-x c s` 取主选区文本作为源，当前 buffer 内全局完整 / 子字符串替换。
- `host/open.rkt` / `host/prompt.rkt` / `host/close.rkt`：打开 / 保存退出 / 关闭 buffer。
- `host/help.rkt` + `config/help/default.rkt`：默认帮助 buffer（整 buffer 只读，C-x h 打开 / 聚焦）。
- `editor/job.rkt` / `host/jobs.rkt`：异步 job 账本 + worker runtime。
- `editor/face-target.rkt` / `editor/face-submit.rkt` / `host/face-jobs.rkt`：后台 face 写入 target + 单 worker + paint signal；属性不经过 State / job-result。
- `editor/timer.rkt`：timer runtime + `timer-event` + 插件 `#:handle-timer`。
- `editor/overlay.rkt`：插件浮层描述，host 转 core render panel。
- `plugins/completion/`：本地候选 / debounce / overlay 菜单 / 接受；候选包含 prefix 本身，但只有存在其他候选时才显示 popup；workspace 提供跨 buffer 的 analysis / require 导出，缺省时退回当前 buffer + open-text 解析。
- `plugins/docs/`：docs 面板 / 本地预览 / 异步库文档 / C-x d；FIFO 文档队列（`C-d ←/→` 导航不重排、新查询追加队尾、超限淘汰队首未锁定项）、`C-d l` 锁定、`C-d w` 查当前词、`C-d f` 查当前最内层括号第一个词并自动锁定（光标离开括号范围解锁；状态栏显示 `doc-lock`）；查询失败时保留已有文档内容；本地定义优先查 workspace，面板隐藏时不提交解析 job。
- `editor/points.rkt`：插入点表（name / kind / phases / context），make-hook 校验 operation/phase。
- `editor/hooks.rkt`：typed hook 扩展点 + 有序 pipeline。
- `editor/contributions.rkt`：非 hook 扩展点的统一 registry（sync / overlay / timer / job-service / job-result）。
- `editor/plugin.rkt`：插件描述 + 字段聚合；`editor/plugin-runtime.rkt`：registry 执行器。
- `editor/plugin.rkt`：最小插件值（id / state / hooks / commands）。
- `plugins/pair/`：括号自动配对；所有文件通用（Racket / C 使用各自字面量表，其余 mode 使用通用 `()[]{}""''` 表）。
- `plugins/indent/`：Enter 换行按当前行前导空白对齐。
- `plugins/bracket-color/`：所有非 Racket / C 的 user 文档通用括号深度底色 / 括号提亮 / 配对括号高亮；Racket 与 C 分别在各自 color 插件里合成同一套括号 face，C 同时保留语法高亮。
- `plugins/racket-color/`：Racket 语法 / 同词 / 括号着色。async 下由 face worker 合成完整 face track 并直接写 document face，写完整轨一次 swap；主线程只提交「版本 + 焦点」请求，paint signal 后重绘一次。sync 模式保留原来的主线程增量写回。括号深度背景（括号字符从同层背景色提亮），光标在括号上时高亮严格配对的括号，未匹配 / 字符串 / 注释里的括号不参与。
- `lang/c/` + `plugins/c-color/`：`.c` / `.h` C 模式；C / POSIX / Linux lib 与 `#include` 头文件补全；语法着色（async 走同一个 face worker，sync 走主线程增量写回）；`M-d` 文档（只查 C 的 man 3/2/3p/7，不使用 shell 的 `man printf`；内置索引兜底；完整 libc 文档需安装 `man-pages` / `manpages-dev`；中文页可选 `manpages-zh` / `man-pages-zh`，可用 `EDIT_C_MAN_LOCALE=zh_CN` 强制中文）；C 括号配对 / Enter 保持当前行缩进。
- `plugins/layout/`：通过 `commands` 贡献 split / focus / resize 模式 / close 键位。
- `plugins/filetree/`：sidebar 文件树、目录展开 / 折叠、隐藏文件切换、guarded Enter / C-r / C-h、C-f s 递归查找；生产路径异步扫描。
- `plugins/resources/`：resources 面板、buffer / view 行、dirty 标记、Enter 聚焦；`C-v n` 新建 view，`C-v d` 删除选中 view，`C-f d` 关闭当前行所属文件。
- `plugins/bilingual/`：源 user doc ↔ derived mirror；行级 token 双语映射；默认翻译表来自 `data/racket-zh.rktd`（由外部 `racket-translate-lang-build` 生成，`scripts/import-tables.rkt` 导入）；源变化走 timer debounce + `bilingual-translate` job 异步投影，镜像编辑反译回源仍同步；M-l 只对 Racket buffer 打开 / 聚焦 / 关闭 pair；两个 view 的 viewport 行同步、列按光标行长度比例（不按顶部行）；焦点由 core 的 focused-border 表达，不额外给 panel 设置常驻 pair 边框色；mirror 翻译时按 token 复制源 buffer 的 face（语法 / 同词 / 注释 / 字符串 / 括号等），位置仍基于 mirror 行自身字符索引，不复制 source 列；镜像无 resource / history。
- 打开文件：resource 去重 + placement（方向键 / Enter / Esc / 鼠标）。
- C-s / C-q q / C-q s：save-path / save-confirm / quit-confirm 输入栏流程。
- `host/source.rkt`：把打开中的 editor resource 同步进 source-store；同一 path 上 buffer > disk；未打开/关闭文件由语言层按需读磁盘。
- `persist/` / `host/persist.rkt`：最小会话缓存；`C-q s` 退出时写 `.editdata/session.rktd`，`C-q q` 退出不写；恢复 layout / focus / resources / user buffer / view 状态；插件状态、history、UI 内容不缓存。
- `host/workspace.rkt`：消费 source-store 的权威 snapshot，派生语言 workspace；同步模式下 insert / delete / paste / kill-line / undo / redo 的 changes hook 直接 `analysis-edit`；async 模式下 changes hook 只调度 debounce timer，timer 提交 `workspace-analysis-edit` job；新打开文件 / save-as / 没有 changes 的整篇写回提交 `workspace-analysis` job。两类结果都按 job-id + `(doc-id, version)` 校验安装，连续编辑合并到最新版本。
- `editor/plugin.rkt` 的 `run-plugin-syncs`：按插件顺序执行每帧同步。
- `guarded-command`：插件命令不适用时自动回落到下一张表。
- `core/layout/` / `core/pane/` / `core/projection/` / `core/focus/`：纯布局 / layout pane / core render panel 投影 / 焦点。
- `edit.rkt`：可运行入口；装配在 `app/`，事件 / 渲染 / action 已拆开。
- 启动时只创建空 editor buffer，不自动创建默认 scratch resource。
- `test/`：hooks / ops / plugins / layout / mouse / commands / host 回归。

还没有：

- C-x o completion / docs 焦点切换
- 多进程
- filetree 文件系统自动刷新 / 拖拽

这一阶段先把编辑器最核心的“插入 / 删除”路径跑通，并证明：

> 插件只通过扩展点参与编辑，不直接摸 engine。

---

## 目录

```text
edit-tui/
  edit.rkt            可运行入口 / 终端生命周期
  app/
    bootstrap.rkt     engine / 初始文档 / 初始布局 / 插件装配
    layout.rkt        具体 pane kind 的初始布局
    actions.rkt       action 解释
    frame.rkt         status / 插件 sync / overlay / render
    event.rkt         tui event -> state / 主循环
  core/
    api.rkt            纯值 / 纯算法面（当前复用 repo core）
    command/           key token + command table（纯）
    layout/            split tree / solve / 结构操作 / config
    pane/              layout pane 资源
    projection/        layout pane -> core render panel / 命中
    focus/             方向焦点导航
    face/              face / style 纯值 + 分层合成

  lang/
    README.md          多语言能力层说明
    shared/edit.rkt    语言无关的 line-edit / 增量 splice
    racket/            Racket 词法 / 着色 / 补全 / 文档 / 缩进
    c/                 C 词法 / 着色 / 补全 / man 文档 / 缩进
    source/            解析来源快照 / 缓冲区与磁盘优先级

  config/
    layout/default.rkt 各 kind 的默认布局规则
    theme/default.rkt  默认主题数据（纯，不安装）
    help/default.rkt   默认帮助 buffer 文本 / id

  editor/
    engine/
      store.rkt        engine 内部存储：user/ui/derived doc + view + cache 原语
      read.rkt         只读能力：document / view / point / viewport / face + 文本/行缓存
      user-write.rkt   用户文档写能力：view-action 解释（kind-aware）
      ui-write.rkt     UI 投影写 + 通用 face / cursor
      derived-write.rkt derived 投影写 + CAS + doc 级基线的按行增量 / full fallback
      viewport-write.rkt 通用 viewport 锚点写（行列同步）
      lifecycle.rkt    engine / buffer / view / derived buffer 创建与删除
      projection-write.rkt UI / derived 共享投影内核
      apply.rkt        view-action 内部解释器
      api.rkt          宿主用的全量兼容聚合面
    ops/raw.rkt        裸操作：不触发 hook；含程序化区间替换
    ops/surface.rkt    编辑操作面：validate -> transform -> raw -> derive -> observe；replace-lines 只写 user doc
    derived.rkt        derived view 投影写 / 查询
    layout.rkt         通用布局操作面：split / close / focus / resize + layout hooks
    area.rkt           编辑区：checkout / checkin、area-slot、跨 area view-location
    resource.rkt       已打开文档：path / view / mode / command-stack / saved-version
    mode.rkt           .rkt / #lang racket -> racket，.c / .h -> c，否则 text

    job.rkt            job-result-event / job 账本 State
    error.rkt          core error log（纯 State）+ error buffer lines / faces
    timer.rkt          timer-event / schedule / cancel / editor timer runtime
    overlay.rkt        插件浮层描述
    points.rkt         插入点表 / kind / phase / context 校验
    hooks.rkt          typed hook 扩展点 / 有序 pipeline
    contributions.rkt  非 hook contribution registry
    plugin.rkt         插件描述 / 字段 -> contribution
    plugin-runtime.rkt contribution registry 执行器 + command registry -> table
    state.rkt          纯值：editor-core + editor-session + app-state；state-* helper
    context.rkt        editor = engine + hook registry / contributions / plugins + 内部 host 槽
    api/               插件能力面：value / state / resource / read / edit / view /
                       derived / face / layout / runtime / action / plugin
    host-api.rkt       宿主装配面（额外暴露 engine 生命周期 / 渲染 / state 写入口）
    action.rkt         quit / flash 等 action 数据

  plugins/
    pair/plugin.rkt
    indent/plugin.rkt
    racket-color/plugin.rkt
    c-color/plugin.rkt
    bracket-color/plugin.rkt
    layout/plugin.rkt
    filetree/plugin.rkt
    resources/plugin.rkt
    bilingual/model.rkt
    bilingual/translate.rkt
    bilingual/action.rkt
    bilingual/api.rkt
    bilingual/lexicon.rkt
    bilingual/words.rkt
    bilingual/plugin.rkt
    bilingual/data/racket-zh.rktd
    bilingual/scripts/import-tables.rkt
    completion/plugin.rkt
    docs/api.rkt
    docs/plugin.rkt

  features/
    input/             单行输入栏
    placement/         打开文件后的目标 editor 选择
    mouse/             鼠标 press/move/release、拖选、seam drag
    sidebar/           sidebar tab 切换 / 显隐
    find/              当前 buffer 查找 / 前后匹配项
    replace/           选中文本驱动的当前 buffer 全局替换

  host/
    docs.rkt           completion -> docs 的跨插件 action 解释
    views.rkt          resource view 创建 / 删除 / 挂载操作
    help.rkt           默认帮助 buffer 打开 / 聚焦
    bilingual.rkt      双语 pair：derived mirror 创建 / bind / 清理 / 源行替换
    derived-buffer.rkt 动态 derived doc + view 生命周期
    layout.rkt         host 侧 detach / attach-as-tab / attach-in-new-split
    event.rkt          tui raw -> host 事件
    render/core.rkt    core piece -> tui bytes
    render/theme.rkt   style -> tui 样式安装
    keymap.rkt         命令值 + 分 scope 的 host 内置表
    input/scope.rkt    focus / key-owner -> command scope
    input/dispatch.rkt pending 多键序列 + 命令查找 / 执行
    open.rkt / close.rkt / prompt.rkt   文件打开 / 关闭 / save quit IO
    filetree-io.rkt    filetree 创建 / 删除 / 重命名 / 查找 IO
    jobs.rkt           job worker runtime
    face-jobs.rkt      face writer worker / paint signal
    timers.rkt         timer runtime
    source.rkt         buffer / disk 来源权威索引同步
    workspace.rkt      权威 snapshot -> 语言 workspace 同步

  test/
    hooks.rkt
    ops.rkt
    plugins.rkt
    ownership.rkt      插件状态 owner 写回
    state-split.rkt    core / session 更新互不污染
    resource-path.rkt  workspace root 内相对 / root 外绝对
    ui-incremental.rkt UI view face-only / 文本最小 diff
    panel-resize.rkt   fixed seam 拖动 / hide-show min clamp
    filetree-io.rkt    C-f 创建 / 删除文件、目录
    find.rkt           find 命令 / 前后移动
    replace.rkt        C-x c f / C-x c s 选中文本全局替换
    help.rkt           帮助 buffer / 整 buffer 只读 / C-x h
    buffer-keymap.rkt  键表跟随 resource / active view
    derived-incremental.rkt derived 投影按行增量 / face / 兄弟 view
    docs-local-lines.rkt docs 本地定义保留原始换行 / 缩进
    workspace.rkt      跨 buffer completion / docs
    workspace-async.rkt workspace analysis debounce / 增量 job / 全量 job
    host.rkt
    layers.rkt
    run.sh
```

---

## 两条操作 API

### 1. 裸 API：`editor/ops/raw.rkt`

```racket
(raw-insert! engine view-id text)
(raw-backspace! engine view-id)
(raw-delete! engine view-id)
(raw-move! engine view-id dir)
(raw-undo! engine view-id)
```

特点：

- 不跑 hook；
- 只由 `editor/ops/surface.rkt` 或 editor 内部使用；
- 不是插件互相调用的通用入口。

### 2. 操作面：`editor/ops/surface.rkt`

```racket
(editor-insert! ed state view-id text)
(editor-delete! ed state view-id kind)
(editor-move! ed state view-id dir)
(editor-undo! ed state view-id)
```

内部顺序：

```text
1. 构造 edit-context
2. validate hooks     （可以否决）
3. transform hooks    （可以改 text / delete-plan / caret-delta）
4. raw 操作
5. derive hooks       （纯派生，不能改文本）
6. observe hooks      （可以返回 action）
7. 把 plugin-state 写回 editor-core（app-state 里保留 session）
```

### 为什么裸 API 不直接给插件

如果插件 A 在 after hook 里用裸 API 插文本，插件 B 的 after hook 不会再被触发，
派生状态可能不一致。当前约定：

- 插件要改文档：通过操作面请求，或者由 host 在操作结束后执行 action；
- 裸 API 只用于当前操作自己的内部原语；
- 以后加事务后，嵌套裸操作会合并进同一个 change 批次，扩展点只在事务边界跑一次。

---

## 扩展点

编辑 operation：

```text
'insert
'delete
'changes    一次 surface 操作产生的 change 批次（着色 / workspace / completion 用）
```

布局 operation：

```text
'layout-split
'layout-close
'layout-focus
```

phase：

```text
'validate   否决 / 权限 / 模式限制
'transform  纯变换（自动配对、缩进）
'derive     纯派生（着色、分析缓存）
'observe    发 action / 调度异步 / flash
```

before 阶段按 `validate -> transform`；
after 阶段按 `derive -> observe`。

hook 签名：

```racket
(hook-fn ctx plugin-state) -> (values ctx' plugin-state' actions allow?)
```

- `ctx` 是 `edit-context`；
- `plugin-state` 只属于这个插件；
- `allow? = #f` 只会中止 before 阶段；
- after 阶段不会因为某个 hook 返回 `#f` 而中断。

顺序：

```text
priority 小者先；同 priority 按注册顺序。
```

hook 没有 plugin discovery / 依赖解析；非 hook 面统一走 contribution registry。

---

## 插件 commands

插件可以提供一张 `command-table`：

```racket
(make-plugin
 #:id 'layout
 #:state #t
 #:commands (keys [(key 'w 'ctrl) (key 'right) split-right-command]))
```

命令值是普通过程，只拿到自己的 plugin-state：

```racket
(lambda (ed state ps) -> (values state' ps' actions))
```

插件 `#:commands` 里的每条 key binding 在构建 editor 时变成一条
`command/<scope>` contribution；默认 scope 是 `'global`：

```text
command/<scope> -> ordered (owner, command-binding)
```

host 按当前 focus / key-owner 得到有序 scope，例如：

```text
editor:     (completion?) mode? editor resource-stack global
filetree:   filetree global
resources:  resources global
```

editor 的 `resource-stack` 存在 resource 上；同一个 panel 换 active view 时，
键表跟着对应的 core buffer / resource 走。每个 scope 先查插件 contribution，
再查该 scope 的 host 内置表；unbound 才落到下一个 scope。leaf 保存 ordered
`(owner . command)`，执行后按 owner 写回 `ps'`。

同一 key 有多条命令时，guard 不成立会继续试下一条 / 下一张表。
前缀只有在“至少一个后续命令当前可执行”时才遮蔽后面的表；否则继续回落，
避免所有 guard 都失败的前缀永久挡住 host 的同键命令。
持久模式用 `mode-command`：值里带一张独占 `command-table`，执行后方向键
可以单键连续执行，直到 `mode-exit-command`。模式表仍走同一套 owner /
guard / 异常处理，插件状态按原 owner 写回。
`plugins/layout` 贡献全局 `C-w` / `C-x`（`C-w d` close panel）；docs 队列命令 `C-d ←/→/l/w` 由 docs 插件贡献；filetree / resources 命令放在
自己的局部 scope。completion 打开时通过 `#:key-owner` 把 completion scope 叠在
focus scope 上面。

插件用 `#:view-scopes` 声明 `view-id -> scope`；`app/bootstrap.rkt` 聚合为
`editor-core.view-scopes`，`host/input/scope.rkt` 只读 state，不再硬编码具体
view id。

如果插件命令只想在某个焦点下生效，用 `guarded-command`：

```racket
(make-guarded-command
 #:when (λ (ed state ps) (eq? (editor-focus-view-id state) filetree-vid))
 #:run enter-command)
```

guard 不成立时，host 继续查下一张表，所以 filetree 的 Enter 不会抢 editor 的 Enter。

---

## 插件每帧 sync

插件可以实现：

```racket
#:sync (lambda (ed state ps) -> (values state' ps'))
```

host 在每帧按插件安装顺序执行：

```text
panel 尺寸同步 -> status 内容 -> 插件 sync -> 渲染
```

async 模式下，color 插件在 sync 里只提交「版本 + 焦点」请求；真正的
color-state / face track 计算在 face worker 内。sync 模式保留原来的按行增量写回，
供 headless / 测试使用。

sync 顺序 = 插件安装顺序。`filetree` 放在 `racket-color` 前面，保证 UI 内容先写、
派生 face 后写，避免多等一帧。

---

## 后台 face worker

纯属性（face）不是 State 的一部分，也不需要 job-result 回主线程。

```text
主线程 changes / sync
  -> face-submit!（key = buffer，只保留最新任务）
  -> host/face-jobs.rkt 单 worker
  -> 语法 / 同词 / 括号按固定顺序合成完整 face track
  -> face-target-set-face-lines!：一次 document-set-face! swap
  -> paint channel
  -> TUI read-event 的 on-source 回调在主线程重绘一次
```

约束：

- `face-target` 捕获 document 版本；文本编辑生成新 document，旧目标上的写入不会污染新版本。
- 同一 buffer 只有一个 face writer；有冲突的 layer（syntax / word / bracket）必须在同一次
  合成里完成，不能拆成多个线程各写一半。
- 占位 / 光标相关 layer 用固定顺序 `bracket -> word -> syntax`，与同步路径一致。
- worker 不通过 vid/did 反查 engine；它只持有 target / text / version 等纯值。
- async 模式下 `racket-color` / `c-color` 不在主线程计算 color-state；主线程只保存
  「已提交版本 + 光标签名」，用于避免重复提交。
- 没有 face runtime 时（headless / 测试）`face-submit!` 同步执行，保留可预测的回归路径。

---

## 插件状态

插件状态是纯值，按 plugin id 分命名空间存在 `editor-core.plugin-states`。
插件回调只拿自己的 `ps`，返回自己的 `ps'`：

```racket
hook        (ctx ps)          -> (values ctx' ps' actions allow?)
sync        (ed state ps)     -> (values state' ps')
timer/job   (ed state ps ev)  -> (values state' ps' actions)
command     (ed state ps)     -> (values state' ps' actions)
```

`editor/plugin-runtime.rkt` 根据 contribution owner 写回；`editor/api/*`
不导出 `state-set-plugin-state`，也不导出 resource 变更函数。
跨插件请求走 action（例如 completion 发 `show-docs-action`，docs owner 更新自己）。

插件初始状态来自：

```racket
(make-plugin #:id 'pair #:state #t #:hooks ...)
```

---

## 运行

```sh
racket edit-tui/edit.rkt [文件或文件夹]
```

参数可省略，默认当前目录。参数是文件夹时直接作为文件树 / workspace 的根；
参数是文件时使用该文件所在的文件夹作为根。相对路径会先转换为绝对路径。

键：

```text
C-x h          打开 / 聚焦默认帮助 buffer
直接打字       插入
Enter          换行 + 当前行对齐
Tab            插入两个空格
Backspace      删前
Delete         删后
←→↑↓ Home End  移动
Shift+方向     扩选
PageUp/Down    翻页
C-a           行首
C-e            开关 error panel
C-f            右移
C-k            删到行尾
C-z / C-y      撤销 / 重做
C-w ←→↑↓       拆分当前 editor，新 panel 为空
C-w c          进入 resize 模式
  ←→↑↓         调整焦点 panel：← 变窄 / → 变宽 / ↑ 变高 / ↓ 变矮
  C-b / Esc    退出 resize 模式
C-x ←→↑↓       焦点在 editor panel 间移动
C-x t          手动全量翻译当前 bilingual pair
C-w d          关闭当前 editor panel
               最后一个 editor 只清空 views，保留 panel slot
C-s            保存 / save-as / 确认
C-q q          退出，不保存会话状态（dirty -> 确认 / save-as）
C-q s          保存会话状态并退出（dirty -> 确认 / save-as）
C-o            手动打开补全
Up / Down      移动候选
Tab            下一个候选
Enter          接受候选（菜单关闭时仍是普通换行）
Esc / C-g      关闭补全
M-d            查看光标处标识符文档
C-d w          查询当前光标词的文档
C-d ← / →      在文档队列中前 / 后切换（不改变入队顺序）
C-d l          锁定 / 解锁当前文档（锁定后自动查询不切走当前显示）
C-d f          查询当前最内层括号内第一个词并锁定；光标移出该括号范围自动解锁
M-l            双语：打开 / 聚焦 / 关闭当前 Racket buffer 的 mirror
C-x d          显 / 隐 docs panel
M-0..M-9       切到编辑区 0..9（默认 1；输入栏 / placement 中不生效）
C-b            显 / 隐 sidebar（resize 模式外）
C-x b          切换 sidebar tab（filetree / resources）
C-v n          resources 面板：为当前 buffer 创建 view
C-v d          resources 面板：删除选中的 view
C-f d          resources 面板：关闭当前行所属文件
               文件树：删除文件 / 目录
C-x ] / C-x [  下一个 / 上一个 editor tab（C-x p 也可上一个）
C-x k          关闭当前 buffer（dirty -> 确认）
C-x f          查找当前 buffer
C-x c f        选中文本作为源，完整匹配全局替换
C-x c s        选中文本作为源，子字符串全局替换
C-left         上一个匹配项（filetree 查找也适用）
C-right        下一个匹配项（filetree 查找也适用）
C-x ←          聚焦 sidebar
Enter          文件树：打开文件；编辑器：换行
C-r            文件树刷新（不重跑上次查找）
C-h            文件树：显 / 隐 dotfile
C-f s          文件树：一次性递归查找；展开匹配路径并在树中定位
               C-left / C-right 在匹配项间移动；Esc 只清除查找会话
C-f n          文件树：新建文件
C-f C-f n      文件树：新建目录
C-f r          文件树：重命名
C-f d          文件树：删除文件 / 目录
               resources 面板：关闭当前行所属文件
C-f l          文件树：显式刷新（C-r 兼容保留）
鼠标拖接缝     resize
鼠标点 panel   聚焦 + 光标落点
鼠标滚轮       滚指针下 panel
```

自动配对：

```text
输入 ( [ { "  -> 自动补闭符号，光标停在中间
空配对中间 Backspace / Delete -> 一次删一对
```

---

## 测试

```sh
bash edit-tui/test/run.sh
```

单独跑：

```sh
racket edit-tui/test/engine-kinds.rkt
racket edit-tui/test/derived-incremental.rkt
racket edit-tui/test/replace-lines.rkt
racket edit-tui/test/bilingual.rkt
racket edit-tui/test/bilingual-async.rkt
racket edit-tui/test/bilingual-translate.rkt
racket edit-tui/test/bilingual-lexicon.rkt
racket edit-tui/test/bilingual-lexicon-async.rkt
racket edit-tui/test/error-buffer.rkt
racket edit-tui/test/hooks.rkt
racket edit-tui/test/ops.rkt
racket edit-tui/test/plugins.rkt
racket edit-tui/test/layout.rkt
racket edit-tui/test/mouse.rkt
racket edit-tui/test/commands.rkt
racket edit-tui/test/filetree.rkt
racket edit-tui/test/filetree-expand.rkt
racket edit-tui/test/placement.rkt
racket edit-tui/test/resources-panel.rkt
racket edit-tui/test/save-quit.rkt
racket edit-tui/test/tabs.rkt
racket edit-tui/test/color-incremental.rkt
racket edit-tui/test/job-async.rkt
racket edit-tui/test/color-word.rkt
racket edit-tui/test/timer.rkt
racket edit-tui/test/completion-docs.rkt
racket edit-tui/test/workspace.rkt
racket edit-tui/test/c-language.rkt
racket edit-tui/test/docs-local-lines.rkt
racket edit-tui/test/workspace-async.rkt
racket edit-tui/test/sidebar.rkt
racket edit-tui/test/host.rkt
racket edit-tui/test/host-event.rkt
racket edit-tui/test/ownership.rkt
racket edit-tui/test/state-split.rkt
racket edit-tui/test/resource-path.rkt
racket edit-tui/test/ui-incremental.rkt
racket edit-tui/test/panel-resize.rkt
racket edit-tui/test/filetree-io.rkt
racket edit-tui/test/buffer-keymap.rkt
racket edit-tui/test/areas.rkt
racket edit-tui/test/find.rkt
racket edit-tui/test/layers.rkt
```

---

## 设计规则

1. `core/` 不放 hook、不放插件、不放 IO。
1b. `editor/layout.rkt` 只做通用布局操作；具体 editor/status/sidebar/docs 装配在 `app/layout.rkt`。
1c. 插件 API 不导出 host 编排函数；host-api 才导出 plugin runner / open / prompt。
2. 只有 `editor/ops/raw.rkt` 能写 engine。
3. 所有用户可见编辑走 `editor/ops/surface.rkt`。
4. 插件只 require `editor/api/*` 中自己需要的能力模块 + feature 的 `api.rkt` + `core/command` 的纯键表构造器 + `core/face/api.rkt` + `lang/racket/api.rkt`。不 require editor 内部 / host / repo core 实现。
5. 插件状态是纯值，按 plugin id 命名空间存在 editor-core；只有 plugin runtime 按 owner 写回。
5b. engine 的 document 分 `'user` / `'ui` / `'derived`；用户文档流程只看 user doc，derived 由 owner 插件投影 / 协调。
     user doc 有 history/resource；ui 是 host 投影；derived 是 plugin-owned、无 resource / 无 history 的派生文本。
5c. 插件回调异常不允许打断事件循环：runtime 捕获、flash，并保留该插件旧状态。
5d. 插件命令在 command-table 里是显式 `plugin-command`；host 遗留 raw procedure 只属于 input / placement。
5e. view-id -> command scope 由插件 `#:view-scopes` 声明，随 editor-core 保存。
5f. app-state = editor-core + editor-session；editor 操作只改 core，host 会话只改 session。
5g. prefix 查找要 guard-aware：没有可执行后继时不遮蔽后面的表。
5h. Session 分正交轴：modal = input/placement；pointer = drag/select-drag；
    轴内互斥，轴间独立（find / pending / jobs 可同时存在）。
    input-state 是持久 seed：modal 退出后保留，下一次 open 复用。
5i. Engine 按能力分模块：store 只做内部存储原语；read / user-write / ui-write /
    derived-write / viewport-write / lifecycle 各自定义对外能力；
    raw 只用 user-write，surface 只用 read，投影内核只由 ui-write / derived-write 使用，
    layout / host open / close 只用 read + lifecycle。
5i-b. editor 实例只保存不可变 wiring（engine / registry / contributions / plugins）；
    host-owned timer-service / command-table-cache / workspace / sources 放在 editor-services。
5i-c. 布局模型术语固定：edit-tui 侧布局资源叫 pane（core/pane、layout-pane-*、
    editor-focus-pane-id、state-next-pane-id）；rebuild/core 的 panel 叫 core render panel，
    只在 projection / render 层以 r: 前缀显式出现。
5j. Engine 分开存储 user-docs / ui-docs / derived-docs 与对应 views；
    view 成员关系唯一真相在 engine；resource 不保存 views，只保留打开文件元数据。
    derived 带 owner / source-doc-id / edit-policy；split view 跟随 source view 的 kind；
    不为插件增加运行时权限守卫。
5k. source-store 是 host 维护的打开 buffer override 索引：同一 path 上 buffer > disk；
    未打开/关闭文件按需读磁盘，不缓存 disk snapshot；不进 State，也不暴露给插件。
5l. workspace 是 host 维护的语言分析纯值缓存：不进 State、不属于 engine；
    它消费 source-store 的权威 snapshot，插件只读 `editor-workspace`。
    同步模式下用户文本变更走 changes hook + workspace-apply-changes；
    async 模式下 changes hook 只更新 per-doc request + debounce timer，
    timer 用“上次已分析文本 -> 当前文本”的粗粒度 diff 提交
    workspace-analysis-edit job；连续编辑合并为最新版本。
    新打开文件 / save-as / 没有 changes 的整篇写回仍走 workspace-analysis job。
    结果按 job-id + (doc-id, version) 校验；旧结果不能清掉新 request。
5m. pane 删除时，焦点 fallback 必须从删除前的 layout 计算；删除后 id 已不在树里，
    sibling 查找会失败并错误落到第一个 panel。
5n. bilingual 的源 -> mirror 投影异步且增量：changes hook 只 schedule timer；
    首次安装 / 形状失效走 full `bilingual-translate`；正常编辑走
    `bilingual-translate-edit`，只翻译 line-diff 变化块。job-result 按 source version /
    translator-version / job-id 校验后安装 mirror；旧结果丢弃。mirror -> source 反译仍同步。
5o. bilingual 的关联状态由 pair 状态 + mirror face 表达；焦点始终只有一个，
    由 core 的 `focused-border` 画在焦点 pane 上，不再给 source / mirror pane
    设置常驻的 pair 边框色，避免非焦点 panel 看起来也像被 focus。
    mirror face 取源 buffer 逐字符 face：未翻译区间逐字符复制，翻译后的 token 继承
    源 token 的 face；位置基于 mirror 行自身字符索引，不复制 source 列。只有源行完全
    没有着色时才回退到 translator 的 `bilingual-*` face。
5p. derived 投影基线按 doc-id 存，不按 view-id 存：文本 / face 属性是 buffer 级的，
    split 出来的兄弟 view 必须共享同一基线。正常投影写走
    `engine-set-derived-projection!`：文本按行 diff、face 只重写变化行；首次安装 /
    cache 缺失 / 用户编辑 mirror 使基线失效时 full fallback。
    旧的 `engine-set-derived-content!` 只作为兼容整篇入口。
5q. bilingual 的完整翻译数据由外部 `racket-translate-lang-build` 生成；
    `plugins/bilingual/scripts/import-tables.rkt` 把 396 个 `.rktd` 合并成
    `plugins/bilingual/data/racket-zh.rktd`（CN symbol / CN keyword -> EN）。
    插件只依赖内置数据文件，不依赖外部 build 项目；运行时反转 EN -> CN 做正向翻译，
    CN -> EN 直接做反译。数据缺失 / 损坏时退回内置小规则表。
5r. core error buffer：`editor/error.rkt` 在 editor-session 保存纯 `editor-error` 列表
    （时间 / severity / source / owner / context / message，最多 500 条）；
    plugin runtime、hook、command、job-error、open/save IO 失败统一记录，同时保留 flash。
    `*errors*` 是 host-owned `'ui` projection view，默认隐藏；`C-e` 开关 panel，
    `M-E` 清空。UI view / pane 由 `app/frame.rkt` 从 State 同步，不新增 engine doc kind。
5s. bilingual 动态词翻译基础：`lexicon.rkt` 保存运行时 EN->CN / CN->EN 补充词、
    冲突检查和 generation；`words.rkt` 从 completion 的完整 pool 收集候选词；
    plugin 通过 `bilingual-word-translate` job 与外部 provider 交互，默认 provider 返回空。
    provider 结果按 job-id + generation 校验后合并；动态词典不写回 vendored 数据文件。
    translator 用 `translator-with-overrides` 叠加动态 map；更新后只重译包含新增词的
    source 行（`bilingual-retranslate-lines` job），async / sync 都走行 patch。
    pair 增加 `force-full?`：词典更新时若已有 job / timer 在途，只 mark force-full，
    等旧 job 完成后再 full，避免“行已被旧表标记翻译完成”而漏更新。
    `C-x t` 可手动强制当前 pair 全量翻译，清掉旧 pending job / timer 后重新提交 full。
5t. `C-w d` / `editor-close!` 只关闭 layout pane，不删 engine view / doc / resource。
    bilingual mirror panel 被关掉后，pair 与 derived mirror 仍保留；回到 source 按
    `M-l` 时会优先在新 split / tab 中重新挂回已有 mirror view。
    在 mirror 上按 `M-l` 关闭 pair 后，焦点会回到 source；再次 `M-l` 会重新创建
    derived mirror / pair。只有关闭 source resource 或镜像上的 `M-l` 才真正删除
    mirror / pair。
5u. 多编辑区：`layout` 是当前合成 frame（chrome + current editor area）；
    `areas` 只保存非当前编辑区的 editor-only layout；chrome / resources / workspace / plugin-state 全局。
    编辑区切换只换 frame 里的 editor 子树；跨 area view 查询只走 `editor/area.rkt` 的
    `editor-view-location`，不能拿当前 layout 的 `layout-pane-for-view` 猜别处。
    和编辑区绑定的 overlay 必须声明 `anchor-view-id`；非当前 area 的 overlay 不渲染。
6. hook 不放进 state，hook 属于 editor 实例的不可变 registry。
7. layout / render 保持纯；它们以后接 provider，而不是任意 hook。
8. 异步 / 多进程只通过 job request/result + 版本校验，不跨进程传 lambda。
8b. 纯属性写不进入 State：face worker 直接写捕获的 document 版本，完成后通过 TUI
    `on-source` paint signal 唤醒主线程重绘；同 buffer 单 writer，冲突 layer 同一合成函数。

---

## 与旧实现的差异

已经恢复的旧行为：

- filetree 行文本：根显示绝对路径，子项只显示名字；**2 空格缩进**区分层次；
- status bar / resources 的路径：workspace root 内显示相对路径，root 外显示绝对路径；
- 打开文件去重 / 已打开 panel 聚焦 / detached 进 placement；
- placement：方向键换目标、Enter 放入、Esc 取消、鼠标点 editor 放入；
- pair / indent 按 buffer mode 生效（.rkt / #lang racket）；
- resources 面板（buffer / view 行、dirty、Enter 聚焦、C-v n / C-v d 创建 / 删除 view、C-f d 关闭文件；workspace root 内显示相对路径）；
- C-s / C-q q / C-q s 的 save-path / save-confirm / quit-confirm 输入栏；
- 鼠标文本拖选（press 落 caret，move 扩展，release 结束）；
- UI view 增量：selection 只改 face 行；文本变化做最小区间替换；
- sidebar fixed 边界可拖；C-b hide/show 恢复尺寸并 clamp 到 min（sidebar min-w 8）；
- filetree C-f n / C-f C-f n / C-f d / C-f r：输入名字 / 确认删除 / 重命名，host 执行文件 IO；
- filetree C-f s：一次性递归查找；不覆盖文件树，而是展开匹配路径的祖先目录并把光标移到对应行；
- filetree C-left / C-right：在本次查找的匹配项间移动并展开定位；之后的展开 / 折叠 / 刷新不会被查找重跑覆盖；
- filetree C-f l 显式刷新；C-r 兼容保留；
- resource 持有自己的 command-stack：同一 panel 切 active view 会切换键表；
- find：C-x f 输入 query，C-left / C-right 前后移动并选中当前匹配；
- replace：`C-x c f` 完整匹配 / `C-x c s` 子字符串匹配；用主选区文本作为源，输入目标后替换当前 buffer 内所有匹配；空目标 = 删除匹配；完整匹配下 `define` 不会命中 `define-value`；
- editor tab 切换 / close buffer；
- color 增量：`'changes` + `color-edit*` 只重扫脏行；所有用户文本操作（含 undo / redo）都产生 changes，只有首次打开 / 外部整篇写回走 sync 全量；
- color 按 resource mode 判断 Racket；word-color 光标 token 抑制；
- filetree 异步目录扫描：sync 提交 job，worker 返回后按 projection tag 校验；
- C-b 显 / 隐 sidebar；resize 模式内 C-b 退出模式；
- filetree 支持自定义 `hidden-entry?` 过滤规则；
- timer runtime + 插件 `#:handle-timer`；
- 插入点表 + hook owner / phase 校验；
- 非 hook 扩展面统一 contribution registry；
- job-result 按 kind 派发；同名 job-service 构建时报错；
- 通用 layout ops 与 host 布局装配分离；
- plugin-api / host-api 分层（runner / open / prompt 只在 host-api）。
- bilingual：源 user doc ↔ derived mirror，行级双向映射；默认 side-by-side split，split 失败退回 tab；源 -> mirror 走 timer debounce + job 异步投影，反译回源同步；单翻译表；两个 view 的 viewport 行同步、列按光标行长度比例（不按顶部行）；焦点由 core 的 focused-border 表达，mirror face 逐词同步源属性；镜像无 resource / history，源为权威；
- completion：debounce / 本地候选 / overlay / 接受 / docs 联动；
- docs：本地预览 + 异步库文档 + C-x d / M-d；FIFO 队列 / C-d ←→ / C-d l / C-d w；
- 关闭 panel 只摘 panel，view / resource 保留；
- 不再使用 `▸/▾` 或目录 `/` 后缀来区分类型；
- face：`filetree-root` / `filetree-dir` / `filetree-open` / `filetree-file`；
- root 也可以 Enter 展开 / 折叠；
- 打开过的文件用 `filetree-open` face；
- C-h 显示 / 隐藏 dotfile；
- C-r 重扫；
- Racket Enter 只复制当前行前导空白，不做语法级额外缩进；非 Racket 文本只插普通换行。

还没有恢复的旧行为：


---

## 语言 / 渲染 / 主题层

`compat/` 已删除，支撑模块按职责进入新树：

- `lang/racket/`：Racket 词法 / 着色 / 补全 / 文档 / 缩进；
- `lang/source/`：解析来源快照；
- `core/face/`：face / style 纯值；
- `host/render/core.rkt`：`core piece -> tui bytes`；
- `host/render/theme.rkt`：`style -> tui` 样式安装；
- `config/theme/default.rkt`：默认主题数据（纯）。

宿主入口 `edit.rkt` 只 require `host/render/theme.rkt` 与 `config/theme/default.rkt`，
并显式调用 `install-theme!`。

---

## 下一步

1. filetree 拖拽 / 文件系统自动刷新。
2. C-x o completion / docs 焦点切换。
3. bilingual 结构化数据源 / 多 mirror / 多翻译表。
4. 会话缓存增强（插件状态 / history / 自动保存）：完整设计见 `persist/DESIGN.md`。
5. C 增强：`#include` / 头文件符号、clangd / compile_commands / 更完整的 man 兜底。
