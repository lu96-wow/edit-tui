# edit-tui 重构方案

目标：在 `edit-tui/` 下用**纯函数式核心 + 极薄副作用壳**重新实现 edit-tui。

约束：

1. 语义核心中的每个部分都是可组合的纯函数：
   - 查询：`world -> value`
   - 变换：`world -> (values world' effects)` / 切片变换
   - 插件回调：`(world, plugin-state, input) -> (values world', plugin-state', effects)`
2. 运行中的全部语义状态都是可序列化的 S-expression（下文称 `world`），不含
   procedure / box / 线程 / channel / 文件句柄 / 可变对象 / 隐藏缓存。
3. 所有 IO、线程、终端、时钟、文件系统、异步 worker 只在最外层 shell 中发生；
   shell 只解释纯数据 `effect`，再把结果作为纯数据 `event` 送回 `step`。
4. 保留现有 edit-tui 的行为作为验收标准；旧 `edit-tui/` 在达到 parity 前不动。

---

## 1. 当前实现为什么不满足要求

| 位置 | 现状 | 对纯函数/S-exp 的阻碍 |
|---|---|---|
| `editor/context.rkt` + `editor/engine/*` | `ed` 是一个不可序列化的运行时句柄；engine 内部是可变哈希 + 可变 buffer/view 对象图 | 状态不在 `state` 里，无法从 `ed + state` 得到可比较/可保存的 S-exp |
| `editor/state.rkt` | `state` 只有一部分数据；face / 历史 / 文本 document / engine cache 在对象图里 | `state` 不是完整真相；同一世界有两套所有权 |
| `editor/engine/store.rkt` | `engine` 持有 projection / face-track / derived-projection / text / lines cache | 隐藏缓存影响行为，无法重放，snapshot 无法覆盖 |
| `face-target` / `host/face-jobs.rkt` | 后台线程直接写 core document 的 box，再发 paint signal | 状态在 step 之外被修改；非纯、不可重放 |
| `plugins/*/sync`、`changes` hook | filetree 在 sync 里直接读目录；docs 里读环境/man；color 用全局 ephemeron cache | 回调不是纯函数；相同输入可能产生不同结果 |
| `host/open.rkt`、`prompt.rkt`、`filetree-io.rkt` | 读/写文件直接嵌在返回 `state` 的函数中 | 一次 step 混入 IO，无法用纯输入输出测试/回放 |
| `actions.rkt` | host 硬编码 docs / bilingual owner API 与 IO 流程 | 插件动作无法统一作为数据路由；流程 continuation 藏在调用栈里 |
| color async/sync | 两条代码路径各自实现一次增量语义 | 同一逻辑两套实现，易漂移 |
| `derived` / UI projection cache | 基线 cache 在 engine 中，与 doc 正文分离 | derived 差量逻辑与真实数据状态分离 |
| `resource` 与 `view` | 曾出现两份 view 成员关系（现已部分统一） | 新设计直接以 store 为唯一事实 |
| render loop | cache-box + mutable core view | 渲染缓存可保留为 shell 值，但语义输入必须只有纯 `world` |

结论：需要把 **“语义状态 + 纯变换”** 与 **“设备/IO/线程运行时”** 彻底拆开；前者全部进
S-exp `world`，后者做成 `effect` 解释器。

---

## 2. 全局模型：program / world / event / effect

```text
                 ┌──────────────────────────────────────────────┐
   raw TUI / IO  │ shell (impure)                               │
   / timer / job │  读事件、解释 effect、线程/channel、文件系统    │
   / worker      │  终端读写、持久化文件                         │
                 └───────────────┬──────────────▲───────────────┘
                                 │ event        │ effect
                                 ▼              │
                 ┌──────────────────────────────┴───────────────┐
                 │ pure core                                     │
                 │   program : 不可变装配（插件、hook、键表、服务） │
                 │   world   : 可序列化纯数据（全部语义状态）       │
                 │   step    : (program, world, event)            │
                 │             -> (values world' effects)         │
                 │   project : world -> render-scene              │
                 └──────────────────────────────────────────────┘
```

三个不可混淆的概念：

- **program**：一次装配后不变的代码与描述（插件 spec、hook 顺序、命令表、服务实现、
  action handler 表、布局配置、主题）。其中可数据化的部分（id、键绑定、优先级、
  scope、服务名、配置）都是 S-exp；handler 是函数值，属于代码而不是运行时状态。
- **world**：运行中全部语义数据的纯值，可完整表示为 S-exp，可比较、可快照、可重放。
- **effect**：world 要求 shell 做的副作用请求，纯 S-exp 数据：
  ```racket
  (effect (fs/read  req-id path))
  (effect (fs/write req-id path text))
  (effect (fs/list-dir req-id path))
  (effect (job/submit job-id kind payload tag))
  (effect (timer/schedule timer-id delay-ms))
  (effect (timer/cancel timer-id))
  (effect (face/compute req-id doc-id version payload))
  (effect (persist/write data))
  (effect (tui/write-bytes bytes))
  ```

shell 把副作用结果转成 `event` 再喂回 `step`。所有需要 IO 的动作都有显式的
request-id / job-id / timer-id，续体信息保存在 world 中（如 `pending-ops`），
state 中不存 closure。

### 2.1 统一的纯函数返回约定

所有会改变世界的纯函数统一返回：

```racket
(values world' effects)
```

查询是 `world -> value`；只改一个切片的函数是 `slice -> slice` 或
`slice -> (values slice' effects)`。组合用极小的工具完成，不引入复杂 monad：

```racket
(define (pure w) (values w '()))

(define (bind-step result f)
  (define-values (w fx1) result)
  (define-values (w* fx2) (f w))
  (values w* (append fx1 fx2)))

(define (sequence-steps . steps)
  (lambda (w)
    (for/fold ([w w] [fx '()]) ([f (in-list steps)])
      (define-values (w* fx*) (f w))
      (values w* (append fx fx*)))))

(define (with-effect w e) (values w (list e)))
```

所有子系统、feature、插件 handler 都遵守同一形状，可以任意串联、并行组合
（并行组合只是各自更新自己的切片并把 effects 拼接）。

### 2.2 `step`

```racket
(define (step program world event)
  ;; 1. normalize event（tui key/mouse/paste/resize -> 规范 event）
  ;; 2. 生成 effect 结果续接（io-result/job-result/face-result/timer）
  ;; 3. session/modal/input/placement/pointer 状态机
  ;; 4. 输入事件 -> 命令查找/执行（纯 lookup，guard 纯函数）
  ;; 5. action 队列 -> action handlers（host 内置 + 插件注册）
  ;; 6. 插件 job/timer/face 结果分发
  ;; 7. 统一记录 error / flash（如果需要）
  ;; -> (values world' effects)
  )
```

`step` 内部是这些纯 reducer 的组合；不存在 `ed` 参数，也没有 engine 句柄。

---

## 3. S-expression world 设计

统一规则：

- 公开的持久化/事件/效果/动作/插件状态都使用**带 tag 的 S-expression 列表**表示；
  代码内部可用不可变 transparent struct / 不可变 vector 做性能实现，但必须满足：
  - 所有语义值都有 lossless `->sexpr` / `sexpr->`；
  - `world` 内禁止 procedure / box / mutable struct / port / thread / channel；
  - 测试断言 `(equal? (sexpr->world (world->sexpr w)) w)`。
- 文本按行存储（沿用 `core/text/base/track.rkt` 的纯持久化行序列），
  face 轨与文本行对齐；序列化时文本转为 `(listof string)`，face 转为行向量/稀疏 run 表。
- version 是纯值，例如 `(rev doc-id n)`（或内容 hash）；不再用 mutable document 身份 +
  gensym 作为版本。face / derived / workspace 的 CAS 都用纯 version 比较。
- 不存闭包。键绑定/hook/job/timer/action 在状态中只存 symbol/id + 纯数据。

### 3.1 world 顶层

```racket
(world
  (schema 1)
  (store         ; 文档 + view + 历史 + ID 分配器
    (next-doc 10)
    (next-view 10)
    (next-version 42)
    (docs (...))
    (views (...)))
  (resources (...))       ; 已打开文件元数据（不含 view 列表）
  (frame                 ; layout + 多编辑区 + 屏幕配置
    (layout ...)
    (areas ...)
    (current-area 1)
    (area-slot ...)
    (layout-config ...)
    (view-scopes ...)
    (screen (0 0 80 24))
    (next-pane 100))
  (session               ; 宿主会话轴
    (pending ())
    (pending-scope #f)
    (modal #f)           ; #f | (input ...) | (placement vid) | (command-mode mode)
    (input-seed ...)     ; 输入栏持久 seed
    (pointer #f)         ; #f | (drag ...) | (select-drag ...)
    (find #f)
    (jobs (...))         ; 纯 job 账本
    (errors (...))
    (pending-ops (...))  ; IO/异步流程的纯描述符（替代 continuation）
    (next-req-id 1)
    (next-timer-id 1)
    (flash "")
    (quit? #f)
    (save-session? #t)
    (async? #f))
  (plugins               ; plugin-id -> 插件自有纯状态
    ((pair ...) (docs ...) (bilingual ...) ...))
  (analysis              ; 可重建的纯派生切片（可省略/可从 world 重算）
    (sources ...)
    (workspace ...))
  (render-cache #f))     ; 纯值或 shell 缓存；不参与语义正确性
```

### 3.2 store：document / view / history

```racket
;; document：文本 + face 都是不可变值；role 明确区分生命周期
(doc
  (id 1)
  (role user)            ; user | derived | projection | system
  (name "a.rkt")
  (text (...))           ; 行序列（内部用持久化 track）
  (faces (...))          ; 与行对齐的 face 轨（稀疏/向量）
  (version (rev 1 7))
  (history (...))        ; 纯版本栈；projection/derived 默认关闭历史
  (readonly? #f)
  (meta ...))            ; derived: (owner bilingual) (source 1) (policy intent)
                         ; system: 只读静态文档（help 等）
                         ; projection: host UI 文档（status/filetree/...）

(view
  (id 1)
  (doc 1)
  (selections ...)
  (viewport (top 0) (left 0) (w 80) (h 23) (mode clip) (line-numbers? #f)))
```

角色语义固定：

| role | 可编辑文本 | 历史 | resource | 用途 |
|---|---|---|---|---|
| `user` | 是（受 readonly 标志约束） | 有 | 有 | 打开的文件 / 用户文档 |
| `derived` | 按 `policy`（`intent` / `read-only`） | 无 | 无 | 插件拥有的派生文本（如 bilingual mirror） |
| `projection` | 只由 host/插件投影写入口写 | 无 | 无 | status / filetree / input / completion / docs / errors |
| `system` | 否 | 无 | 无 | help 等静态只读可展示文本 |

这解决当前 `'ui` 同时表示“宿主投影”和“help 可展示文档”的词汇冲突。
pane 可以挂哪些 role 由显式配置表决定，不再和 doc role 混叫。

`store` 的 view 成员关系唯一事实：`doc -> views` 直接由 store 查；resources 不存 views。

### 3.3 其余切片

- `resources`：`(resource (id rid) (doc did) (path p) (name n) (mode mode)
  (command-stack ...) (saved-version v))`。
- `frame`：布局树 / pane / areas / focus / screen / view-scopes / next-pane；
  与当前 `edit-tui/core/layout` 的纯值一致，补上 `->sexpr`/`sexpr->`。
- `session`：modal 轴与 pointer 轴保持正交；jobs/errors/pending-ops 全是纯列表/哈希。
- `plugins`：每个插件状态必须可 S-expr；禁止模块级可变缓存；
  插件需要的缓存要么放入自己的 ps，要么作为 `analysis` 的可重建派生值，要么由 shell
  在 effect/worker 内部维护（不回流语义）。
- `analysis`：`sources` / `workspace` 是对 `store + resources` 的纯派生/纯异步结果安装；
  不进隐藏 `editor-services`。它们可以被丢弃重算，不参与会话持久化。

### 3.4 event / action / effect 都是 S-exp

```racket
(event (key ...)) | (mouse ...) | (paste bytes) | (resize r c)
      | (timer id) | (job-result id kind result tag)
      | (io-result req-id ok data) | (face-result req-id doc-id version faces) ...

(action (open-file path))
        (close-buffer rid) (create-view rid) (delete-view vid)
        (flash text) (quit)
        (docs/show name)            ; 插件可注册 action kind
        (bilingual/open did tid) ...)

(effect ...)  ; 见第 2 节
```

action 改为**可注册的 action handler**：插件 spec 可声明自己拥有的 action kind 的纯
handler，host 只注册内置 action。这样 completion -> docs、host -> bilingual 都不需要
在 `app/actions.rkt` 硬编码 owner 调用；需要 IO 的 action 只产生 effect 和 pending-op。

---

## 4. 模块树与依赖方向

```text
edit-tui/
  core/                 ; 从 edit-tui/core 迁移/整理的纯值：layout / pane / projection /
                        ; focus / command key+table / job model / face+style / overlay
                        ; 仍有 S-expr codec；无 state / engine / IO
  model/                ; 纯数据 + 纯查询/切片变换
    value.rkt           ; 复用/包装 core/api/value.rkt + key/command/face 值
    doc.rkt             ; 不可变 document：text/faces/history/version/role
    view.rkt            ; 不可变 view：selections/viewport
    store.rkt           ; docs/views/id 分配 + 纯 CRUD + 文档/view 查询
    frame.rkt           ; layout/areas/focus/screen 纯数据
    resource.rkt        ; resource 元数据
    session.rkt         ; modal/input/placement/pointer/find/jobs/errors/pending-ops
    world.rkt           ; world 组合 + sexpr <-> world + 切片 helper
    project.rkt         ; 纯派生：status lines、errors lines、资源行、source/workspace
  ops/                  ; 纯状态迁移
    edit.rkt            ; raw 编辑算子：document/view/store -> store' + changes
    surface.rkt         ; validate -> transform -> raw -> derive -> observe (纯 pipeline)
    hook.rkt            ; 纯 hook 描述与有序 pipeline + plugin owner 写回
    projection.rkt      ; UI projection / derived projection / face track 更新（纯）
    layout.rkt          ; split/close/focus/resize/toggle/attach/detach（纯）
    frame.rkt           ; 多编辑区切换、area-slot
    resource.rkt        ; resource 纯操作
    action.rkt          ; action 分发 + 内置 action 的纯流程（IO 产出 effect）
    workflow.rkt        ; open/save/quit/close/prompt/filetree 流程的纯状态机
    input.rkt           ; key -> scope/command lookup + pending/mode/guard（纯）
    session.rkt         ; input/placement/find/mouse/pointer 纯迁移
    plugin-runner.rkt   ; sync/overlay/command/timer/job/hook 纯执行器
  api/                  ; 插件与 feature 的能力边界（纯函数；按需 require）
    value.rkt
    query.rkt
    edit.rkt
    doc.rkt             ; 文档/view 生命周期、projection、derived、face 安装
    layout.rkt
    session.rkt
    runtime.rkt         ; job/timer/overlay/effect/action 构造与提交
    plugin.rkt          ; make-plugin / make-hook / command DSL / result 组合
  features/             ; input / placement / mouse / sidebar / find / replace / open-buffers
  lang/                 ; 纯语言能力（词法/着色/补全/文档/分析/来源快照）
  plugins/              ; 各插件 = 纯 spec + 纯 handler + 纯状态
  render/               ; world -> scene / screen / patch（纯）
  host/                 ; shell：TUI adapter、render 输出、effect interpreter、worker/线程、
                        ; fs/clock/channel、persist 文件读写
  app/                  ; bootstrap（纯初始 world + program）、main loop
  config/               ; 纯配置数据：theme/ core/ doc/ filetree/ completion/ resources/ bilingual/ + layout/keymap
  test/                 ; 纯 step 测试、S-expr golden/roundtrip、effect script 测试
```

依赖方向：

```text
core (纯值/文本算子) / edit-tui/core
        ↑
model（纯数据 + 查询）
        ↑
ops（纯迁移 + hook pipeline）
        ↑
api/*（插件能力函数，纯）
        ↑
features / plugins（领域纯逻辑）
        ↑
app/bootstrap（装配 program + initial world）
render（只依赖 model/core 纯值）
host（唯一 impure：只调 step / project / effect interpreter / persist 文件 IO）
```

规则：

- `model` / `ops` / `features` / `plugins` / `api` 不 require `host`、不 require `tui`、
  不读写文件、不启动线程、不取当前时间。
- `api/*` 不暴露 `engine` / `world` 内部可变对象；只暴露纯查询与返回
  `(values world' effects)` 的变换，或接收 world 的纯 helper。
- `render` 纯；只接收 world / scene 值。
- `host` 是唯一 impure 层：它不是 editor 逻辑，只做 effect 执行和 event 适配。

### 4.1 与旧模块的映射

| 旧 edit-tui 模块 | 新位置 |
|---|---|
| `editor/state.rkt`, `context.rkt`, `engine/store.rkt` | `model/world.rkt`, `model/store.rkt`, `model/frame.rkt`, `model/session.rkt` |
| `editor/engine/read.rkt` | `model/store.rkt` 查询 + `api/query.rkt` |
| `editor/engine/apply.rkt`, `user-write.rkt`, `ops/raw.rkt` | `ops/edit.rkt`（纯）；`api/edit.rkt` 包装 surface |
| `editor/ops/surface.rkt`, `hooks.rkt`, `points.rkt` | `ops/surface.rkt`, `ops/hook.rkt`, `ops/plugin-runner.rkt` |
| `editor/engine/ui-write.rkt`, `projection-write.rkt` | `ops/projection.rkt`（纯 world 更新；渲染差量由 render/cache 负责） |
| `editor/engine/derived-write.rkt`, `editor/derived.rkt` | `ops/projection.rkt` 的 derived 写；基线直接用 store 当前 doc，无需独立 cache |
| `editor/engine/viewport-write.rkt` | `ops/edit.rkt` / `api/edit.rkt` 的 view 操作 |
| `editor/layout.rkt`, `area.rkt`, `resource.rkt` | `ops/layout.rkt`, `ops/frame.rkt`, `model/resource.rkt` |
| `editor/plugin.rkt`, `plugin-runtime.rkt`, `contributions.rkt` | `api/plugin.rkt`, `ops/plugin-runner.rkt`, program 的纯描述 |
| `editor/job.rkt`, `timer.rkt`, `error.rkt`, `overlay.rkt` | `model/session.rkt` + `ops/workflow.rkt` + `api/runtime.rkt` |
| `features/*` | `features/*`（纯 world 变换，无 `ed`） |
| `app/frame.rkt`, `host/render/*` | `render/*`（纯 scene/screen/patch）+ `host/tui.rkt`（字节输出） |
| `app/event.rkt`, `host/event.rkt` | `app/main.rkt` / `host/event.rkt`（TUI 事件适配）+ `ops/input.rkt`（纯 dispatch） |
| `app/actions.rkt` | `ops/action.rkt` + 插件 action handler |
| `host/open.rkt`, `close.rkt`, `prompt.rkt`, `views.rkt`, `docs.rkt`, `bilingual.rkt` | 纯流程进 `ops/workflow.rkt` + 插件 action handler；IO 进 `host/fs.rkt` effect 适配 |
| `host/filetree-io.rkt` | 纯流程进 `ops/workflow.rkt`；目录读写/扫描进 `host/fs.rkt` + job service 适配 |
| `host/source.rkt`, `workspace.rkt` | `model/project.rkt` 纯 source 投影 + `ops/analysis.rkt` 纯结果安装 + shell worker |
| `host/persist.rkt`, `persist/minimal.rkt` | `model/world.rkt` 的纯 snapshot/restore + `host/persist.rkt` 文件读写 |
| `host/jobs.rkt`, `timers.rkt`, `face-jobs.rkt` | `host/runtime.rkt`：effect 解释器（队列/线程/worker） |
| `edit-tui/core/*` 纯布局/命令/face/job | 迁入 `edit-tui/core/*`，补 S-expr codec；纯几何/值可复用 `core` |

---

## 5. 关键纯函数设计

### 5.1 不可变 document / view / store

- `doc` 包一层持久化文本 track + face track + version + history + role metadata。
  文本编辑沿用 `core/text/command.rkt` 的纯算子（`command-type`、
  `command-backspace`、`command-delete`、`command-paste`），face 轨与文本使用同一
  持久化行序列/向量，编辑时同步搬运，返回**新的 doc 值**而不是改 box。
- 编辑函数：
  ```racket
  (doc-apply-edits doc op selections) -> (values doc' selections' changes)
  (store-edit store vid op)            -> (values store' changes)
  ```
  一次 surface 操作 = 一个 undo step；自动配对多次 raw 编辑在纯 plan 中合成一个
  change 批次，然后只 record 一步历史。
- version：每次产生新 doc 时由 `(next-version)` 生成 `(rev doc-id n)`；undo/redo
  恢复的是旧 doc 值（其 version 也是旧的/新生成的均可，但必须与内容对应）。
- view 操作：选区/视口/导航都是纯函数 `view -> view'`；兄弟 view 的选区按 changes
  rebase，同样是纯 store 遍历。
- 不再需要 `face-target` / engine caches：face 一直伴随 doc 值；文本/line join
  缓存如果保留，放 `analysis` 或 shell 的内存 memo，不参与语义。

### 5.2 face 计算：纯函数 + 可选的 shell 并行

现在是：插件 sync 里直接改 core document 的 face box，或提交 thunk 在 worker 里改。
新设计：

```racket
;; 纯函数：输入全部显式，输出 face 轨
(face-provider : payload -> face-track)

;; 同步/headless：step 内直接调用 provider，再应用
;; 异步：step 产出 effect，shell worker 调同一个 provider，返回 face-result event
(effect (face/compute req-id did version payload))
(event  (face-result req-id did version face-track))
```

- `step` 收到 `face-result` 时按 `doc.version` CAS；匹配则把 `face-track` 写入该 doc
  的新值并产生重绘 effect；不匹配则丢弃。
- 同一文档的多个 layer（syntax / word / bracket）由同一个 `face-plan` 按固定顺序
  组合后一次产出完整 track：保持“单 writer、整轨 swap”的不变量，但完全纯。
- 同步与异步只是是否把纯计算交给 shell worker；语义函数完全相同，不再维护两套增量
  逻辑。worker 内部的 memo 只是 shell 加速缓存，键为纯输入/版本，结果仍是纯值。
- `face-track` 最终写入 `doc.faces`（不可变值），render 直接读 world。

### 5.3 UI projection / derived projection

- 投影写是纯函数：
  ```racket
  ;; lines + faces -> doc 新值（保留合法光标，文本变化不记历史）
  (doc-set-projection doc lines faces) -> doc'
  (doc-set-derived-projection doc lines face-track base-version)
     -> (values doc' accepted?)
  ```
- 当前 `projection-write.rkt` 的字符/行 diff、face 按行更新等算法保留，但改为
  纯值变换，不需要 engine cache；是否需要增量只在性能层：
  - 文本/face 差量由 `doc` 比较当前值和新值得到；
  - derived 旧基线就是 `doc` 当前 lines/faces，不再有 per-doc derived cache；
  - `base-version` 直接和 `doc.version` 比较实现 CAS。
- projection/derived 文档不产生用户 changes / undo；用户编辑 derived（`intent`）走
  普通编辑面并产生 changes，由 owner 插件在纯 hook 中协调。
- `role` 决定允许的写入口：`projection` 只允许投影写；`system` 只读；`derived` 允许
  投影写或按 policy 用户编辑；`user` 走用户编辑面。入口校验是纯函数。

### 5.4 编辑操作面与 hook pipeline

纯编辑计划：

```racket
(edit-plan (kind insert) (view vid) (point pt) (text "...")
           (count 1) (caret-delta 0) (delete-plan #f))

;; before hook 只改 plan，不改 world
(hook-before : (caps world plan ps) -> (values plan' ps' effects allow?))

;; raw apply: plan -> store' + changes
(raw-apply : (world plan) -> (values world' changes))

;; after hook 拿到 change-context（world 已是新值）
(hook-after : (caps world change-ctx ps) -> (values world' ps' effects))
```

- `validate` / `transform` 只接收 edit-plan 与只读 world；`derive` / `observe` 接收
  操作后的 world + `change-ctx`，通过 capability 做纯更新（例如 face 计算可在
  step/effect 里完成，而不是直接摸 engine）。
- changes 流是普通纯 hook；workspace / color / completion / bilingual 都只是纯 handler。
- `plugin-runner` 按 priority/order 顺序折叠：
  `(world, ps) -> (world', ps', effects)`；每个 hook 只写自己的 `ps`，runner 统一写回
  owner 槽，插件无法越权覆盖别的 `ps`（能力是全量的，但所有权写回仍集中）。
- 异常在纯 runner 边界捕获成 error event/记录（纯 `record-error` + flash），保留该
  插件旧 ps，其他回调继续。异常消息不包含 exn 对象，只存纯数据。

### 5.5 layout / frame / resources

- layout 树 / pane / 多编辑区 / area-slot 继续用纯值；`ops/layout.rkt` 全部是
  `world -> (values world' effects)` 或 `frame -> frame'`。
- 资源只有元数据；view 成员关系只在 store；`resource-for-view` 纯查询 store。
- close pane 只改 layout；close buffer 是纯 workflow：摘 layout view + 删 store view/doc
  + 删 resource + 清理 bilingual pair（通过 action/hook），必要时产出 IO/confirm
  effect。
- pane 术语保持 `pane`（布局资源）与 `render panel`（渲染输入值）分离，模块边界避免
  混淆。

### 5.6 session / input / placement / 命令

- input / placement / command-mode / pointer / find / pending 是纯 session 子状态。
- 命令表由 program 的纯描述生成（缓存是 program 级纯值/不可变常量）；guard 是纯函数
  `(world ps) -> bool`。前缀遮蔽规则（guard-aware）保留，变成纯 lookup 算法。
- key dispatch 纯函数：
  ```racket
  (dispatch-key program world key) -> (values world' effects)
  ```
  负责 pending、scope 计算（focus/view-scopes/mode/resource command-stack）、
  owner 解析、命令执行；没有 `ed`。
- 输入栏 / placement / find / replace 的编辑操作都是纯 session 变换；同步到 UI view
  的文本/光标通过 projection 写入口完成（或直接作为派生视图由 `project` 生成）。
- 鼠标按纯 `layout-hit` + 坐标换算更新 focus/selection/drag；seam drag 是纯 layout 变换。

### 5.7 IO / action / workflow：无 continuation 的纯状态机

以打开文件为例：

```text
key/open-action
  -> 纯 workflow：分配 req-id，记录 pending-op (open req-id path)
     产出 (effect (fs/read req-id path))
io-result(ok, text)
  -> 匹配 pending-op，创建 doc/view/resource（纯 store/resource 更新）
     启动 placement（纯 session）
     删除 pending-op
```

- save / save-as / quit-confirm / close-confirm / filetree create-delete-rename-find 同理：
  全部拆成“纯状态更新 + effect + pending-op”，没有藏在调用栈里的续体。
- `pending-ops` 是 S-exp 表；`req-id` 由 world 计数器分配；重复/过期结果按 id 丢弃。
- 写文件失败转入纯 `record-error` + flash；成功更新 resource 的 path/mode/saved-version。
- 这样 open/save/quit/filetree 流程也能纯测试：给 `step` 喂 canned `io-result` 即可。

### 5.8 jobs / timers / workspace / source / 异步运行时

详细设计见 [`ASYNC.md`](ASYNC.md)。

- job 账本就是 world.session.jobs 的纯值；提交 job：
  - 分配纯 job-id（world 计数器），更新账本，产出 `(effect (job/submit ...))`；
  - shell runtime 把 job 派发到 worker 线程池，完成后发
    `(job-result id kind result tag)` event；
  - `step` 校验账本 + 调用纯 job-result handlers + 清理。
- service 声明为纯 `payload -> result`；worker 异常统一转 `job-error` 值。
- timer：timer-id 由纯计数器分配，`schedule`/`cancel` 是 effect；shell timer
  runtime 到点发 `(timer id)` event，插件 handler 纯更新。
- IO：`fs/read` / `fs/write` 由 shell io worker 执行，结果作为
  `(io-result req-id ok? data)` event 回来；主线程不阻塞。
- source-store 不再是隐藏 host 状态：`sources` 是 `resources + user docs` 的纯投影；
  workspace 是纯分析结果 / 异步 job 结果安装到 world.analysis，按
  `(doc-id, version)` CAS。
- 异步 shell 只持有线程 / channel / 队列 / 线程池，不持有语义真相；
  headless 同步解释器保留同一 effect/event 协议用于单测与脚本。

### 5.9 render 与 shell

详细设计见 [`RENDER.md`](RENDER.md)。

- 权威状态是纯 world；渲染投影 = world + shell-held `render-state` + overlays。
- `render/bridge.rkt`：
  - `render-state` 显式保存 doc version / core buffer / core view / core render cache；
  - 按纯 doc version 同步 core buffer，未变时复用对象；
  - overlay 作为额外 core panel 叠加；
  - core `render-display-patch` 产出 render / selection pieces。
- `render/paint.rkt`（纯）把 pieces + screen 变成 S-expr paint ops：
  `(clear) | (draw row col text attr) | (cursor row col) | (cursor-hide)`。
- `config/theme.rkt` 是纯 theme 数据；`host/render.rkt` 安装 tui 样式并把
  paint ops 翻译为带颜色 / 属性的终端 bytes。
- `host/tui.rkt` 只消费 paint ops / bytes 与驱动事件循环；不计算布局 / 文本。
- **任何 mutable core 对象都不是 edit-tui 的权威状态**；`render-state` 可丢弃重建。

### 5.10 持久化

- `world->snapshot-sexpr` 是纯选择函数：只导出可恢复子集（layout/areas/resources/
  user docs/views/view-states/id counters 等）。
- `restore(world, datum)` 是纯函数：校验 schema、构造新 store/frame/resource，不修改
  任何旧对象；恢复失败返回原 world + 可记录错误。
- 因为 world 本身可 S-expr，可以直接支持完整调试快照/事件回放；持久化只是选择字段。

---

## 6. 插件能力模型

### 6.1 插件是什么

插件是一个**纯 spec 值 + 一组纯 handler**，由不可变 program 持有：

```racket
(plugin-spec
  (id pair)
  (initial-state ...)         ; 纯 S-exp 值
  (hooks (...))               ; (hook owner id operation phase priority fn)
  (commands ((scope keys value) ...)) ; value = plugin-command | guarded | mode
  (command-scope global)
  (view-scopes ((vid . scope) ...))
  (sync fn)                   ; #f | (caps world ps -> (values world' ps' effects))
  (overlays fn)               ; #f | (world ps -> (listof overlay))
  (key-owner fn)              ; #f | (world ps -> scope | #f)
  (actions ((kind . fn) ...)) ; 插件拥有的 action handler
  (services ((kind . fn) ...)) ; 纯 job service payload -> result
  (handle-job fn) (handle-timer fn))
```

handler 统一形状（除只说读的查询/hook before）：

```racket
;; 命令 / timer / job-result / sync / action
(caps world ps input) -> (values world' ps' effects)

;; hook before（validate/transform）
(caps world plan ps) -> (values plan' ps' effects allow?)

;; hook after（derive/observe / changes）
(caps world change-ctx ps) -> (values world' ps' effects)
```

`caps` 是从不可变 program 构造出来的能力函数集合（与 hook registry/action handlers
绑定），**不是可变状态**。插件不拿 `world` 之外的隐藏 engine；所有读写通过纯
capability，返回新的 world/ps/effects。插件状态由 runner 按 owner 写回 `world.plugins[id]`。

约束：

- 插件状态必须是可序列化纯值（透明不可变结构或 tagged list；提供 `->sexpr`/
  `sexpr->`），不得持有 box/closure/thread/channel/文件句柄/模块级可变 cache。
- 需要缓存时：放自己的 ps；或从 world 纯派生；或作为 shell worker 的内部加速缓存
  （输入输出版本纯值，结果仍走 event）。
- 插件之间通过 action / job / shared world read 通信；需要 IO 的动作只能产生 effect。
- 插件仍拥有编辑器的全部能力（不是权限沙箱）：read/edit/doc/layout/session/runtime
  能力面都可以按需 require；拆模块是为了可读性和边界，不是限制插件。

### 6.2 能力面模块（插件需要的功能清单）

| API 模块 | 内容 | 主要消费者 |
|---|---|---|
| `api/value.rkt` | point/range/selection/change/rect、key token、key-text、command-table DSL、mode/guarded command、face/style 值、overlay/job/timer/action/effect 构造器 | 所有插件 / feature |
| `api/plugin.rkt` | `make-plugin`、`make-hook`、command DSL、`plugin-result` 组合、action/handler 构造 | 所有插件 |
| `api/query.rkt` | 只读世界查询：doc/view/resource/layout/session/workspace | 所有插件 / feature |
| `api/edit.rkt` | 用户编辑面：insert/delete/paste/replace/undo/redo/kill-line、move/set-point/select/scroll/ensure；raw 面只给内部 ops | pair/indent/completion/docs/bilingual/features/host |
| `api/doc.rkt` | doc/view 生命周期、role/readonly/derived metadata、UI projection、derived projection、face track 安装、CAS version | host workflows、bilingual、color/docs/completion |
| `api/layout.rkt` | split/close/focus/resize/cycle/toggle pane、attach/detach/focus view、pane/view 查询 | layout/filetree/resources/bilingual/features |
| `api/session.rkt` | flash/error、input/placement/find/pointer 查询与纯迁移、pending 清理 | features/host workflows/少数插件 |
| `api/runtime.rkt` | job 提交/账本查询、timer 调度/取消、overlay、action 提交、effect 构造 | completion/docs/filetree/bilingual/workspace |
| `api/action.rkt` | 内置 action 值构造 + 插件 action 值/注册 | 跨插件请求 |

查询内容按现有消费者整理如下：

- **doc 查询**：id 集合（按 role）、kind/role、readonly、owner/source/policy、
  text/lines/line/range-text、version、face-at、历史状态（can-undo/redo）。
- **view 查询**：doc-id、kind/role、text/lines、point(line,col)、primary-range/
  range-text、anchor、width/height、line-numbers?、cursor-screen-position、face-at；
  `view-ids-for-doc` 由 store 返回（保持顺序）。
- **resource 查询**：list/find-path/find-doc/find-id、path/name/mode/saved-version/
  dirty?、normalize/display path、opened-paths、resource-for-view。
- **layout 查询**：focus pane/view/kind、pane by id/list/visible/active/views、
  visible editor panes、focus content rect、view-location、layout/config/screen/
  view-scopes。
- **session/world 查询**：flash、async?、input/placement/command-mode/pointer/find/
  pending、jobs/pending-jobs、errors、workspace、open texts、source snapshots。
- **写能力**：见上表；所有写返回 `(values world' effects)`（或由 `caps` 包装后返回），
  不直接改对象；face/derived 写带 `base-version` CAS。

### 6.3 现有插件 / feature 需要的能力矩阵

| 模块 | 主要需要的能力 |
|---|---|
| pair | query 文本/行/point/mode；edit-plan before transform（text/caret-delta/delete-plan）；无 world 写 |
| indent | query 文本/point/mode；edit-plan before transform（text） |
| layout | layout 操作（split/close/focus/resize/cycle/toggle）+ sidebar feature；命令 DSL/mode-command |
| filetree | 自有 ps（树/展开/查找状态）、command/guarded/scope、UI projection 写、query 资源/打开路径/focus/visible panes、action（open/create/delete/rename/find）、job effectful service（目录扫描/查找）、timer/job result、input 流程由 action+workflow |
| resources | query resources/views/version/dirty、UI projection 写、focus/attach view、placement start、action create/delete view/close buffer、command/guarded/scope |
| racket-color / c-color / bracket-color | query doc lines/text/version/mode/focus/view-ids、face provider（纯计算）或 face track/lines 写、changes hook、sync、face-result CAS/effect；不得有隐藏可变 cache |
| completion | command/key-owner/overlay、timer、job 提交/纯 completion service、query focus doc/point/version/mode/path/workspace/open-texts、edit（accept 插入/替换、光标/ensure）、action show-docs、input/placement 查询 |
| docs | command/scope/sync、job 提交/result、effectful docs/man job service、UI projection 写、edit cursor/ensure、pane visible、query focus doc/resource/mode/workspace、action/owner API（可由 action handler 化） |
| bilingual | 自有 pair ps、hook（changes/insert/delete 反译等）、timer、纯 translation job service、derived doc/view 生命周期、derived projection 写、query docs/views/resources/focus、layout split/focus/attach、replace source lines、action；所有状态纯值 |
| workspace | changes hook、timer/job、纯 analysis service、world.analysis.workspace 只读安装与查询、source 纯投影 |
| input feature | session input seed/active 查询与迁移、UI projection 写、layout pane 聚焦/切 view、key-text/command-table |
| placement feature | session placement 查询/迁移、layout focus/hit/pane query/add view、view-location、projection geometry |
| mouse feature | layout hit/geometry/seam drag、focus pane、view point/scroll/select、session pointer/drag/select-drag、edit 操作 |
| find feature | session find、query view text/doc version/point、edit select/ensure、input 流程 |
| replace feature | input/selection 查询、edit replace-text（纯 edit） |
| sidebar feature | layout pane 查询/cycle/toggle/view-scopes |
| open-buffers feature | query resources + doc text（纯派生 open-texts） |
| host workflows | 纯 workflow 状态机 + fs/job/timer/persist effects；读写文件不进入 ops/plugins |

### 6.4 插件与服务边界

- 插件声明的 `services` 是**纯函数** `payload -> result`；如果服务需要 IO（目录扫描、
  man/库文档、读取磁盘源码），由 host 提供对应 `effectful/invoke-service` 适配器，
  仍通过同一 job 协议返回纯 result。插件不能自己在 sync/hook 里做 IO。
- action：内置 action（open/close/save/quit/prompt 等）由 host workflow 处理；插件
  action 用 `(action kind payload)` 数据，由 program 中注册的 owner handler 纯执行，
  可返回更多 action/effects；未注册 action 记录纯错误。
- 插件异常：纯 runner `with-handlers` 捕获，丢弃该 handler 的部分效果，保留旧 ps，
  记录纯 error/flash；其他插件继续执行。

---

## 7. 解决当前冲突的设计答案

1. **文档角色冲突**：用 `role = user | derived | projection | system` 明确区分；
   pane 的可挂载 role 由配置表声明，不再用 `'ui` 同时覆盖投影与 help。
2. **host cache / `ed` 句柄**：`ed` 整个消失。`sources` / `workspace` 是纯派生或
   world.analysis 切片；设备/线程缓存留在 shell，不能进语义；插件只读纯 world。
3. **`face-target` 可变写回**：改成纯 `face/compute` effect + `face-result` event
   的版本 CAS 安装。
4. **derived 基线缓存与 doc 分离**：基线就是 store 中当前 doc 的 lines/faces；
   derived 写是纯 diff 函数 + CAS。
5. **`resource.views` 与 store 双份**：资源不存 view 列表；view 成员关系只在 store。
6. **panel / pane 词汇冲突**：布局用 `pane`；渲染输入用 `render panel`，模块隔离。
7. **actions 硬编码 host->owner**：action 可注册、纯数据分发；需要 IO 的 action 产
   effect + pending-op；不再有隐式调用栈续体。

---

## 8. 实施阶段（在 edit-tui 下）

每个阶段都先在 `edit-tui-test/` 写纯测试并跑通，再进入下一阶段；旧
`edit-tui/` 保持可运行作为行为参考。

### Phase 0：骨架与规范

- 建目录、README/DESIGN、`core` 纯值迁移（`edit-tui/core` 的 layout/pane/projection/
  focus/command/job/face 复制整理到 `edit-tui/core`）。
- 定义 S-expr codec 协议与 `pure-value?`/roundtrip 测试工具。
- 定义 `world` / `event` / `effect` / `action` 数据构造与最小 `step` 骨架。
- 建立层次检查测试（model/ops/plugins 不 require host/tui/fs/thread；world->sexpr 无
  不可序列化值）。

### Phase 1：纯 store + edit ops + hooks

- 不可变 `doc/view/store`、纯编辑算子（复用 `core` 的 track/command/history/
  point/range/selection/change）。
- `ops/edit.rkt`（raw）+ `ops/surface.rkt`（before/after hook pipeline，纯 plan）。
- 纯 `plugin-runner` + hook/command 描述；实现 `pair` / `indent` 作为首个纯插件。
- 测试：插入/删除/自动配对/撤销重做/changes/选区 rebase/hook owner 写回/异常捕获/
  S-expr roundtrip。

### Phase 2：frame/layout/resource/session + render

- 迁移布局/多编辑区/resource/input/placement/pointer/find/session 为纯值 + 纯迁移。
- `project` 纯渲染模型 + scene patch；TUI 字节输出留在 host adapter。
- 测试：layout split/close/focus/resize/area checkout、鼠标命中/拖选、sidebar、
  placement、input、render 增量/纯快照 golden。

### Phase 3：runtime 协议（effects/jobs/timers/pending-ops）

- 定义并实现 `host/runtime.rkt` effect 解释器（fs/read/write/list、job worker、timer、
  face worker、persist）。
- `ops/workflow.rkt` 用 pending-op + request-id 重写 open/save/quit/close/prompt/
  filetree IO 流程；step 可接受 canned io-result 纯测试。
- job 账本/服务协议、timer、error/flash 纯状态实现。

### Phase 4：能力 API + 插件迁移

- 落实 `api/{value,query,edit,doc,layout,session,runtime,action,plugin}.rkt`。
- 按依赖顺序迁移插件/feature：
  1. layout / sidebar / placement / mouse / find / replace / input / open-buffers
  2. filetree / resources（action + effectful job services）
  3. color 系列（纯 face-provider + face-result CAS；去掉全局 mutable cache）
  4. completion / docs（纯 job service + UI projection + action handler）
  5. workspace / source（analysis 纯切片 + 异步结果安装）
  6. bilingual（derived lifecycle + 纯 project + action/state）
- 每个插件补齐纯单元测试；比较旧行为的增量/边界测试。

### Phase 5：app/bootstrap + session persist + 端到端

- 纯 `bootstrap` 构造 initial world + program；`app/main.rkt` 驱动 shell event loop。
- `world->snapshot` / `restore` 纯函数 + `host/persist.rkt` 文件读写；测试旧 session
  兼容读取。
- 端到端脚本测试：模拟 key/paste/mouse/timer/job/io-result 事件序列，断言 world
  S-expr golden 与效果列表；headless 驱动跑现有回归场景。

### Phase 6：parity、性能与切换

- 将 `edit-tui/test/` 的行为用例迁到 `edit-tui-test/`（纯 step + effect mock）。
- 性能基准：大文件编辑、增量 face、derived 投影、render patch；确认不可变持久化结构 +
  局部 diff 不会退化；必要优化只放在纯数据结构和 shell worker/cache。
- 全部通过后切换入口/安装脚本到 `edit-tui`；旧 `edit-tui/` 保留为参考，
  后续再清理。

---

## 9. 测试与验收要点

1. **纯性检查**
   - `model`/`ops`/`plugins` 源文件不 require `racket/file`、`racket/thread`、`tui`、
     `host/*`；不调用 `current-seconds` / `getenv` / `system*`（除纯语言库外）。
   - `world->sexpr` 结果中不出现 procedure/box/struct 实例/port/thread/channel；
     `(sexpr->world (world->sexpr w)) == w`。
2. **确定性**
   - 相同初始 world + 相同 event/effect-result 序列 -> 相同 world 与 effects；
     可直接做事件日志回放/差分。
3. **效果脚本测试**
   - mock shell 对每个 `effect` 返回预置结果（文件内容、job result、timer、face result）；
     无真实终端/线程/文件系统也可测试完整 open/save/quit/filetree/docs 流程。
4. **行为回归**
   - 旧 `edit-tui/test/` 中的 ops/hooks/layout/derived-incremental/ui-incremental/
     bilingual/completion/docs/workspace/persist 等行为逐项映射为纯 step 测试。
5. **边界测试**
   - 插件只能通过 api/* 与纯值依赖；world 之外的 shell 变量不参与语义；render 纯输入
     只来自 world。
6. **性能/内存**
   - 持久化文本/face 序列结构共享；编辑/face 更新只重建受影响块；derived 按行 diff；
     render 纯 patch 缓存；face/workspace/job 可并行 worker（shell 加速，不改变语义）。

---

## 10. 最终形态一句话

`world` 是一个完整可序列化的 S-expr；`program` 是不可变的纯函数装配；`step` 是
`(program, world, event) -> (world', effects)` 的纯函数；所有 feature/plugin 都是遵守
同一返回约定的可组合纯 reducer；`host` 只负责把 TUI/文件/线程/时钟翻译成 `event`
并执行 `effect`。


---

## 11. 当前实现进度（Phase 4/5/6 完成）

已按本方案在 `edit-tui/` 落地纯 world + S-expr codec + step/effects 架构；
`edit-tui-test/` 已恢复并覆盖 roundtrip / edit+hooks / workflow+io-result /
增量 render / snapshot / 分层纯性检查。

- 已完成：不可变 doc/view/store/history、纯 edit/surface/hook、纯 key dispatch、
  layout/frame、workflow（open/save/quit/close + pending-ops）、runtime（job/timer/
  action/overlay）、projection/derived/CAS face、S-expr snapshot、scene render、
  host effect interpreter。
- 已完成插件示例：pair / indent / layout / resources / filetree（scan job）/
  bracket-color / completion（timer+job+overlay+key-owner）/ docs（action+projection）/
  bilingual（derived lifecycle）/ workspace（timer+job+CAS）/ 基于 `lang/` 的
  racket-color / c-color / indent。
- 已接入：多编辑区 area switch、鼠标拖选/滚轮/seam drag、纯 scene + 最小 TUI shell
  （`edit-tui/edit.rkt`）、session 文件读写。
- Phase 5 收口：quit/save/close 的纯 pending-op continuation 串联完成（保存成功后
  自动继续 quit/close）；canned io-result 端到端测试已建立。
- Phase 6 渲染层：壳持有 `render-state` + core `render-display-patch` 增量 pieces；
  纯 `render/paint.rkt` 产出 paint ops；`config/theme.rkt` + `host/render.rkt`
  完成 face/overlay/theme 到 tui bytes 的翻译；冷启动/resize clear + 全量，其余增量。
- Phase 6 异步：`host/runtime.rkt` 落地 job worker 线程池、IO worker、timer runtime、
  幂等派发与单一 event-channel；`host/tui.rkt` 不再阻塞执行 job/IO；同步
  `host/effects.rkt` 保留同一协议用于 headless / mock 测试。
- 测试：render theme/attr、paint ops、异步 job/timer/IO、async workspace
  timer→job→CAS 端到端用例，以及 rebuild 配置 / keymap / i18n / 插件按键装配测试。
- Phase 6 parity / 切换：旧 `edit-tui/` 已移除，`edit.rkt` 是唯一运行入口；
  rebuild 从 `config/`（settings / keymap / messages / theme）装配，插件命令统一走
  named-command + 有效 keymap，help 由 keymap + locale 生成。
- 兼容回退清理：旧静态 help / 插件内置命令表 / 无 i18n 文案 fallback 已删除；
  所有 UI 文案来自 `config/messages/`。
- bilingual 翻译器按语言包组织（`data/<target-language>.rktd` + language-pack registry），
  settings 的 `translation.target-language` 决定装配哪个翻译器。
