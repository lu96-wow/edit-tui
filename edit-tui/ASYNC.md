# 异步运行时设计（edit-tui）

异步的边界只有一条：**纯 `step` 产出 effect，shell runtime 执行 effect 并把结果作为 event 送回。**
插件 / model / ops 不知道线程、channel、文件句柄。

## 1. 协议

### 1.1 effect（world -> shell）

```racket
(effect (fs/read  req-id path))
(effect (fs/write req-id path text))
(effect (job/submit job-id kind request tag read-snapshot))
(effect (timer/schedule timer-id delay-ms))
(effect (timer/cancel timer-id))
(effect (face/compute req-id doc-id version service-kind request read-snapshot))
```

### 1.2 event（shell -> world）

```racket
(io-result req-id ok? data)
(job-result job-id kind result tag)
(timer timer-id)
(face-result doc-id version key mode rows)
```

- id 由 world 内纯计数器分配（req-id / job-id / timer-id）。
- 过期 / 重复结果按 id 丢弃；插件结果按 `(doc-id, version)` 等 CAS 校验。
- `job-error` 是结果值而不是异常；worker 异常统一转 `(job-error message)`。

## 2. 纯侧职责

- `ops/runtime.rkt` / `ops/workflow.rkt` / 插件 handler：只修改账本、pending-ops、
  插件状态并返回 effect；不调用线程 / 文件 / 时间。
- `core/ops/step.rkt`：`(program, world, event) -> (world', effects)`；同一套 step 同时服务
  交互 shell 与 headless 测试。
- job ledger / pending-ops / timer-id 都在 world.session 中，可序列化、可回放。

## 3. Shell runtime（`host/runtime.rkt`）

```racket
(struct runtime
  event-channel     ; 所有异步结果进入这个 channel -> TUI on-source -> step
  services          ; 不可变 service-registry（来自 program）
  job-channel       ; job worker 请求队列
  job-workers       ; N 个 worker 线程
  io-channel        ; fs worker 请求队列
  io-worker         ; 1 个（或 N 个）IO worker 线程
  timer-table       ; timer-id -> thread（加锁保护）
  timer-lock
  dispatched        ; job-id -> #t（幂等派发 + 加锁）
  dispatch-lock
  stop?             ; 停止标志
)
```

职责：

- `dispatch-effects!`：
  - `fs/read` / `fs/write` → io worker queue；
  - `job/submit` → 幂等检查后放 job worker queue；
  - `timer/schedule` / `timer/cancel` → timer 表与定时线程；
  - 不阻塞主线程，不直接调用 step。
- job worker：
  - 从 services 运行 `(snapshot request) -> result`（兼容旧 `payload -> result`）；
    捕获异常转 `job-error`；service 由插件自己声明（例如 filetree 的 scan/search），
    host 只提供通用执行器；
  - 把 `(job-result ...)` 放进 `event-channel`；
  - 不访问 world。
- IO worker：
  - 执行文件读写，捕获异常；
  - 把 `(io-result req-id ok? data)` 放进 `event-channel`。
- timer：
  - `schedule` 启动 sleep 线程，到期移除自身并发送 `(timer id)`；
  - `cancel` / `stop` kill 线程并清理表。
- face worker：
  - 一个串行 worker，按 doc-id 合并 pending 请求，只保留最新一个；
  - `face/compute` payload 携带 `(base-text-version text-version kind edits text-track focus base-key)`；
    `text-track` 是不可变持久化行序列，worker 直接读取该版本行数据（不复制全文）；
  - worker 按 `(service-kind, doc-id)` 持有 shell-local 的增量缓存（不进入 world / 快照）；
    text-version 连续时用 `color-edit*/lines` 只增量重扫脏行，断层时回退全量；
  - 服务协议为 `(snapshot, (list cached request)) -> (list key mode rows new-cache)`；
    `key = (text-version focus)` 是纯版本键；cache 记住 text-version / color state /
    上次结果 key / focus 影响行；
    `mode='delta'` 时 rows 是 `((line . row) ...)`，只含 dirty 行 + 旧/新 focus 影响行；
    `mode='full'` 时是完整行；
  - doc meta 的 `face-key` 记录当前 face-track 对应的版本键；插件提交时直接从 world
    读 `face-key` 作为 base-key，不维护请求/回执握手；base-key 与 worker cache key
    不匹配（结果被丢弃 / 同步路径写入 / 缓存断层）时 worker 自动回退 full；
  - 把 `(face-result did version key mode rows)` 放回 event-channel；`step` 按
    doc version 做 CAS：delta 直接按行 `track-rewrite`，full 走完整 rows 安装，
    并把 doc 的 `face-key` 设为结果 key，随后 TUI 重绘（paint signal）。
- `stop-runtime`：幂等，kill 所有 worker / face / timer 线程。

## 4. 交互 shell（`host/tui.rkt`）

```text
启动：install-theme! -> start-runtime -> TUI with-tui
事件循环：
  - 输入事件：step -> dispatch-effects! -> draw!
  - on-source 收到异步 event：step -> dispatch-effects! -> draw!
  - quit 后停止 runtime；退出 TUI
```

- runtime 事件经单一 `event-channel` 注册到 `tui:on-source`；回调只做
  `process-event` + `draw!`。
- `step` 返回的 effects 全部异步派发；不在主线程 run-service / 文件 IO。
- headless 驱动（`host/effects.rkt`）保留同步解释器用于脚本 / 单测：
  同一 effect/event 协议，可注入 mock IO；异步交互与同步 headless 共享同一 step。

## 5. 测试要点

- job：worker 真正异步执行，结果经 channel 返回；异常转 job-error；重复派发幂等。
- timer：schedule 后收到 timer event；cancel 后不收到。
- IO：fs/read / fs/write 经 worker 返回 io-result；失败带错误消息。
- 端到端：async workspace/completion 流程（timer -> job -> CAS 安装）用真实 runtime。
- 停止后不泄漏线程（可通过重复 start/stop 与测试退出验证）。
