# 数据形状设计（edit-tui）

原则：**先把数据形状定清楚，线程边界保持单向简单**。不引入调度器/依赖图；用
不可变值 + revision + 幂等写来消除复杂度。

## 1. World 切片

```racket
(struct world
  (schema slice-revs store resources workspace-root frame session plugins derived)
  #:transparent)

(struct slice-revs (store resources frame session plugins derived) #:transparent)

(struct derived
  (sources      ; #f | source-store
   workspace    ; #f | workspace
   face-cache)) ; #f | hash key -> 缓存值（可重建，不进 snapshot / 不进 world->sexpr）
  #:transparent)
```

规则：

- `world` 只有一个语义写线程（主线程）；worker 永远不持有 world。
- `world-with-*` 在 slice `eq?` 时返回原 world，不 bump `slice-revs`。
- `derived` 是可重建读模型；不进 durable snapshot。
- `render-state` / 渲染缓存只属于 shell，不在 world 中。
- `world->sexpr` 输出纯 S-expr（不出现 hash / vector / struct / procedure / box /
  thread / channel）；插件状态里的 map 用稳定排序的 `ps-hash` 编码。

## 2. Document / 文本 / face

```racket
(struct doc
  (id role name
   text-track   ; track（行 = string），持久化分块行序列
   face-track   ; #f（全默认）| track（行 = face vector | #f）
   rev          ; CAS 版本：文本 / face / meta 变化都推进
   text-rev     ; 仅文本轨变化推进
   face-rev     ; 仅 face 轨变化推进
   history      ; (history past future limit enabled?)，snapshot 引用 track
   readonly?
   meta)
  #:transparent)
```

语义：

- 文本编辑只 splice 受影响行区间；未变 chunk 在旧/新 track 之间共享。
- undo/redo 的 snapshot 直接持有旧 track。
- `text-rev` 用作语法着色 / workspace 分析 / 查找 / 补全 / 双语的内容缓存键。
- `face-rev` 用作渲染 face 同步键。
- `resource-dirty?` 比较 `saved-version` 与 `doc-content-version`（文本版本），
  纯 face 更新不会把文件标脏。
- `store-update-doc` 不再对全文 / history 做 `equal?`；按 track 是否 `eq?` 决定
  推进哪个 revision。

## 3. 插件状态

插件状态在 world 里必须是可序列化纯值。统一用 `api/state-codec.rkt`：

```racket
;; 命名记录：字段有名字，禁止 list-ref 神秘下标
(record (schema . 1) (field . value) ...)

;; 小 map：排序 alist，codec 稳定
((key . value) ...)
```

已经迁移的插件状态：

- `completion` → `(completion-state (schema . 1) (view-id . ...) ...)`
- `filetree` → `(filetree-state (schema . 1) (vid . ...) (expanded . alist) ...)`
- `resources` → `(resources-state (schema . 1) (view-id . ...) (rows . ...))`
- `workspace` → `(workspace-state (schema . 1) (requests . alist))`
- `racket-color` / `c-color` / `bracket-color` → `(color-requests (schema . 1) (requests . alist))`
- `docs` / `bilingual`：保留已有 struct + 显式 codec，world 里存 encode 后的纯 S-expr。

## 4. Effect / Event / 线程边界

读取不隔离：worker 通过 effect 携带的 `read-snapshot`（不可变 world/版本快照引用）
直接读对应版本文档/派生数据，不复制全文，插件从 world 读 `face-key` / 版本键。
写回仍隔离：结果只带版本键/变化行/纯数据回到主线程 `step`，按当前 world 版本 CAS
应用。world 内 `session.jobs` 只保存纯描述符，不能存 snapshot。

边界检查在 `model/pure-data.rkt`（写回部分允许原子 / list / pair / prefab struct /
track；禁止 hash / vector / 透明 struct / path / procedure / box；effect 的
read-snapshot 位置单独放行）：

- `step` 校验返回的 `effects`（读快照字段除外）；
- `host/effects.rkt` / `host/runtime.rkt` 把 `read-snapshot` 传给 service，并校验
  service 写回结果，不纯结果转 `job-error`；
- 异步 job 的 request 只剩 id / version / path / 编辑描述等参数；文档、open texts、
  workspace 派生、plugin state 等从 snapshot 读取，不再塞进 job payload；
- `job-error` 为 prefab struct，可跨边界。

```text
主线程（唯一 world 写者）
  step(world, event) -> (world', effects)
  world + render-state -> render -> paint

worker / shell（只做 effect）
  job/face/io/timer -> event（带 id/tag/version）
```

- worker：只接收 `(job id kind payload tag)` / `(face/compute ...)` 等纯数据；
  不读 world、不共享缓存；返回纯 result / `(job-error msg)`。
- step：所有结果按 id/tag/version 校验后写 world；过期结果丢弃。
- IO / timer / face / job 都走同一条 event 通道；不需要复杂调度器。
- `world->sexpr` 的纯性由 `edit-tui-test/data-shapes.rkt` 用默认插件装配覆盖。

## 5. 增量更新的落点

- 文本：track splice，chunk 共享（`ops/edit.rkt`）。
- 渲染：bridge 缓存 `(text-rev, face-rev, text-track, face-track)`；文本未变时只同步
  dirty face 行；文本变化时按 track 行块 diff 做范围替换，不再整文档重装。
- workspace：`derived.sources` 只对内容版本/路径变化的 doc 更新 source snapshot；
  async analysis / edit job 从 snapshot 读 doc 与旧 analysis。
- face/color：同步路径按 dirty line；异步 worker 在 shell 侧按 `(service-kind, did)`
  缓存 color/bracket state，按 text content version 增量重扫，并返回
  `(key mode rows new-cache)`：`key = (text-version focus)` 是纯版本键；
  `mode = 'delta` 时 `rows` 只含 `(line . row)` 变化行，`mode = 'full` 时才是完整行。
  当前 face-track 对应的版本键存在 doc meta 的 `face-key`（纯值，随 doc codec 序列化），
  插件直接从 world 读取；请求携带该 `base-key`，和 worker cache 的上一份结果 key
  一致才返回 delta，否则回退 full。delta 结果按 doc version CAS 后只 `track-rewrite`
  变化行，并把 doc 的 `face-key` 更新为目标 key；同步路径写 face 会清掉 `face-key`。
- 投影 / 状态同步依赖 revision / `eq?` 短路，不做全局依赖图调度。
- 本地基准：`racket edit-tui/bench.rkt`（编辑 + 渲染 / color / workspace / 默认插件）。
