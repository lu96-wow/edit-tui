# 功能细节清单（重构 parity 基线）

本文件记录历史 `edit-tui/`（已移除，保留在 git 历史中）已经实现、重构时必须保留的行为细节。任何重构/迁移如果改变
下列行为，必须同步更新本文件并在测试中明确说明。

状态标记：
- `[x]` 当前实现已对齐
- `[~]` 部分实现 / 有差异
- `[ ]` 尚未迁移

> 原则：**先保留行为，再重构可读性**。功能缺失不能以“新设计更纯”为理由静默丢掉。

---

## 1. 渲染 / 光标 / theme

- [x] **软件光标**：原实现终端启动后 `cursor-hide`，不显示硬件光标；光标由 core
  overlay piece（`cursor` / `cursor-secondary`）以 reverse 样式画在字符格上。
  - 光标在空白格、行尾、宽字符、选区、overlay 下都要正确显示。
  - 增量渲染移动光标时，旧格恢复普通 face，新格画 cursor overlay。
  - 默认不应调用 `format-cursor-show`；如做硬件光标必须显式配置，不能混用。
- [x] 增量渲染：冷启动 / resize 清屏 + 全量；普通编辑只输出变化 pieces。
- [x] 壳持有 render cache，丢弃后从 world 重建 screen 必须一致。
- [x] theme 数据与 tui 样式安装分离。
- [x] face / overlay attr 翻译：symbol / `face` / `(overlay . face)` 已支持；
  docs（docs-title/dim/body）与 input（input-prompt/input）已对齐 theme；其它插件新增
  face 已纳入 theme。
- [x] overlay 渲染：作为额外 render panel 叠加已支持；completion 弹窗几何已迁移。
- [x] face 异步计算：face worker（最新请求合并、整轨 swap、paint signal）；
  当前实现通过 `face/compute` effect + `face-result` event（版本 CAS、整轨写回、
  TUI 重绘）实现，headless 同步解释器共享同一协议。
- [x] completion 弹窗几何：按内容区限制宽度、优先下方/上方、避免越界、行数截断、
  宽字符对齐。

## 2. 编辑 / 输入 / 鼠标 / 布局 / 命令

- [x] 插入 / 删除 / 选区 / 多光标 / undo / redo / kill-line 基础路径。
- [x] **pair 自动配对**：
  - 通用 / Racket / C 各自配对表（C 含 `'`）。
  - C 的 `< >` 只在 `#include` 指令里配对（`#include <...>`）。
  - 输入开符号时判断右侧闭符号是否已被外层括号“拥有”；有主时补新闭符号，
    不能错误复用外层闭括号。
  - 字符串 / 注释里的括号参与 lexer 栈判断时不产生配对/ownership 影响。
  - 光标在空配中间：Backspace 删一对；Delete 在开符号前同样删一对。
- [x] **indent**：Enter 后 Racket 复制当前行缩进，C 复制前导空白（同旧版实际实现）；
  其它 mode 普通换行。
- [x] **输入栏**：
  - prompt prefix 只读且使用 `input-prompt` face；可编辑部分是 `input` face。
  - 键位：Enter/Esc/Backspace/Delete/Left/Right/Home/End/C-a/C-e/C-b/C-f/C-h/C-t/C-g。
  - 光标只能在可编辑文本内移动；粘贴只插入可打印字符。
  - 取消 flash `"input cancelled"`。
- [x] **placement 鼠标**：placement 激活时点击 editor pane 直接把 view 放入该 pane，
  并聚焦；点击非 editor 不处理。
- [x] 鼠标 seam drag、点击内容区落点、拖选、释放清理、滚轮滚动。
- [x] **find**：
  - `C-x f` 打开输入栏，提交后选中最近匹配并 flash `find i/n`；
  - 空 query flash `find: empty query`，无匹配 flash `find: no match: ...`；
  - `C-up/C-down` 在匹配项循环，越界 wrap；
  - 查找跟随当前 focus view，文本变化后重算 matches。
- [x] **replace**：
  - `C-x c f` 完整标识符匹配；`C-x c s` 子字符串匹配；
  - 打开时捕获当前主选区文本作为源；无选区 flash `replace: no selection`；
  - prompt 显示 `Replace word/substring "<source>" with: `，源摘要过长截断加 `...`；
  - source == target 拒绝；replace 计数为 0 给 `replace: no match: ...`；
  - 成功 flash `replaced N occurrence(s)`；替换是一个 undo step 并进入 changes；
  - 完整匹配边界字符集含 `_ - ? ! * + / < > = % &`。
- [x] 布局命令：`C-w ←→↑↓` 拆分空 pane、`C-w d` 关闭、`C-x ←→↑↓` 焦点、
  `C-w c` resize mode、`C-b/C-b/Esc` 退出、tab 循环、`M-0..9` area 切换。
- [x] layout hook 扩展点：split / close / focus 支持 validate/transform/derive/observe
  hook，validate 可否决，after 可观察并更新插件状态 / 产生 effect。
- [x] **命令/scope**：
  - pending 多键前缀、guard fallthrough、mode command 有；
  - resource 级 `command-stack` 保存纯 scope 栈，同一 pane 换 active view / resource
    后键表立即变化；`mode-command-stack` 不再是占位。
  - mode 内未绑定键不插入文本并 flash `"<mode> mode: C-b exits"`；退出 flash
    `"mode exited"`。
- [x] **多编辑区**：
  - area checkout/checkin，chrome pane 在各 area 共享；
  - 切换 area 清 pending / drag / select-drag；
  - view 只能属于一个 area；光标/选区/视口随资源保留；
  - 预建 0..9 空 area，恢复/切换行为已对齐并有测试。
- [x] **line numbers**：`C-x n` 切换当前 doc 所有 view 的行号显示，并 flash
  `"line numbers: on/off"`。
- [x] **status / errors**：
  - status 含 resource display path、`*` dirty、`line:col`、visible editor pane 数、
    current area、doc-lock、placement、pending key、flash；
  - errors panel 默认隐藏，`C-e` 切换，`M-E` 清空；
  - error 行格式 `HH:MM:SS [ERROR] source owner context: message`（severity 大写，
    多行消息续行缩进）；插件/hook/job/IO 异常都进错误表且只存字符串。
- [x] **help**：`C-x h` 打开/聚焦只读 `*help*`；内容包含完整键位说明
  （编辑、查找替换、布局、文件/会话、面板/文档/双语、补全、filetree、资源、输入栏、
  placement、鼠标）；首次挂载 flash `"help opened"`，再次聚焦 flash `"help"`。

## 3. 文件 / 面板 / 插件

### filetree
- [x] 树根 + 展开/折叠；展开后 pending-cursor 定位与列保持；隐藏文件默认隐藏并可切换。
- [x] `C-f s` 递归查找（上限 200，no match / N+ matches / i/n flash），
  `Esc` 清除查找，`C-up/C-down` 在匹配项切换并展开祖先目录 / 聚焦目标行。
- [x] `C-f n` 新建文件、`C-f C-f n` 新建目录（输入栏，默认当前行父目录；
  非法名字保持输入栏并 flash）。
- [x] `C-f r` 重命名（预填旧名，更新已打开 resource path/mode）；
  `C-f d` 删除（y/n 确认，关闭受影响 resource）；根行禁止删除/重命名。
- [x] 异步 `filetree-scan` 与 `filetree-search` job；tag / job-id 防过期结果；
  scan 完成后 pending-cursor/column 定位。
- [x] 刷新（C-r / C-f l）清 scan key 并保留 expanded / 当前行光标。
- [x] 打开文件走 open-file action / placement。

### resources
- [x] buffer 行 + 缩进 view 行；dirty `*`；Enter 聚焦/placement。
- [x] `C-v n` 新建 view、`C-v d` 删除选中 view、`C-f d` 关闭 resource。
- [x] dirty resource 关闭需 `close-confirm`（y 保存后关 / n 直接关）；关闭后清理
  关联 derived/bilingual mirror。

### completion
- [x] changes 立即收起弹窗并 debounce 600ms；停顿后 timer 先开本地候选，再提交完整 `completion` job。
- [x] `C-o` 手动打开补全（focus 必须是 Racket/C editor）。
- [x] Racket/C 候选区别：Racket 支持 require/local/workspace 跨 buffer；
  C 支持 `#include`/libc/本地符号；空 prefix 在 C include 上下文可打开。
- [x] 候选包含 prefix 本身；只有存在其他候选才显示 popup。
- [x] popup 几何：宽度自适应/截断、上下空间选择、不越界、选中行高亮
  `completion-selected`、其余 `completion`。
- [x] 移动/接受候选时发 `docs/show` action 联动 docs 面板。
- [x] `accept` 插入 `completion-insert-text` 结果并进入 suppress-next 防重触发；
  接受后关闭并更新版本/光标校验。
- [x] 版本/焦点/光标 anchor 改变时关闭旧菜单；key-owner 仅 menu open 时生效。

### docs
- [x] `C-x d` 显隐 docs pane；`M-d` / `C-d w` 查询当前标识符。
- [x] `C-d f` 查当前最内层括号第一个词并自动锁定；离开括号范围自动解锁。
- [x] `C-d left/right` 文档 FIFO 历史导航（不重排）；新查询追加队尾；
  上限 20，超限淘汰队首未锁定项；锁定项不淘汰。
- [x] `C-d l` 切换当前文档锁定；状态栏显示 `doc-lock`。
- [x] 本地定义优先，保留原始换行/缩进；Racket 需支持 require/only-in/prefix-in/
  rename-in 解析；C 本地定义 + libc/man 3/2/3p/7 文档 + 中文 man 优先。
- [x] 异步 docs job：按 request-id 匹配、失败保留旧内容、面板隐藏时不提交 job；
  本地/库文档缺失给诊断文本。
- [x] docs face：标题/分隔/正文（theme 已有 `docs-title/docs-dim/docs-body`）。
- [x] docs 刷新/同步不丢内容、不无谓改 version/cursor；查询失败保留旧条目。

### bilingual
- [x] `M-l` 仅对 Racket buffer 打开/聚焦/关闭 pair；mirror 是 derived、无 resource/
  history；源 buffer 为权威。
- [x] 行级 token 翻译词典（默认表 + 动态词典）；动态词条异步
  `bilingual-word-translate` job；冲突检测（static-en/static-cn）；提交后重译相关行。
- [x] 源修改：debounce timer + `bilingual-translate` / `bilingual-translate-edit`
  job 增量投影；源/镜像 viewport 行同步（列按光标行长度比例）。
- [x] mirror 可编辑（intent policy）：镜像变化反译回 source，走
  `bilingual-replace-source` action / `surface-replace-lines!`；失败恢复投影。
- [x] `C-x t` 手动全量翻译当前 pair。
- [x] mirror face 复制/翻译高亮（bilingual-* face）；source 关闭时清理 mirror/pair；
  detached mirror 可重新 attach。
- [x] mirror 通过独立 `doc-binding` 扩展绑定接入 completion / docs：补全按源文档
  候选池生成并翻译成 mirror 词形；docs 按 翻译词 -> 原词 复用源文档查询。
- [x] job/timer 结果带版本校验，过期丢弃。

### color / face 插件
- [x] Racket color：syntax + word-color + bracket depth 在同一 writer 合成；
  光标所在 symbol 的 word-color 被抑制；光标括号与严格配对括号高亮
  （字符串/注释不参与）。
- [x] C color：syntax + generic bracket depth/配对高亮；focus 改变时更新 match。
- [x] 通用 bracket-color：只处理 text mode（不覆盖 Racket/C）；
  通用括号深度背景、括号提亮、配对高亮；focus 改变时更新 match role。
- [x] color 增量 dirty-line 复用与 async face worker 整轨 swap/CAS。
- [x] face 写回 CAS：base-version 校验；同一 doc 只允许单 writer；旧结果丢弃。
- [x] 非目标文档不写 face track，避免清掉面板自己的 face。

### workspace / language
- [x] source snapshot 权威：打开 buffer > disk；未打开/关闭文件语言层按需读盘。
- [x] Racket workspace：源码/模块分析、本地定义、require 导出名；同步模式直接
  analysis-edit；async 模式 debounce timer → 增量 analysis job / 全量 analysis job。
- [x] job 结果按 job-id + `(doc-id, version)` CAS 安装；旧 job 结果丢弃；
  连续编辑合并到最新版本。
- [x] completion / docs 读取 workspace 的跨 buffer 分析结果。
- [x] mode 判定：`.rkt/.rktl/.rktd/.scrbl` → racket；无 path 时 `#lang racket`；
  `.c/.h/.i` 或 C 文本特征 → c；否则 text。
- [x] 语言模块不持有模块级可变 cache/delay；需要缓存由 shell/worker 显式持有。

## 4. 持久化 / 会话

- [x] **durable 子集**：layout / areas / area-slot / resources（相对 workspace 路径）/
  user buffer 文本 / view 选区与视口 / id 计数器（schema 2）。
- [x] **不持久化**：undo/redo 历史、faces、UI/投影 doc 内容、derived doc、
  analysis/source/workspace 缓存、session pending/modal/input/pointer/find/jobs/
  errors/flash/async?、timer/job 请求 id、screen 尺寸。
- [x] restore 校验 schema；layout 中不存在的 view 裁剪、空 editor pane prune、
  focus fallback、area-slot 校验保留、id max 校正；损坏快照保持 base world 不改。
- [x] `C-q s` 写盘，`C-q q` 清理 session；写盘可重复覆盖；旧 schema 明确拒绝（不做
  兼容），不崩溃。
- [x] 恢复后不出现旧 modal/input/pending（使用 base 的新 session）；插件状态使用
  base 初始状态；filetree expanded / docs 内容等 presentation cache 不恢复。

## 5. 异步运行时 / 事件

- [x] pure `step` + effect/event 协议；job ledger / pending-op / timer-id 纯值。
- [x] job worker 池、IO worker、timer runtime、幂等 job 派发、单一 event-channel。
- [x] face worker（或同等异步 face 协议）与 paint signal / CAS 结果安装。
- [x] headless 同步解释器与交互异步 runtime 共享同一协议；mock IO / canned event 测试。
- [x] 停止 runtime 不泄漏线程；重复 start/stop 安全；过期结果按 id 丢弃。

## 6. 测试 parity 对照

历史 `edit-tui/test/` 有 65 个文件，重构测试至少覆盖下列主题（已迁入 `edit-tui-test/`）：
areas, bilingual(+async/lexicon/translate), bracket-color, buffer-keymap,
c-color/c-language/c-pair, color-async/incremental/word, commands, completion-docs/scope,
contributions, derived-incremental, doc-kind, docs-bracket-lock/local-lines/queue/refresh/
required, engine-kinds, error-buffer, filetree-expand/find/io, find, help, hooks,
host/host-event, job-async, layers, layout, line-numbers, mouse, ops, ownership,
panel-resize, persist-minimal, placement, plugin-guard, plugins, replace/replace-lines,
require-completion, resource-path, resources-panel, save-quit, session-axes, sidebar,
state-split, tabs, timer, ui-incremental, universal-brackets, workspace(+async/cli)。

---

## 7. 重构时的保护措施

1. 每个行为修复/迁移先写对应纯测试，再改实现。
2. 涉及键盘/输入/面板的命令在 `config/keymap/<feature>/` 中声明 keys 与 help 文案。
3. 新 face 名称必须在 `config/theme.rkt` 中有定义；加 face 名称检查测试。
4. 任何模块级可变状态（box/hash/delay/semaphore/thread）只允许在 `host/*` shell 内；
   语义层/语言层/插件层通过静态检查禁止。
5. 重构 plugin state 为 struct 时提供 `->sexpr`/`sexpr->`，保持 world roundtrip 和
   session 快照稳定。
