# edit-tui rebuild

新架构的增量实现放在这里；旧 `edit-tui` 暂时保持可运行，按步骤迁移。

## 核心原则

1. **配置在源码目录，直接编辑文本，重启生效**
   - 配置目录：`edit-tui/config/`
   - 总开关：`config/settings.rktd`（locale / theme / 启用插件）
   - 不写 `<workspace-root>/.editdata/config.rktd`，不做运行时配置面板/schema。
   - `C-x s` 临时把 filetree 根切到 `edit-tui/config/`，直接编辑配置文件，再按 `C-x s` 返回；保存后重启生效。

2. **插件可选**
   - `settings.rktd` 里按 plugin id 声明启用/禁用。
   - 默认 `locale = en`，`bilingual = #f`，不产生 M-l 命令/按键/help。

3. **keymap + help 同目录，help 自动生成**
   ```text
   config/keymap/
   ├── index.rktd
   ├── core.rktd
   ├── layout.rktd
   ├── filetree.rktd
   ├── resources.rktd
   ├── docs.rktd
   ├── completion.rktd
   └── bilingual.rktd
   ```
   - `.rktd` 纯文本 S-expr：feature/plugin、groups、commands、keys、locale help 同文件声明。
   - command 符号同时作为稳定命令 ID；group/order/help 直接内联，不再需要单独 help-key / help 文件。
   - help 文档由“有效 keymap + 当前 locale”生成，改键/禁用插件后自动一致。

4. **messages 文案在源码 config/messages/**
   - `config/messages/en.rkt` 全英文默认文案（合并 keymap help）。
   - `config/messages/zh-CN.rkt` 中文可配置文案。
   - runtime lookup/fallback 在 `rebuild/messages/`。

## 目录现状

```text
rebuild/
  config/settings.rkt       # 读取源码 config/settings.rktd（只读，无写回）
  messages/
    core.rkt                # make-i18n / tr / fallback / format
    catalogs.rkt
  keymap/
    parse.rkt               # 按键文本 -> core key token，显示格式化
    core.rkt                # settings + keymap modules -> 有效 keymap + 冲突校验
    host.rkt                # core keymap -> 现有 host command tables
    plugin.rkt              # 有效 keymap -> 插件 named-command command tables
    help.rkt                # 有效 keymap + messages -> help 文档
  plugins/
    manifests.rkt           # 可选插件 manifest；按 settings 过滤
  app/
    assemble.rkt            # settings -> messages / keymap / help / plugins bundle
```

## 实施步骤

- [x] 源码配置目录 `edit-tui/config/` + `settings.rktd`
- [x] messages catalog 与 `en` / `zh-CN` 文本迁移
- [x] `config/keymap/<feature>.rktd` 声明式配置（按键 + 多语言 help 同文件）
- [x] keymap 解析 / 有效 keymap 构建 / help 自动生成（含测试）
- [x] 当前 app 的 `C-x s` 临时切换 filetree 根到源码 config 目录
- [x] 插件 manifest registry + 按 settings 过滤插件
- [x] rebuild 装配函数：产出有效 keymap / 生成 help / messages / 插件列表 bundle
- [x] `edit.rkt` 入口接入 rebuild 装配（settings 过滤插件 + 生成 help）
- [x] core host 命令按键由 config/keymap/core 驱动（含实际行为测试）
- [x] layout / filetree / resources / docs / completion / bilingual 插件命令接入 named-command + 有效 keymap
- [x] layout resize mode keymap + mode-command 支持
- [x] program 携带 messages runtime；docs / filetree / resources / completion / bilingual / core workflow / input / layout / surface / action 提示与固定文案全部走 i18n catalog（无内联 fallback 文案）
- [x] 清理旧静态 help/keymap/文案兼容回退路径：删除 `core.help.lines` 静态 help、旧插件内置命令表与无 i18n 文案回退；核心/插件操作函数要求显式 `caps`
- [x] M-l 翻译插件按语言包整理：`lang/racket/bilingual/data/<target-language>.rktd` + `language-pack` registry；settings `translation.target-language` 选择翻译器（支持 locale 前缀，以及按 Unicode 文字体系识别：任意中文字符 -> 中文语言族，再匹配已注册语言包），镜像 pair 记录 translator-id，插件回调 / job 不再写死单一词典
