# tools

## gen-translation-table.rkt

生成 / 回填 edit-tui 双语语言包（`edit-tui/lang/racket/bilingual/data/*.rktd`）的待填翻译数据表。

### 1. 从已有语言包生成新语言待填表

```sh
racket tools/gen-translation-table.rkt \
  --from-pack edit-tui/lang/racket/bilingual/data/zh-CN.rktd \
  --out /tmp/pending-ja.rktd
```

生成两张 hash（一行为符号、一行为关键字），值是 `#f`，按 EN 排序。

### 2. 扫描源码，只生成现有语言包缺失的条目

```sh
racket tools/gen-translation-table.rkt \
  --sources edit-tui/lang \
  --exclude-pack edit-tui/lang/racket/bilingual/data/zh-CN.rktd \
  --out /tmp/pending-missing.rktd
```

`--sources` 可重复，接受文件或目录，递归扫描 `.rkt/.rktl/.rktd/.scrbl/.ss`（跳过 `compiled/`）。

### 3. 填完后回填成语言包

待填表里把 `#f` 换成目标语言文字（symbol / keyword 或字符串）：

```rktd
#hash(
  (define . 定义)
  (lambda . "函数")
)
```

然后生成语言包（目标语言 -> English 两行 hash）：

```sh
racket tools/gen-translation-table.rkt \
  --apply /tmp/pending-ja.rktd \
  --out edit-tui/lang/racket/bilingual/data/ja-JP.rktd
```

可加 `--from-pack <base.rktd>` 保留已有语言包条目再做合并覆盖。
