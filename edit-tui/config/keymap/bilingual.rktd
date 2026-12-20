(keymap
  (feature . bilingual)
  (plugin . bilingual)
  (groups
    ((id . bilingual.basic)
     (order . 10)
     (title (en . "Bilingual") (zh-CN . "双语"))
     (commands
       ((command . bilingual/toggle)
        (scope . global)
        (keys "M-l")
        (help (en . "Open / focus / close Racket buffer mirror") (zh-CN . "打开 / 聚焦 / 关闭 Racket buffer 的 mirror")))
       ((command . bilingual/full-translate)
        (scope . global)
        (keys "C-x t")
        (help (en . "Retranslate current bilingual pair") (zh-CN . "手动全量翻译当前 bilingual pair")))
     ))
  ))
)
