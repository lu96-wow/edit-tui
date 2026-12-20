#lang racket

;;; edit-tui/config/doc/text.rkt —— docs 面板固定文本（纯数据）

(provide docs-buffer-name
         docs-empty-text
         docs-local-def-header
         docs-doc-header
         docs-loading-text
         docs-missing-local-line
         docs-missing-context-line
         docs-missing-modules-line
         docs-missing-identifier-line
         docs-env-header
         docs-env-empty
         docs-env-exists
         docs-env-missing
         docs-env-blueboxes
         docs-env-termux
         docs-env-index-hint
         docs-flash-no-identifier
         docs-flash-no-bracket-word
         docs-flash-hidden
         docs-flash-no-history
         docs-flash-first
         docs-flash-last
         docs-flash-no-lock
         docs-flash-locked
         docs-flash-unlocked
         docs-job-fail-prefix
         docs-job-fail-invalid
         docs-query-failed-text)

(define docs-buffer-name "*docs*")
(define docs-empty-text "No docs yet")
(define docs-local-def-header "── 本地定义 ──")
(define docs-doc-header "── 文档 ──")
(define docs-loading-text "(loading…)")
(define docs-missing-local-line "这是本地文件里的定义；没有可查询的库文档。")
(define docs-missing-context-line "无法解析当前文件的 #lang / require 上下文。")
(define docs-missing-modules-line "没有找到可查询的模块（缺少 #lang / require）。")
(define docs-missing-identifier-line "没有找到这个标识符的库文档。")
(define docs-env-header "Racket 文档目录：")
(define docs-env-empty "  （空）")
(define docs-env-exists "存在")
(define docs-env-missing "缺失")
(define docs-env-blueboxes "blueboxes.rktd：~a")
(define docs-env-termux "Termux：确认 Racket 包装了文档；C 文档需要 man + man-pages。")
(define docs-env-index-hint "若文档目录存在但索引缺失：raco setup --doc-index --pkgs <pkg>")
(define docs-flash-no-identifier "docs: no identifier")
(define docs-flash-no-bracket-word "docs: no bracket word")
(define docs-flash-hidden "docs: hidden")
(define docs-flash-no-history "docs: no doc history")
(define docs-flash-first "docs: first doc")
(define docs-flash-last "docs: last doc")
(define docs-flash-no-lock "docs: no doc to lock")
(define docs-flash-locked "docs: locked")
(define docs-flash-unlocked "docs: unlocked")
(define docs-job-fail-prefix "文档查询失败：")
(define docs-job-fail-invalid "文档查询失败：结果格式无效")
(define docs-query-failed-text "（查询失败）")
