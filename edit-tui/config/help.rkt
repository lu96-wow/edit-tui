#lang racket

;;; edit-tui/config/help.rkt —— 帮助文本聚合入口（纯）
;;;
;;; 核心帮助在 config/core/help.rkt；各功能帮助文本在各功能分支
;;; config/<feature>/help.rkt；这里统一 re-export 方便外部/测试使用。

(require "core/help.rkt"
         "filetree/help.rkt"
         "completion/help.rkt"
         "doc/help.rkt"
         "resources/help.rkt"
         "bilingual/help.rkt")

(provide help-buffer-name
         help-core-lines
         help-text
         filetree-help-lines
         completion-help-lines
         docs-help-lines
         resources-help-lines
         bilingual-help-lines)
