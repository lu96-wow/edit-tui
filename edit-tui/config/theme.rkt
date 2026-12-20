#lang racket

;;; edit-tui/config/theme.rkt —— 默认主题聚合入口（纯）
;;;
;;; 具体配色拆在 config/theme/*.rkt（基础/边框/chrome/语法/同词/括号/overlay）
;;; 以及各功能分支 config/<feature>/theme.rkt；这里只做纯数据聚合。
;;; 不 require tui、不在 require 时安装。
;;; 安装由 host/render.rkt 的 install-theme! 完成。

(require "theme/base.rkt"
         "theme/frame.rkt"
         "theme/chrome.rkt"
         "theme/syntax.rkt"
         "theme/word-color.rkt"
         "theme/bracket.rkt"
         "theme/overlay.rkt"
         "filetree/theme.rkt"
         "completion/theme.rkt"
         "doc/theme.rkt"
         "resources/theme.rkt"
         "bilingual/theme.rkt")

(provide base-theme
         frame-theme
         chrome-theme
         syntax-theme
         word-color-theme
         bracket-theme
         overlay-theme
         default-theme
         filetree-theme
         completion-theme
         docs-theme
         resources-theme
         bilingual-theme)

;; 扁平表：交给 host 安装（插件自己的 face 由程序装配时叠加 program-theme）。
(define default-theme
  (append base-theme frame-theme chrome-theme
          syntax-theme word-color-theme
          bracket-theme overlay-theme))
