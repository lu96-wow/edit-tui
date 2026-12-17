#lang racket

;;; rebuild/edit-tui/config/help.rkt —— 默认帮助文本（纯数据）

(provide help-text help-buffer-name)

(define help-buffer-name "*help*")
(define help-text
  (string-join
   '("edit-tui help"
     ""
     "Editing"
     "  typing            insert text"
     "  Enter / Tab       newline / two spaces"
     "  Backspace/Delete  delete"
     "  C-k               kill line"
     "  C-z / C-y         undo / redo"
     "  arrows/Home/End   move"
     "  Shift+arrows      extend selection"
     "  PageUp/PageDown   page"
     ""
     "Layout"
     "  C-w arrows        split"
     "  C-w d             close pane"
     "  C-x arrows        focus neighbor"
     "  C-w c             resize mode (arrows, C-b/Esc exit)"
     "  C-x ] / C-x [     next / previous tab"
     "  M-0..M-9          switch editor area"
     ""
     "Files"
     "  C-s               save"
     "  C-q q / C-q s     quit without / with session"
     "  C-x h             open help")
   "\n"))
