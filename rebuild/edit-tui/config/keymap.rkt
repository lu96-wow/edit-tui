#lang racket

;;; rebuild/edit-tui/config/keymap.rkt —— 纯 key -> host command descriptor 表

(require (except-in racket/list range)
         "../core/api.rkt")

(provide navigation-command-table
         editor-base-command-table
         global-base-command-table
         input-command-table
         placement-command-table
         host-command-table-for-scope)

(define (entry desc) (list (cons #f desc)))

(define (table-of bindings)
  ;; bindings : (listof (list keys desc ...))? 这里直接给 (cons seq desc)
  (for/fold ([t command-table-empty]) ([b (in-list bindings)])
    (command-table-add t (car b) (entry (cdr b)))))

(define (k name . mods) (apply key name mods))
(define (seq . ks) ks)

(define (nav dir extend?) (list 'move dir extend?))

(define navigation-command-table
  (table-of
   (list
    (cons (seq (k 'left)) (nav 'left #f))
    (cons (seq (k 'right)) (nav 'right #f))
    (cons (seq (k 'up)) (nav 'up #f))
    (cons (seq (k 'down)) (nav 'down #f))
    (cons (seq (k 'home)) (nav 'home #f))
    (cons (seq (k 'end)) (nav 'end #f))
    (cons (seq (k 'left 'shift)) (nav 'left #t))
    (cons (seq (k 'right 'shift)) (nav 'right #t))
    (cons (seq (k 'up 'shift)) (nav 'up #t))
    (cons (seq (k 'down 'shift)) (nav 'down #t))
    (cons (seq (k 'home 'shift)) (nav 'home #t))
    (cons (seq (k 'end 'shift)) (nav 'end #t))
    (cons (seq (k 'a 'ctrl)) (nav 'home #f))
    (cons (seq (k 'f 'ctrl)) (nav 'right #f))
    (cons (seq (k 'pageup)) (list 'scroll 'page-up))
    (cons (seq (k 'pagedown)) (list 'scroll 'page-down)))))

(define editor-extra-bindings
  (list
   (cons (seq (k 'backspace)) (list 'delete 'backspace))
   (cons (seq (k 'delete)) (list 'delete 'delete))
   (cons (seq (k 'enter)) (list 'insert "\n"))
   (cons (seq (k 'tab)) (list 'insert "  "))
   (cons (seq (k 'k 'ctrl)) (list 'kill-line))
   (cons (seq (k 'x 'ctrl) (k 'f)) (list 'find-open))
   (cons (seq (k 'x 'ctrl) (k 'n)) (list 'toggle-line-numbers))
   (cons (seq (k 'x 'ctrl) (k 'c) (k 'f)) (list 'replace-open 'full))
   (cons (seq (k 'x 'ctrl) (k 'c) (k 's)) (list 'replace-open 'substring))
   (cons (seq (k 'left 'ctrl)) (list 'find-prev))
   (cons (seq (k 'right 'ctrl)) (list 'find-next))
   (cons (seq (k 'z 'ctrl)) (list 'undo))
   (cons (seq (k 'y 'ctrl)) (list 'redo))))

(define editor-base-command-table
  (for/fold ([t navigation-command-table])
            ([b (in-list editor-extra-bindings)])
    (command-table-add t (car b) (entry (cdr b)))))

(define global-base-command-table
  (table-of
   (append
    (list
     (cons (seq (k 's 'ctrl)) (list 'save))
     (cons (seq (k 'q 'ctrl) (k 'q)) (list 'quit #f))
     (cons (seq (k 'q 'ctrl) (k 's)) (list 'quit #t))
     (cons (seq (k 'e 'ctrl)) (list 'toggle-errors))
     (cons (seq (k 'E 'alt)) (list 'clear-errors))
     (cons (seq (k 'x 'ctrl) (k 'h)) (list 'help)))
    (for/list ([i (in-range 10)])
      (cons (seq (k (string->symbol (number->string i)) 'alt))
            (list 'switch-area i))))))

(define input-command-table
  (table-of
   (list
    (cons (seq (k 'enter)) (list 'input-enter))
    (cons (seq (k 'escape)) (list 'input-cancel))
    (cons (seq (k 'g 'ctrl)) (list 'input-cancel))
    (cons (seq (k 'backspace)) (list 'input-backspace))
    (cons (seq (k 'delete)) (list 'input-delete))
    (cons (seq (k 'left)) (list 'input-left))
    (cons (seq (k 'right)) (list 'input-right))
    (cons (seq (k 'home)) (list 'input-home))
    (cons (seq (k 'end)) (list 'input-end))
    (cons (seq (k 'a 'ctrl)) (list 'input-home))
    (cons (seq (k 'h 'ctrl)) (list 'input-home))
    (cons (seq (k 'e 'ctrl)) (list 'input-end))
    (cons (seq (k 't 'ctrl)) (list 'input-end))
    (cons (seq (k 'b 'ctrl)) (list 'input-left))
    (cons (seq (k 'f 'ctrl)) (list 'input-right)))))

(define placement-command-table
  (table-of
   (list
    (cons (seq (k 'enter)) (list 'placement-enter))
    (cons (seq (k 'escape)) (list 'placement-cancel))
    (cons (seq (k 'left)) (list 'placement-focus 'left))
    (cons (seq (k 'right)) (list 'placement-focus 'right))
    (cons (seq (k 'up)) (list 'placement-focus 'up))
    (cons (seq (k 'down)) (list 'placement-focus 'down)))))

(define (host-command-table-for-scope scope)
  (case scope
    [(global) global-base-command-table]
    [(editor) editor-base-command-table]
    [(filetree resources docs errors) navigation-command-table]
    [else command-table-empty]))

