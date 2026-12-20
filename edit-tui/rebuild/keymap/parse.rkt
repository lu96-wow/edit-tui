#lang racket

;;; edit-tui/rebuild/keymap/parse.rkt —— 声明式按键文本 -> key token 序列
;;;
;;; 语法：空格分隔序列，如 "C-x f"；支持 C- / M- / S- 修饰；
;;; 绑定支持多个等价序列列表。这里只做纯解析与格式化。

(require racket/string
         (only-in "../../core/api.rkt" key key->string))

(provide parse-key-token
         parse-key-sequence
         parse-key-spec
         key-sequence->string
         key-spec->help-string
         key-sequence-key)

(define named-names
  '((enter . enter)
    (tab . tab)
    (escape . escape)
    (esc . escape)
    (space . space)
    (backspace . backspace)
    (delete . delete)
    (up . up)
    (down . down)
    (left . left)
    (right . right)
    (home . home)
    (end . end)
    (pageup . pageup)
    (pagedown . pagedown)
    (insert . insert)
    (backtab . backtab)))

(define (mod-symbol part)
  (define p (string-downcase part))
  (cond
    [(member p '("c" "ctrl" "control")) 'ctrl]
    [(member p '("m" "alt" "meta")) 'alt]
    [(member p '("s" "shift")) 'shift]
    [else #f]))

(define (name->symbol name)
  (define lower (string-downcase name))
  (define named (assq (string->symbol lower) named-names))
  (if named (cdr named) (string->symbol name)))

(define (parse-key-token token)
  (define parts (string-split token "-" #:trim? #f))
  (cond
    [(or (null? parts) (ormap (lambda (p) (string=? p "")) parts)) #f]
    [else
     (define mods (map mod-symbol (drop-right parts 1)))
     (define name-part (last parts))
     (cond
       [(ormap not mods) #f]
       [else
        (with-handlers ([exn:fail? (lambda (_) #f)])
          (apply key (name->symbol name-part) mods))])]))

(define (parse-key-sequence text)
  (cond
    [(not (string? text)) #f]
    [else
     (define toks (string-split (string-trim text)))
     (cond
       [(null? toks) #f]
       [else
        (define parsed (map parse-key-token toks))
        (and (andmap (lambda (x) x) parsed) parsed)])]))

;; value: 字符串 / 字符串列表 / #f / '() -> (values sequences warnings)
(define (parse-key-spec spec)
  (cond
    [(not spec) (values '() '())]
    [(string? spec)
     (define seq (parse-key-sequence spec))
     (if seq
         (values (list seq) '())
         (values '() (list (format "非法按键序列：~s" spec))))]
    [(list? spec)
     (for/fold ([seqs '()] [ws '()])
               ([s (in-list spec)])
       (define seq (parse-key-sequence s))
       (if seq
           (values (append seqs (list seq)) ws)
           (values seqs (append ws (list (format "非法按键序列：~s" s))))))]
    [else (values '() (list (format "按键配置必须是字符串或字符串列表：~s" spec)))]))

(define (key-sequence->string seq)
  (string-join (map key->string seq) " "))

;; 用于同 scope 冲突检测的规范字符串。
(define (key-sequence-key seq)
  (string-join (map key->string seq) "\u0000"))

(define (key-spec->help-string seqs)
  (string-join (map key-sequence->string seqs) " / "))
