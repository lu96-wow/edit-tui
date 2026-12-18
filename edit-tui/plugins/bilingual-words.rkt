#lang racket

;;; edit-tui/plugins/bilingual-words.rkt —— 从 completion 词表收集待翻译词（纯）

(require racket/string
         "../api/query.rkt"
         (only-in "../api/lang/racket.rkt"
                  make-completion-context
                  completion-local-pool completion-required-pool
                  workspace-doc
                  tokenize-line empty-lex-state token-kind token-start token-end))

(provide bilingual-word-candidates
         bilingual-lines-with-words
         valid-word?)

(define (valid-word? s)
  (and (string? s)
       (> (string-length s) 1)
       (not (string-prefix? s "#%"))
       (not (regexp-match? #rx"\\s" s))
       (for/or ([c (in-string s)]) (char-alphabetic? c))))

(define (distinct-strings ss)
  (define seen (make-hash))
  (reverse
   (for/fold ([acc '()]) ([s (in-list ss)])
     (cond
       [(hash-ref seen s #f) acc]
       [else (hash-set! seen s #t) (cons s acc)]))))

(define (bilingual-lines-with-words lines words)
  (define word-set
    (for/hash ([w (in-list words)]) (values w #t)))
  (define (line-has-word? line)
    (define-values (_state tokens) (tokenize-line empty-lex-state line))
    (for/or ([tok (in-list tokens)]
             #:when (eq? (token-kind tok) 'symbol))
      (hash-has-key? word-set
                     (substring line (token-start tok) (token-end tok)))))
  (for/list ([line (in-list lines)] [i (in-naturals)]
             #:when (line-has-word? line))
    i))

(define (bilingual-word-candidates world did)
  (define doc (q-doc world did))
  (define r (q-resource-for-doc world did))
  (define path (and r (resource-path r)))
  (define ws (q-workspace world))
  (cond
    [(or (not doc) (not r) (not (eq? (resource-mode r) 'racket)))
     '()]
    [else
     (define text (q-doc-text world did))
     (define open (if (and ws (workspace-doc ws did)) (hash) (open-texts->hash (q-open-texts world))))
     (define ctx
       (with-handlers ([exn:fail? (lambda (_) #f)])
         (make-completion-context path text
                                  #:open open
                                  #:workspace ws
                                  #:id did)))
     (cond
       [(not ctx) '()]
       [else
        (distinct-strings
         (filter valid-word?
                 (append (completion-local-pool ctx)
                         (completion-required-pool ctx))))])]))
