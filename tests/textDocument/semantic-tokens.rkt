#lang racket/base

(module+ test
  (require rackunit
           "../../common/interfaces.rkt"
           "../../common/json-util.rkt"
           "../json-dsl.rkt"
           "with-document.rkt")

  (define uri "file:///semantic-tokens-test.rkt")
  (define failing-code "#lang racket/base\n#; (define ignored 1)\n(define x\n")

  (test-case "semantic tokens retain current lexer comments through unsuccessful analysis"
    (with-document uri failing-code
      (lambda (lsp)
        (check-equal?
          (lsp-result! lsp "textDocument/semanticTokens/full" uri (hasheq) 1.0)
          (json {#:data '(1 0 21 5 0)}))

        (define range-params
          (json {#:range (->jsexpr (Range (Pos 0 0) (Pos 3 0)))}))
        (check-equal?
          (lsp-result! lsp "textDocument/semanticTokens/range" uri range-params)
          (json {#:data '(1 0 21 5 0)}))

        (change! lsp uri "#lang racket/base\n(define x 1)\nx\n" 1)
        (client-wait-notification lsp)

        (for ([method (in-list '("textDocument/semanticTokens/full"
                                 "textDocument/semanticTokens/range"))])
          (check-true (pair? (hash-ref (lsp-result! lsp method uri range-params) 'data))))))))

(module+ test
  (when (with-handlers ([exn:missing-module? (lambda (_) #f)])
          (dynamic-require 'lexy/shrubbery 'read-lexy-token-spans (lambda () #f)))
    (test-case "Lexy distinguishes form heads, callees and ordinary names"
      (define uri "file:///demo.lxy")
      (with-document uri "#lang lexy\nfun record(x) :\n  println(x)\n"
        (lambda (lsp)
          (check-equal?
            (lsp-result! lsp "textDocument/semanticTokens/full" uri)
            (json {#:data '(1 0 3 7 0 0 4 6 1 0 0 7 1 0 0
                            1 2 7 1 0 0 8 1 0 0)}))))))

  ;; Lexy is an optional language package. Exercise its actual reader when
  ;; present, through the same request handlers and edit path as an editor.
  (when (with-handlers ([exn:missing-module? (lambda (_) #f)])
          (dynamic-require 'lexy/lexpr 'read-lexpr-token-spans (lambda () #f)))
    (test-case "Lexy full and range tokens survive failed expansion and edits"
      (define uri "file:///time.lxy")
      (define full "textDocument/semanticTokens/full")
      (define range "textDocument/semanticTokens/range")
      (with-document uri "#lang lexy\nprintln {It took @(after - before) seconds}\n"
        (lambda (lsp)
          ;; Five fields per token: delta line, delta column, length, type,
          ;; modifiers. The escape marker and the infix operator are distinct.
          (check-equal? (lsp-result! lsp full uri)
                        (json {#:data '(1 0 7 0 0 0 9 8 2 0 0 8 1 6 0
                                        0 2 5 0 0 0 6 1 6 0 0 2 6 0 0
                                        0 7 8 2 0)}))
          (check-equal? (lsp-result! lsp range uri
                                     (json {#:range (->jsexpr (Range (Pos 1 19) (Pos 1 33)))}))
                        (json {#:data '(1 19 5 0 0 0 6 1 6 0 0 2 6 0 0)}))
          ;; CRLF consumes two buffer characters; 😀 occupies two UTF-16
          ;; units. The unmatched parenthesis represents an in-progress edit.
          (change! lsp uri "#lang lexy\r\n{😀 @(x + 2" 1)
          (client-wait-notification lsp)
          (check-equal? (lsp-result! lsp full uri)
                        (json {#:data '(1 1 3 2 0 0 3 1 6 0 0 2 1 0 0
                                        0 2 1 6 0 0 2 1 3 0)}))
          ;; A range inside a commented multiline unit includes only the
          ;; requested line. The blank line has no zero-length token.
          (change! lsp uri "#lang lexy\nx #;{a\n\nb} y" 2)
          (client-wait-notification lsp)
          (check-equal? (lsp-result! lsp range uri
                                     (json {#:range (->jsexpr (Range (Pos 2 0) (Pos 3 2)))}))
                        (json {#:data '(3 0 2 5 0)}))
          ;; A language change invalidates the reader cache.
          (change! lsp uri "#lang racket/base\n#;ignored\n(" 3)
          (client-wait-notification lsp)
          (check-equal? (lsp-result! lsp full uri)
                        (json {#:data '(1 0 9 5 0)})))))))

(module+ test
  ;; A language this server has no policy for describes itself through its
  ;; reader: the same hook a `#lang reader` module has. Grid rules is such a
  ;; language, in the optional Lexy checkout.
  (when (with-handlers ([exn:fail? (lambda (_) #f)])
          (collection-file-path "editor.rkt" "lexy" "experiments" "grid-rules"))
    (test-case "An unrecognized #lang supplies its own tokens, hovers and definitions"
      (define uri "file:///fill.lxy")
      (define text (string-append "#lang lexy/experiments/grid-rules\ncell a a\ncell b b\n\n"
                                  "rule fill :\n  a\n  to\n  b\n\nboard :\n  a a\n"))
      (with-document uri text
        (lambda (lsp)
          ;; keyword 7, comment 5, type 8, function 1; the last number marks a declaration.
          (check-equal? (lsp-result! lsp "textDocument/semanticTokens/full" uri)
                        (json {#:data '(1 0 4 7 0 0 5 1 5 1 0 2 1 5 0
                                        1 0 4 7 0 0 5 1 8 1 0 2 1 8 0
                                        2 0 4 7 0 0 5 4 1 1
                                        1 2 1 5 0 1 2 2 7 0 1 2 1 8 0
                                        2 0 5 7 0 1 2 1 5 0 0 2 1 5 0)}))
          (define (at line character) (hasheq 'position (hasheq 'line line 'character character)))
          (check-regexp-match #rx"The cell `b`, written `b`"
                              (hash-ref (lsp-result! lsp "textDocument/hover" uri (at 7 2)) 'contents))
          (check-regexp-match #rx"It fires 4 times on the 4 boards that can be reached"
                              (hash-ref (lsp-result! lsp "textDocument/hover" uri (at 4 6)) 'contents))
          (check-equal? (hash-ref (hash-ref (lsp-result! lsp "textDocument/definition" uri (at 7 2)) 'range) 'start)
                        (hasheq 'line 2 'character 5))
          ;; A file being typed keeps its colours while it is not a model.
          (change! lsp uri (string-append text "  a\n") 1)
          (client-wait-notification lsp)
          (check-equal? (length (hash-ref (lsp-result! lsp "textDocument/semanticTokens/full" uri) 'data)) 75))))))

(module+ test
  (require racket/port "../../doclib/lexer/lexy.rkt")
  (define lexy-reader
    (with-handlers ([exn:missing-module? (lambda (_) #f)])
      (dynamic-require 'lexy/lexpr 'read-lexpr-token-spans (lambda () #f))))
  (when lexy-reader
    (test-case "Only the Closer declaration head goes to the reader rule"
      (define text "recipe put [recipe Item] as put-item @\r\n  recipe @recipe\r\n")
      (define (resolvers dialect)
        (for/list ([s (dialect-spans lexy-reader text dialect)]
                   #:when (and (pair? (cdddr s)) (hash? (cadddr s))
                               (hash-ref (cadddr s) 'definition #f)))
          (hash-ref (cadddr s) 'definition)))
      (check-equal? (resolvers 'term) '())
      (check-equal? (resolvers 'requirements) '())
      (define targets (resolvers 'closer))
      (check-equal? (length targets) 1)
      (define loc ((car targets)))
      (define source (collection-file-path "reader.rkt" "lexy" "closer" "lang"))
      (check-equal? (srcloc-source loc) source)
      (define line (list-ref (call-with-input-file source port->lines) (sub1 (srcloc-line loc))))
      (check-true (regexp-match? #rx"^ *[[][(]#%line [(]~and kw recipe[)]" line))
      (check-equal? (substring line (srcloc-column loc) (+ (srcloc-column loc) (srcloc-span loc))) "recipe"))
    ;; Do not expand an optional Closer project just to test lexical scope.
    (test-case "Closer recipes keep same-spelling parameters local after an edit"
      (for ([name '("user" "person")])
        (define text (string-append "recipe first [user Person] as one @\n  add @user\n\n"
                                    "recipe next [" name " Person] as two @\n  add @" name "\n"))
        (define spans (dialect-spans lexy-reader text 'closer))
        (check-equal?
         (for/list ([s spans] #:when (and (pair? (cdddr s)) (hash? (cadddr s))
                                         (hash-ref (cadddr s) 'local-definition #f)))
           (define to (hash-ref (cadddr s) 'local-definition))
           (list (substring text (car s) (cadr s)) (car to) (substring text (car to) (cdr to))))
         (list (list "user" 14 "user")
               (list name (add1 (car (cadr (regexp-match-positions* #rx"\\[" text)))) name)))))))
