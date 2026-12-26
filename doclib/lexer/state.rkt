#lang racket/base

(require "../../common/interfaces.rkt"
         "../../common/interval-map.rkt"
         "../../common/path-util.rkt"
         "../doc-lang.rkt"
         "../lazy-cache.rkt"
         "../textbuffer/text-port.rkt"
         "lexy.rkt"
         "scan.rkt"
         "snapshot.rkt"
         "token-tree.rkt"
         "tree-query.rkt"
         racket/contract
         racket/match
         racket/path)

;; `LexerState` groups the flat snapshot, language policy, and a lazy
;; body-forest cache. Documents keep one LexerState instead of separate caches
;; for snapshot, language, and forest.
(struct reader-analysis (tokens details) #:transparent)
(struct/contract LexerState
  ([snapshot LexerSnapshot?]
   [language-policy Language-Policy?]
   [body-forest-cache (lazy-cache-of Token-Forest?)]
   [reader-token-cache (lazy-cache-of (or/c #f reader-analysis?))])
  #:transparent)

(define/contract (build-lexer-snapshot text [uri #f])
  (->* (string?) ((or/c #f string?)) LexerSnapshot?)
  (define token-span-vector (text->lexer-token-spans text))
  (LexerSnapshot text token-span-vector))

(define (lexer-state-body-mode state)
  (Language-Policy-body-mode (LexerState-language-policy state)))

(define (forest-range-for-language-policy policy spans)
  (define total (vector-length spans))
  (define body-start-idx (Language-Policy-body-start-idx policy))
  (cond
    [(eq? 'non-sexp (Language-Policy-body-mode policy))
     (values 0 body-start-idx)]
    [else
     (values (if (and (< body-start-idx total)
                      (span-at spans body-start-idx))
                 body-start-idx
                 0)
             total)]))

(define (build-token-forest-for-language-policy policy spans)
  (define-values (start end)
    (forest-range-for-language-policy policy spans))
  (parse-token-forest spans start end))

;; Build a token forest from token spans. Uses language policy to decide what
;; portion of the spans to parse: for non-sexp languages only the prefix is
;; parsed; for sexp languages, the body starting at body-start-idx is parsed.
(define (build-snapshot-token-forest text uri spans)
  (define policy (lexer-language-policy text spans uri))
  (build-token-forest-for-language-policy policy spans))

(define (build-lexer-state text uri)
  (define snapshot (build-lexer-snapshot text uri))
  (define policy (lexer-language-policy (LexerSnapshot-text snapshot)
                                        (LexerSnapshot-tokens snapshot)
                                        uri))
  (LexerState snapshot policy (make-lazy-cache) (make-lazy-cache)))

(define (lookup-reader module name)
  (with-handlers ([exn:missing-module? (lambda (_) #f)])
    (dynamic-require module name (lambda () #f))))

(define (lexy-span-reader)
  (or (lookup-reader 'lexy/shrubbery 'read-lexy-token-spans)
      (lookup-reader 'lexy/lexpr 'read-lexpr-token-spans)))

(define token-types
  (for/hasheq ([type (in-list *semantic-token-types*)])
    (values (SemanticTokenType-v type) type)))

(define token-modifiers
  (for/hasheq ([mod (in-list *semantic-token-modifiers*)])
    (values (SemanticTokenModifier-v mod) mod)))

(define (reader-spans->tokens read-spans text start)
  (define body (substring text start))
  (define details (make-interval-map))
  (for/fold ([out '()] [previous-end 0] #:result (reader-analysis (reverse out) details))
            ([span (in-list (read-spans body))])
    (match-define (list* from to kind tail) span)
    (unless (and (exact-nonnegative-integer? from) (exact-nonnegative-integer? to)
                 (<= previous-end from) (< from to) (<= to (string-length body)))
      (error 'reader-spans->tokens "invalid reader token range"))
    (define mods
      (match tail
        [(cons (? hash? info) mods)
         (define rel (hash-ref info 'local-definition #f))
         (interval-map-set! details (+ start from) (+ start to)
                            (if rel (hash-set info 'local-definition
                                              (CharRange (+ start (car rel)) (+ start (cdr rel)))) info))
         mods]
        [_ tail]))
    (define token
      (SemanticToken (+ start from) (+ start to)
                     (hash-ref token-types (if (eq? kind 'symbol) 'variable kind))
                     (for/list ([m (in-list mods)]) (hash-ref token-modifiers m))))
    (values (cons token out) to)))

;; Resolve an explicit relative reader at the document, exactly as Racket
;; does. A reader that doesn't publish tokens keeps the usual trace fallback.
(define (custom-reader-tokens text start uri)
  (with-handlers ([exn:fail? (lambda (_) #f)])
    (define dir (and uri (file-uri? uri) (path-only (uri->path uri))))
    (parameterize ([current-directory (or dir (current-directory))]
                   [current-load-relative-directory dir])
      (define info (read-language (open-input-string text) (lambda () #f)))
      (define reader (and info (info 'racket-langserver:semantic-token-spans #f)))
      (and reader (reader-spans->tokens reader text start)))))

;; The optional Lexy experiment identifies the Closer surface forms in
;; native shrubbery and supplies the same role help as the Lexpr reader.
(define (closer-role-analysis text start)
  (define reader (lookup-reader 'lexy/experiments/closer-steps/native-roles 'native-step-token-spans))
  (and reader
       (with-handlers ([exn:fail:read? (lambda (_) #f)])
         (reader-spans->tokens (lambda (body) (reader (open-input-text body))) text start))))

(define (lexy-dialect-tokens text start dialect)
  (define reader (lookup-reader 'lexy/lexpr 'read-lexpr-token-spans))
  (and reader (reader-spans->tokens (lambda (s) (dialect-spans reader s dialect)) text start)))

(define (lexer-state-reader-analysis state uri)
  (define policy (LexerState-language-policy state))
  (define lang (Language-Policy-policy-language policy))
  (and (memq lang '(lexy lexy/closer closer/meanings unrecognized-language))
       (call-with-lazy-cache!
        (LexerState-reader-token-cache state)
        (lambda ()
          (define snapshot (LexerState-snapshot state))
          (define text (LexerSnapshot-text snapshot))
          (match (parse-language-header snapshot)
            [(or (HashLang-Header _ _ _) (Missing-Header)) #:when (eq? lang 'lexy)
             (define range (Language-Policy-header-range policy))
             (define reader (lexy-span-reader))
             (and reader (reader-spans->tokens reader text (if range (CharRange-end range) 0)))]
            [(HashLangReader-Header _ range _)
             (or (custom-reader-tokens text (CharRange-end range) uri)
                 (and uri (equal? (uri->suffix uri) "lxy")
                      (lexy-dialect-tokens text (CharRange-end range) 'term)))]
            ;; A Closer language says what an editor shows of it through its
            ;; own reader. An older Lexy gives no answer and gets this
            ;; server's walker, as before.
            [(HashLang-Header chain range _) #:when (eq? lang 'lexy/closer)
             (define own (custom-reader-tokens text (CharRange-end range) uri))
             (if (and own (pair? (reader-analysis-tokens own)))
                 own
                 (lexy-dialect-tokens text (CharRange-end range)
                                      (if (member "lexy/closer/requirements" chain) 'requirements 'closer)))]
            [(HashLang-Header '("closer/meanings") range _)
             (closer-role-analysis text (CharRange-end range))]
            ;; A language this server has no policy for may still describe
            ;; itself, as a `#lang reader` module can.
            [(HashLang-Header _ range _) #:when (eq? lang 'unrecognized-language)
             (custom-reader-tokens text (CharRange-end range) uri)]
            [_ #f])))))

(define (lexer-state-reader-tokens state uri)
  (define analysis (lexer-state-reader-analysis state uri))
  (and analysis (reader-analysis-tokens analysis)))

(define (lexer-state-reader-details state uri pos)
  (define analysis (lexer-state-reader-analysis state uri))
  (if analysis
      (interval-map-ref/bounds (reader-analysis-details analysis) pos #f)
      (values #f #f #f)))

(define (lexer-state-body-forest state)
  (call-with-lazy-cache!
    (LexerState-body-forest-cache state)
    (lambda ()
      (build-token-forest-for-language-policy
        (LexerState-language-policy state)
        (LexerSnapshot-tokens (LexerState-snapshot state))))))

(define/contract (lexer-state-token-at state pos)
  (-> LexerState? exact-nonnegative-integer? (or/c LexerEntry? #f))
  (lexer-snapshot-token-at (LexerState-snapshot state) pos))

(define/contract (lexer-state-symbol-at state pos)
  (-> LexerState? exact-nonnegative-integer? (or/c LexerEntry? #f))
  (lexer-snapshot-symbol-at (LexerState-snapshot state) pos))

(define (lexer-state-structural-forest state)
  (and (not (eq? 'non-sexp (lexer-state-body-mode state)))
       (lexer-state-body-forest state)))

(define/contract (lexer-state-containing-open-paren state pos)
  (-> LexerState? exact-nonnegative-integer? (or/c exact-nonnegative-integer? #f))
  (define maybe-forest (lexer-state-structural-forest state))
  (and maybe-forest
       (let ([enclosing-list
              (token-forest-deepest-enclosing-list maybe-forest pos)])
         (and enclosing-list
              (LexerTokenSpan-start
                (Token-List-open-span enclosing-list))))))

(define/contract (lexer-state-form-head-at state pos)
  (-> LexerState? exact-nonnegative-integer? (or/c LexerTokenSpan? #f))
  (define maybe-forest (lexer-state-structural-forest state))
  (and maybe-forest
       (token-forest-form-head maybe-forest pos)))

(define/contract (lexer-state-sexp-comment-spans state)
  (-> LexerState? (listof CharRange?))
  (define maybe-forest (lexer-state-structural-forest state))
  (if maybe-forest
      (token-forest-sexp-comment-spans maybe-forest)
      '()))

(provide (struct-out LexerState)
         build-lexer-snapshot
         build-lexer-state
         build-snapshot-token-forest
         lexer-state-body-mode
         lexer-state-reader-tokens
         lexer-state-reader-details
         lexer-state-body-forest
         lexer-state-token-at
         lexer-state-symbol-at
         lexer-state-containing-open-paren
         lexer-state-form-head-at
         lexer-state-sexp-comment-spans)
