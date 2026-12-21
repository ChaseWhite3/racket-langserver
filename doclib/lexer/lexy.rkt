#lang racket/base
;; Lexy supplies located Lexprs, even when the requested Closer pack
;; cannot expand yet. Only connect bindings introduced by these forms.
(require racket/list racket/match syntax/parse syntax/srcloc)
(provide dialect-spans)

;; A declaration keyword such as recipe is consumed before macro expansion.
;; On F12, read (never evaluate) the installed reader's actual syntax-parse
;; clauses. Ignore comments, datum-literals and unrelated uses of the word.
(define (declaration-location word)
  (define source (collection-file-path "reader.rkt" "lexy" "closer" "lang"))
  (call-with-input-file source
    (lambda (in)
      (port-count-lines! in)
      (read-line in 'any) ; skip #lang
      (for/or ([form (in-port (lambda (p) (read-syntax source p)) in)])
        (syntax-parse form
          #:datum-literals (define declaration syntax-parse)
          [(define (declaration _) (syntax-parse _ entry ...))
           (for/or ([clause (attribute entry)])
             (syntax-parse clause
               [(((~datum #%line) ((~datum ~and) _ key:id) arg ...) . _)
                #:when (and (eq? word (syntax-e #'key))
                            ;; The plain kind declaration has one operand.
                            (or (not (eq? word 'kind)) (= 1 (length (attribute arg)))))
                (build-source-location #'key)]
               [_ #f]))]
          [_ #f])))))

(define (dialect-spans read-spans text dialect)
  (define requirements? (eq? dialect 'requirements))
  (define closer? (memq dialect '(closer requirements)))
  (define (lexical name head next)
    (cond [(eqv? next #\() 'function]
          [(and (eq? head #t) (memq name '(fun def import export match))) 'keyword]
          [(and closer? (memq name '(verb kind relation recipe as said only open needs leaves
                                          requires makes ends of is when reads source shall about version
                                          observe ask from on and states starts does))) 'keyword]
          [else 'symbol]))
  (define lines '())
  ;; Use syntax positions for identity until the reader has converted its
  ;; line-counted offsets back to the document's original CRLF offsets.
  (define spans
    (read-spans text #:classify-identifier lexical
                #:classify-line (lambda (line _) (set! lines (cons line lines)))))
  (define annotations (make-hasheqv))
  (define globals (make-hash))
  (define (parts t) (or (syntax->list t) '()))
  (define (tag t)
    (define xs (parts t))
    (and (pair? xs) (syntax-e (car xs))))
  (define (mark! t type . info)
    (when (identifier? t) (hash-set! annotations (syntax-position t) (cons type info))))
  (define (declare! env t type)
    (when (identifier? t)
      (define name (syntax-e t))
      ;; A homonym is never resolved by hash-table insertion order.
      (hash-set! env name (and (not (hash-has-key? env name)) t))
      (mark! t type 'definition)))
  (define (use! env t type)
    (when (identifier? t)
      (define dest (hash-ref env (syntax-e t) #f))
      (if dest (mark! t type (hasheq 'target (syntax-position dest))) (mark! t type))))
  (define (walk t env)
    (cond
      [(identifier? t)
       (when (hash-has-key? env (syntax-e t))
         (use! env t (if (hash-has-key? parameters (syntax-e t)) 'parameter 'variable)))]
      [else
       (define args (match (parts t) [(cons _ rest) rest] [_ '()]))
       (case (tag t)
         [(#%line)
          (match args
            [(list (app syntax-e 'def) (? identifier? name) (app syntax-e '=) rhs)
             (mark! (car args) 'keyword)
             (walk rhs env)
             (declare! env name 'variable)]
            [(list (app syntax-e 'reads) id) #:when requirements? (use! globals id 'property)]
            [(list subject (app syntax-e (or 'makes 'ends 'requires)) relation more ...)
             #:when closer?
             (walk subject env)
             (use! globals relation 'function)
             (for-each (lambda (p) (walk p env)) more)]
            [(list subject (app syntax-e 'is) kind rest ...) #:when closer?
             (walk subject env)
             (use! globals kind 'type)
             (for-each (lambda (p) (walk p env)) rest)]
            [(list (app syntax-e 'observe) a (app syntax-e 'on) b) #:when requirements?
             (for ([id (list a b)]) (use! globals id 'type))]
            [_ (for-each (lambda (p) (walk p env)) args)])]
         [(#%dot) (when (and closer? (pair? args))
                    (use! globals (car args) 'type)
                    (for ([id (cdr args)]) (mark! id 'property)))]
         [(#%fun-app)
          (when (pair? args)
            (unless (hash-has-key? annotations (syntax-position (car args)))
              (mark! (car args) 'function))
            (for-each (lambda (p) (walk p env)) (cdr args)))]
         [(#%indent #%text-esc) (for-each (lambda (p) (walk p env)) args)]
         [(#%text)
          (for* ([line args] [piece (parts line)] #:when (eq? (tag piece) '#%text-esc))
            (walk piece env))])]))
  (define parameters (make-hasheq))
  (define ordered (reverse lines))
  (for ([line ordered])
    (match (parts line)
      [(list _ (app syntax-e 'relation) app _ ...) #:when (eq? (tag app) '#%fun-app)
       (declare! globals (cadr (parts app)) 'function)]
      [(list _ (app syntax-e 'kind) name _ ...) (declare! globals name 'type)]
      [(list _ (? identifier? name) body)
       #:when (and requirements? (not (eq? (syntax-e name) 'import)) (eq? (tag body) '#%indent))
       (declare! globals name 'property)]
      [_ (void)]))
  (for ([line ordered])
    (set! parameters (make-hasheq))
    (define (parameter! t) (declare! parameters t 'parameter))
    (when (eq? dialect 'closer)
      (match (parts line)
        [(list _ head args ...)
         (define word (syntax-e head))
         (when (or (memq word '(name recipe verb relation unit scoping hypothesis))
                   (and (eq? word 'kind) (= 1 (length args))))
           (mark! head 'keyword (hasheq 'definition (lambda () (declaration-location word)))))]
        [_ (void)]))
    (match (parts line)
      [(list _ (app syntax-e 'fun) head body) #:when (eq? (tag head) '#%fun-app)
       (match (parts head)
         [(list _ fn args ...)
          (mark! fn 'function 'definition)
          (for-each parameter! args)
          (walk body (hash-copy parameters))]
         [_ (void)])]
      [(list _ (app syntax-e (or 'verb 'recipe)) header ... (app syntax-e 'as) op body)
       (mark! op 'function 'definition)
       (for ([item header] #:when (eq? (tag item) '#%line))
         (match (parts item)
           [(list _ role kinds ...)
            (parameter! role)
            (for ([kind kinds]) (use! globals kind 'type))]
           [_ (void)]))
       (walk body parameters)]
      [(list _ (app syntax-e 'relation) head _ ...) #:when (eq? (tag head) '#%fun-app)
       (for ([kind (cddr (parts head))]) (use! globals kind 'type))]
      [(list _ (app syntax-e 'import) _ after ...)
       (for ([t after] #:when (and (identifier? t) (not (memq (syntax-e t) '(only open)))))
         (mark! t 'type))]
      [_ (walk line (make-hasheq))]))
  (define offsets (make-hasheqv))
  (define crlfs (regexp-match-positions* #rx"\r\n" text))
  (define extra 0)
  (define located
    (for/list ([s spans])
      (match-define (list start end kind) s)
      (let count ()
        (when (and (pair? crlfs) (< (caar crlfs) start))
          (set! extra (add1 extra)) (set! crlfs (cdr crlfs)) (count)))
      (define pos (- (add1 start) extra))
      (hash-set! offsets pos (cons start end))
      (list* start end (hash-ref annotations pos (list kind)))))
  (for/list ([s located])
    (match s
      [(list start end type (hash-table ('target dest)))
       (list start end type (hasheq 'local-definition (hash-ref offsets dest #f)))]
      [_ s])))
