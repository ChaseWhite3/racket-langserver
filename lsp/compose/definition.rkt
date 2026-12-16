#lang racket/base

;; textDocument/definition. A local location, or no binding, is returned
;; immediately. A module binding is resolved by `target-query`.
(require racket/contract/base racket/class racket/file racket/match
         "../../common/interfaces.rkt"
         "../../common/path-util.rkt"
         "../../common/time.rkt"
         "../../doclib/doc.rkt"
         "../../doclib/editor.rkt"
         "target.rkt"
         "../../workspace/source-store.rkt"
         "../analysis.rkt"
         "../responses.rkt"
         "../safedoc.rkt"
         "../source-controller.rkt")

;; Seconds for the entire target lookup, including deferred dispatch and queues.
(define current-definition-target-timeout (make-parameter 10.0))

(provide definition-query
         (contract-out
           [current-definition-target-timeout (parameter/c (and/c real? (>=/c 0)))]))

(define (reader-location locate)
  (with-handlers ([exn:fail? (lambda (_) #f)])
    (match (locate)
      [(srcloc (? complete-path? path) _ _ (? exact-positive-integer? offset)
               (? exact-nonnegative-integer? span))
       ;; The reader reports offsets from a line-counted Racket port.
       (define text (regexp-replace* #rx"\r\n?" (file->string path) "\n"))
       (define start (sub1 offset))
       (define end (+ start span))
       (and (<= end (string-length text))
            (let ([editor (new lsp-editor%)])
              (send editor insert text 0)
              (Location (path->uri path)
                        (Range (abs-pos->Pos editor start) (abs-pos->Pos editor end)))))]
      [_ #f])))

(define (definition-query safe-doc id uri pos)
  (define deadline (deadline-after (current-definition-target-timeout)))
  (define controller (current-source-controller))
  (define-values (view target locate)
    (with-read-safedoc safe-doc
      (lambda (sd)
        (define doc (SafeDoc-doc sd))
        (values (SafeDoc-source-view sd) (doc-definition doc uri pos)
                (doc-reader-definition-resolver doc pos)))))
  (cond
    [(and locate (reader-location locate)) => (lambda (location) (success/enc id location))]
    [(Module-Binding? target)
     (target-query id controller deadline view target "Definition"
                   (lambda (facts binding)
                     (hash-ref (Analysis-Summary-definition-ranges facts) binding #f))
                   (lambda (snapshot range)
                     (and range (Location (Source-Snapshot-uri snapshot) range))))]
    [else (success/enc id target)]))
