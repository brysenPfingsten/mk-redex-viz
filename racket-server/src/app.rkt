#lang racket/base
(require racket/match
         racket/list
         racket/string
         web-server/servlet-env
         web-server/http
         net/url-structs
         json
         redex/reduction-semantics
         "definitions.rkt"
         (prefix-in mmk:    "reduction-relations/reduction-relations.rkt")
         (prefix-in dmitry: "reduction-relations/dmitry-and-dmitry.rkt")
         (prefix-in dfs:    "reduction-relations/dfs.rkt")
         "encode.rkt"
         "transpiler.rkt"
         "syntax-checking.rkt")

(provide (struct-out model)
         models
         init-program
         check-program
         step-program
         encode-token
         decode-token
         dispatcher)

;; A reduction relation the client can choose.
;; step : p -> (listof (list string p)), as from apply-reduction-relation/tag-with-names
(struct model (id label step))

(define models
  (list (model "microKanren" "µKanren"       mmk:step-once)
        (model "dfs"         "DFS"           dfs:step-once)
        (model "dmitry"      "Dmitry et al." dmitry:step-once)))

(define MAX-STEPS-PER-REQUEST 500)
(define STEP-TIME-BUDGET-MS 300)
(define MAX-TOKEN-LENGTH (* 16 1024 1024))

;; encode-token : natural p -> string
;; Purpose: Serializes the frontier of a run so the client can hand it back.
(define (encode-token nqv prog)
  (let ([out (open-output-string)])
    (write (list nqv prog) out)
    (get-output-string out)))

;; decode-token : string -> (values natural p)
(define (decode-token str)
  (unless (and (string? str) (<= (string-length str) MAX-TOKEN-LENGTH))
    (error "Invalid token"))
  (define datum
    (parameterize ([read-accept-reader #f]
                   [read-accept-lang #f]
                   [read-accept-compiled #f])
      (with-handlers ([exn:fail:read? (λ (_) (error "Invalid token"))])
        (define in (open-input-string str))
        (begin0 (read in)
                (unless (eof-object? (read in)) (error "Invalid token"))))))
  (match datum
    [(list (? exact-nonnegative-integer? nqv) prog) #:when (redex-match? L p prog)
     (values nqv prog)]
    [_ (error "Invalid token")]))

;; error->jsexpr : exn -> jsexpr
;; Purpose: The error message, with the [start, end) character range of the
;;          offending source when the error carries a location in the program.
(define (error->jsexpr e)
  (define locs (if (exn:srclocs? e) ((exn:srclocs-accessor e) e) '()))
  (define loc
    (findf (λ (l) (and (srcloc? l) (eq? (srcloc-source l) 'program)
                       (srcloc-position l) (srcloc-span l)))
           locs))
  (define msg (regexp-replace #px"^program:\\d+:\\d+: " (exn-message e) ""))
  (if loc
      (let ([start (sub1 (srcloc-position loc))])
        (hasheq 'error msg 'start start 'end (+ start (max 1 (srcloc-span loc)))))
      (hasheq 'error msg)))

;; check-program : string -> jsexpr
;; Purpose: Reports the first problem with a program, if any, without running it.
(define (check-program text)
  (with-handlers ([exn:fail? (λ (e) (hash-set (error->jsexpr e) 'ok #f))])
    (check-syntax-capture-error text)
    (define-values (prog _) (parse-program text))
    (check-well-formed prog)
    (hasheq 'ok #t)))

;; init-program : string -> jsexpr
;; Purpose: Parses and checks a miniKanren program and returns its initial
;;          tree, the tagged source for the editor, and a token to step from.
(define (init-program text)
  (check-syntax-capture-error text)
  (define-values (prog html) (parse-program text))
  (check-well-formed prog)
  (define nqv (num-query-vars prog))
  (hasheq 'html html
          'queryVars (query-var-names prog)
          'tree ((make-encoder nqv) (car prog))
          'token (encode-token nqv prog)))

;; step-program : string string natural -> jsexpr
;; Purpose: Takes up to `count` steps from the token's program with the given
;;          model, stopping early when the run finishes or the time budget is
;;          spent. Each step is sent as patches against the previous tree.
(define (step-program token id count)
  (define-values (nqv prog0) (decode-token token))
  (define step-once
    (match (findf (λ (m) (equal? (model-id m) id)) models)
      [(model _ _ step) step]
      [#f (error (format "Unknown model: ~a" id))]))
  (define encode (make-encoder nqv))
  (define deadline (+ (current-inexact-milliseconds) STEP-TIME-BUDGET-MS))
  (let loop ([prog prog0]
             [tree (encode (car prog0))]
             [remaining (max 1 (min count MAX-STEPS-PER-REQUEST))]
             [steps '()])
    (define (finish done?)
      (hasheq 'steps (reverse steps)
              'done done?
              'token (encode-token nqv prog)))
    (cond
      [(or (zero? remaining) (> (current-inexact-milliseconds) deadline)) (finish #f)]
      [else
       (match (step-once prog)
         ['() (finish #t)]
         [(cons (list rule prog^) _)
          (define tree^ (encode (car prog^)))
          (define patches (for/list ([p (tree-diff tree tree^)])
                            (hasheq 'path (first p) 'node (second p))))
          (loop prog^ tree^ (sub1 remaining)
                (cons (hasheq 'rule rule 'patches patches) steps))])])))

(define (json-response js #:code [code 200])
  (response/jsexpr js
                   #:code code
                   #:mime-type #"application/json; charset=utf-8"))

(define (request-json req)
  (define body (request-post-data/raw req))
  (or (and body (bytes->jsexpr body)) (hasheq)))

;; dispatcher : request -> response
(define (dispatcher req)
  (with-handlers ([exn:fail? (λ (e) (json-response (error->jsexpr e) #:code 400))])
    (define path (string-join (map path/param-path (url-path (request-uri req))) "/"))
    (match (list (request-method req) path)
      [(list #"GET" "models")
       (json-response (for/list ([m models]) (hasheq 'id (model-id m) 'label (model-label m))))]
      [(list #"POST" "init")
       (define body (request-json req))
       (json-response (init-program (hash-ref body 'text)))]
      [(list #"POST" "check")
       (json-response (check-program (hash-ref (request-json req) 'text)))]
      [(list #"POST" "step")
       (define body (request-json req))
       (json-response (step-program (hash-ref body 'token)
                                    (hash-ref body 'model "microKanren")
                                    (hash-ref body 'count 1)))]
      [_ (json-response (hasheq 'error "Not found") #:code 404)])))

(module+ main
  (serve/servlet dispatcher
                 #:port 5000
                 #:servlet-regexp #rx""
                 #:listen-ip "0.0.0.0"
                 #:command-line? #t
                 #:launch-browser? #f))
