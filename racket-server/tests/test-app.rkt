#lang racket
(require rackunit
         json
         "../src/app.rkt"
         "../src/encode.rkt"
         "../src/transpiler.rkt"
         (only-in "test-regressions.rkt" SHADOWING-PROGRAMS))

(provide APP)

(define APPENDO #<<EOF
(defrel (appendo l s out)
  (conde
    [(== l '()) (== s out)]
    [(fresh (a d res)
       (== l (cons a d))
       (== out (cons a res))
       (appendo d s res))]))

(run* (q r) (appendo q r '(a b)))
EOF
  )

(define PROGRAMS
  (list APPENDO
        "(run* (q) (conde [(== q 1)] [(=/= q 2) (== q 2)] [fail] [succeed]))"
        "(run* (q) (fresh (x y) (== x (list y)) (== y (list x))))"
        "(run* (q) (conde [(== q -1/2)] [(== q 2.5e10)] [(== q 1+2i)] [(== q 123456789012345678901234567890)]))"))

;; apply-patch : jsexpr (listof natural) jsexpr -> jsexpr
(define (apply-patch tree path node)
  (match path
    ['() node]
    [(cons i rest)
     (hash-update tree 'children
                  (λ (cs) (list-set cs i (apply-patch (list-ref cs i) rest node))))]))

;; Round-trip through JSON so the comparison sees what the client sees.
(define (wire js) (string->jsexpr (jsexpr->string js)))

(define FISH "(defrel (same x y) (== x y))\n(run* (q) (conde [(same q 'cat)] [(same q 'dog)] [(== q 'fish)]))")

;; final-tree : string string -> jsexpr
;; Purpose: The tree a program ends with under a model, rebuilt from patches.
(define (final-tree text model)
  (define init (wire (init-program text)))
  (let loop ([tree (hash-ref init 'tree)] [token (hash-ref init 'token)])
    (define r (wire (step-program token model 500)))
    (define tree^ (for*/fold ([t tree]) ([s (hash-ref r 'steps)] [p (hash-ref s 'patches)])
                    (apply-patch t (hash-ref p 'path) (hash-ref p 'node))))
    (if (hash-ref r 'done) tree^ (loop tree^ (hash-ref r 'token)))))

;; stream-types : jsexpr -> (listof string)
(define (stream-types t)
  (cons (hash-ref t 'type)
        (match (hash-ref t 'children '())
          [(cons c _) (stream-types c)]
          ['() '()])))

;; tree-nodes : jsexpr -> (listof jsexpr)
(define (tree-nodes t)
  (cons t (append-map tree-nodes (hash-ref t 'children '()))))

(define-test-suite APP
  (test-case "search-tree disjunctions and conjunctions carry their source goal's id"
    (for* ([m models] [src (cons FISH PROGRAMS)])
      (define init (wire (init-program src)))
      (define seen
        (let loop ([token (hash-ref init 'token)] [acc '()])
          (define r (wire (step-program token (model-id m) 500)))
          (define nodes (for*/list ([s (hash-ref r 'steps)] [p (hash-ref s 'patches)]
                                    [n (tree-nodes (hash-ref p 'node))]
                                    #:when (member (hash-ref n 'type) '("<-+" "+->" "Conjunction")))
                          n))
          (if (hash-ref r 'done) (append nodes acc) (loop (hash-ref r 'token) (append nodes acc)))))
      (check-false (null? seen) (format "~a: no tree nodes seen" (model-id m)))
      (for ([n seen])
        (check-regexp-match #rx"^[cd][0-9]+$" (hash-ref n 'id "") (format "~a ~a" (model-id m) (hash-ref n 'type))))))

  (test-case "programs that reuse a variable name step to the end through the API"
    (for* ([m models] [case SHADOWING-PROGRAMS])
      (check-not-exn (λ () (final-tree (car case) (model-id m))) (format "~a: ~a" (model-id m) (car case)))))

  (test-case "numbers are sent as Racket prints them"
    (define t (final-tree "(run* (q) (== q '(-1/2 2.5 1+2i 123456789012345678901234567890)))" "microKanren"))
    (define items (hash-ref (hash-ref (hash-ref (hash-ref t 'state) 'answer) 'value) 'items))
    (check-equal? (map (λ (i) (hash-ref i 'v)) items) '("-1/2" "2.5" "1+2i" "123456789012345678901234567890")))

  (test-case "every model ends a finished run with one Answer node per answer"
    (for ([m models])
      (check-equal? (stream-types (final-tree FISH (model-id m))) '("Answer" "Answer" "Answer") (model-id m))
      (check-equal? (stream-types (final-tree "(run* (q) (== q 1))" (model-id m))) '("Answer") (model-id m))))

  (test-case "check reports the location of a problem as a character range"
    (check-equal? (check-program "(run* (q) (== q 1))") (hasheq 'ok #t))
    (define unclosed (check-program "(run* (q) (== q 1)"))
    (check-equal? (list (hash-ref unclosed 'start) (hash-ref unclosed 'end)) '(0 1))
    (define arity (check-program "(run* (q)\n  (== q))"))
    (check-equal? (list (hash-ref arity 'start) (hash-ref arity 'end)) '(12 18))
    (check-regexp-match #rx"^==: " (hash-ref arity 'error))
    (define unbound (check-program "(defrel (f x) (== x 1))\n(run* (q) (g q))"))
    (check-equal? (list (hash-ref unbound 'start) (hash-ref unbound 'end)) '(35 36))
    (define no-run (check-program "(defrel (f x) (== x 1))"))
    (check-false (hash-ref no-run 'ok))
    (check-false (hash-has-key? no-run 'start)))

  (test-case "check counts characters, not bytes"
    (define r (check-program "(run* (q) (== q 'λ) (== q))"))
    (check-equal? (list (hash-ref r 'start) (hash-ref r 'end)) '(20 26)))

  (test-case "init returns the tagged source, query variables, tree and token"
    (define r (init-program "(run* (q) (== q 'cat))"))
    (check-regexp-match #rx"\\[\\[u1\\]\\]\\(== q 'cat\\)" (hash-ref r 'html))
    (check-equal? (hash-ref r 'queryVars) '("q"))
    (check-equal? (hash-ref (hash-ref r 'tree) 'type) "Fresh")
    (check-equal? (hash-ref (hash-ref r 'tree) 'binds) '((0 "q")))
    (define-values (nqv prog) (decode-token (hash-ref r 'token)))
    (check-equal? nqv 1))

  (test-case "init rejects syntax errors and ill-formed programs"
    (check-exn exn:fail? (λ () (init-program "(run* (q) (== q))")))
    (check-exn exn:fail? (λ () (init-program "(run* (q) (== q unbound))"))))

  (test-case "patches rebuild every intermediate tree, for every model"
    (for* ([text PROGRAMS] [m models])
      (define init (init-program text))
      (define-values (nqv _) (decode-token (hash-ref init 'token)))
      (let loop ([token (hash-ref init 'token)] [tree (wire (hash-ref init 'tree))] [n 0])
        (define r (step-program token (model-id m) 7))
        (define-values (_ prog) (decode-token (hash-ref r 'token)))
        (define tree^
          (for*/fold ([t tree]) ([s (hash-ref r 'steps)] [p (hash-ref s 'patches)])
            (apply-patch t (hash-ref p 'path) (wire (hash-ref p 'node)))))
        (check-equal? tree^ (wire ((make-encoder nqv) (car prog)))
                      (format "~a after ~a steps" (model-id m) n))
        (define n^ (+ n (length (hash-ref r 'steps))))
        (when (and (not (hash-ref r 'done)) (< n^ 400))
          (loop (hash-ref r 'token) tree^ n^)))))

  (test-case "a finished run reports done with no further steps"
    (define init (init-program "(run* (q) (== q 1))"))
    (define r (step-program (hash-ref init 'token) "microKanren" 100))
    (check-true (hash-ref r 'done))
    (define again (step-program (hash-ref r 'token) "microKanren" 1))
    (check-true (hash-ref again 'done))
    (check-equal? (hash-ref again 'steps) '()))

  (test-case "each step is a rule name and patches"
    (define init (init-program "(run* (q) (== q 1))"))
    (define r (step-program (hash-ref init 'token) "microKanren" 1))
    (check-equal? (length (hash-ref r 'steps)) 1)
    (check-equal? (hash-ref (first (hash-ref r 'steps)) 'rule) "Substitute Fresh Variables")
    (check-false (hash-ref r 'done)))

  (test-case "bad tokens and models are rejected"
    (check-exn #rx"Invalid token" (λ () (decode-token "(1 2 3")))
    (check-exn #rx"Invalid token" (λ () (decode-token "#reader racket/base 1")))
    (check-exn #rx"Invalid token" (λ () (decode-token "(1 (not a program))")))
    (check-exn #rx"Invalid token" (λ () (decode-token "(1 ()) extra")))
    (define init (init-program "(run* (q) (== q 1))"))
    (check-exn #rx"Unknown model" (λ () (step-program (hash-ref init 'token) "nope" 1)))))

(module+ test
  (require rackunit/text-ui)
  (run-tests APP))
