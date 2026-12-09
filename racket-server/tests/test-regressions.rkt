#lang racket
(require rackunit
         redex/reduction-semantics
         "../src/definitions.rkt"
         "../src/judgment-forms.rkt"
         "../src/transpiler.rkt"
         "../src/reification.rkt"
         (only-in "test-reification.rkt" reified->sexp)
         (prefix-in mmk: "../src/reduction-relations/reduction-relations.rkt")
         (prefix-in dfs: "../src/reduction-relations/dfs.rkt")
         (prefix-in dmitry: "../src/reduction-relations/dmitry-and-dmitry.rkt"))

(provide REGRESSIONS SHADOWING-PROGRAMS)

;; Run a step function until it stops (or `fuel` runs out); return the final program.
(define (run-to-end step-once prog [fuel 500])
  (let loop ([p prog] [n fuel])
    (match (step-once p)
      ['() p]
      [(cons (list _ p^) _) (if (zero? n) (error 'run-to-end "out of fuel") (loop p^ (sub1 n)))])))

(define (answers prog)
  (let loop ([e (car prog)])
    (match e
      [`((⊤ ,_) + ,rest) (add1 (loop rest))]
      [`(⊤ ,_) 1]
      [_ 0])))

;; The query variable's value in every answer of a finished program, sorted.
(define (walk* t s)
  (match (term (walk ,t ,s))
    [`(,a : ,d) `(,(walk* a s) : ,(walk* d s))]
    [t t]))
(define (answer-values prog)
  (sort (map ~s (let loop ([e (car prog)])
                  (match e
                    [`((⊤ (state ,s ,_ ...)) + ,rest) (cons (walk* 0 s) (loop rest))]
                    [`(⊤ (state ,s ,_ ...)) (list (walk* 0 s))]
                    [_ '()])))
        string<?))

(define AGREEMENT-PROGRAMS
  '(((defrel (appendo l s out)
       (conde [(== l '()) (== s out)]
              [(fresh (a d res) (== l (cons a d)) (== out (cons a res)) (appendo d s res))]))
     (run* (q) (fresh (x y) (== q (cons x y)) (appendo x y '(a b c)))))
    ((run* (q) (conde [(== q 1)] [(== q 2)] [(=/= q 3) (== q 3)] [(=/= q 3) (== q 4)])))
    ((run* (q) (fresh (x y) (== x (list y)) (== y (list x)))))
    ((run* (q) (conde [fail] [succeed (== q 'ok)])))))

;; Programs where a fresh variable reuses a name already in scope, each with
;; the answers hosted-minikanren gives. `∃` once failed to bind its variables
;; during substitution, so these crashed or silently lost answers.
(define SHADOWING-PROGRAMS
  '(("(run* (r) (fresh (x y z) (conde [(== y x) (fresh (x) (== z x))] [(fresh (x) (== y x)) (== z x)]) (== `(,y ,z) r)))"
     ((_.0 _.1) (_.0 _.1)))
    ("(run* (q) (fresh (q) (== q 1)))"
     (_.0))
    ("(run* (q) (fresh (x) (fresh (x) (== x 1)) (== q x)))"
     (_.0))
    ("(run* (q) (fresh (x) (== q x) (fresh (x) (=/= x q) (== x 1))))"
     ((_.0 (=/= ((_.0 1))))))
    ("(defrel (f x) (fresh (x) (== x 1)))\n(run* (q) (f q))"
     (_.0))
    ("(defrel (f x y) (fresh (x) (== x 1) (== y 2)))\n(run* (q) (fresh (a b) (f a b) (== q (list a b))))"
     ((_.0 2)))))

;; reified-answers : p -> (listof s-expression)
;; Purpose: A finished program's answers, reified as run* prints them.
(define (reified-answers prog n)
  (let loop ([e (car prog)])
    (match e
      [`((⊤ (state ,s ,d ,_ ...)) + ,rest) (cons (reified->sexp (reify s d n)) (loop rest))]
      [`(⊤ (state ,s ,d ,_ ...)) (list (reified->sexp (reify s d n)))]
      [_ '()])))

;; steps-of: (p -> (listof (list string p))) p -> (listof p)
;; Purpose: Every program a run passes through, including the first.
(define (steps-of step-once prog [fuel 5000])
  (let loop ([p prog] [n fuel] [acc '()])
    (match (step-once p)
      [(cons (list _ p^) _) #:when (> n 0) (loop p^ (sub1 n) (cons p acc))]
      [_ (reverse (cons p acc))])))

(define-test-suite REGRESSIONS
  (test-case "every step of every relation keeps the program well-formed"
    (for* ([src AGREEMENT-PROGRAMS]
           [step-once (list mmk:step-once dfs:step-once dmitry:step-once)])
      (define-values (p _) (parse-prog src))
      (for ([q (steps-of step-once p)])
        (check-true (judgment-holds (closed-program? ,q)) (~s q)))))

  (test-case "µKanren, DFS and dmitry relations find the same answers"
    (for ([src AGREEMENT-PROGRAMS])
      (define-values (p _) (parse-prog src))
      (define expected (answer-values (run-to-end mmk:step-once p 5000)))
      (check-equal? (answer-values (run-to-end dfs:step-once p 5000)) expected (~s src))
      (check-equal? (answer-values (run-to-end dmitry:step-once p 5000)) expected (~s src))))

  (test-case "a fresh variable or relation parameter can reuse a name in scope"
    (for* ([case SHADOWING-PROGRAMS]
           [step-once (list mmk:step-once dfs:step-once)])
      (match-define (list src expected) case)
      (define-values (p _) (parse-program src))
      (define steps (steps-of step-once p))
      (for ([q steps])
        (check-true (judgment-holds (closed-program? ,q)) (~s q)))
      (check-equal? (reified-answers (last steps) 1) expected src)))

  (test-case "occurs check follows bindings through the substitution"
    (check-false (term (unify 0 (1 : empty) ((1 (0 : empty))))))
    (check-false (term (unify 0 (1 : empty) ((2 (0 : empty)) (1 (2 : empty))))))
    (check-false (term (unify 0 (0 : empty) ())))
    (check-true  (term (occurs? 0 (1 : empty) ((1 (0 : empty))))))
    (check-false (term (occurs? 0 (1 : empty) ((1 (num 5))))))
    (check-equal? (term (unify 0 (1 : empty) ((1 (num 5)))))
                  (term ((0 (1 : empty)) (1 (num 5))))))

  (test-case "x = (y) ∧ y = (x) has no answers"
    (define-values (p _)
      (parse-prog '((run* (q) (fresh (x y) (== x (list y)) (== y (list x)))))))
    (check-equal? (answers (run-to-end mmk:step-once p)) 0)
    (check-equal? (answers (run-to-end dfs:step-once p)) 0))

  (test-case "succeed and fail parse, are well-formed, and reduce"
    (define-values (p html)
      (parse-prog '((run* (q) (conde [fail] [(== q 1)] [succeed fail])))))
    (check-true (judgment-holds (closed-program? ,p)))
    (check-regexp-match #rx"fail" html)
    (check-regexp-match #rx"succeed" html)
    (check-equal? (answers (run-to-end mmk:step-once p)) 1)
    (check-equal? (answers (run-to-end dfs:step-once p)) 1))

  (test-case "empty goal bodies are treated as succeed"
    (define-values (p _) (parse-prog '((run* (q) (fresh (x))))))
    (check-true (judgment-holds (closed-program? ,p)))
    (check-equal? (answers (run-to-end mmk:step-once p)) 1))

  (test-case "missing run gives a readable error"
    (check-exn #rx"must contain a run" (λ () (parse-prog '((defrel (f x) (== x 1)))))))

  (test-case "non-program forms give a readable error"
    (check-exn #rx"Expected a defrel, run, or run\\*" (λ () (parse-prog '((foo) (run* (q) succeed))))))

  (test-case "string literals keep their quotes in the tagged program"
    (define-values (_ html) (parse-prog '((run* (q) (== q "hi")))))
    (check-regexp-match #rx"\\(== q \"hi\"\\)" html))

  (test-case "the tagged program is the source text, comments and layout included"
    (define src "#| header |#\n(defrel (f x)\n  (conde\n    [(== x `(1 . ,x))] ; quasi\n    [(== x (cons 2 '()))]))\n\n(run 1 (q)\n     (f q))\n")
    (define-values (_ html) (parse-program src))
    (check-equal? (regexp-replace* #rx"\\[\\[/?[a-z0-9]+\\]\\]" html "") src)
    (check-regexp-match #rx"\\[\\[d[0-9]+\\]\\]\\(conde" html)
    (check-regexp-match #rx"\\[\\[r[0-9]+\\]\\]\\(f q\\)\\[\\[/r[0-9]+\\]\\]" html))

  (test-case "Windows line endings are normalized"
    (define-values (_ html) (parse-program "(run* (q)\r\n  (== q 1))"))
    (check-equal? html "[[f0]](run* (q)\n  [[u1]](== q 1)[[/u1]])[[/f0]]")))

(module+ test
  (require rackunit/text-ui)
  (run-tests REGRESSIONS))
