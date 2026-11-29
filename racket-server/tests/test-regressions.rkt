#lang racket
;; Regression tests for bugs found during the 2026 cleanup.
(require rackunit
         redex/reduction-semantics
         "../src/definitions.rkt"
         "../src/judgment-forms.rkt"
         "../src/transpiler.rkt"
         (prefix-in mmk: "../src/reduction-relations/reduction-relations.rkt")
         (prefix-in dfs: "../src/reduction-relations/dfs.rkt"))

(provide REGRESSIONS)

;; Run a step function until it stops (or `fuel` runs out); return the final program.
(define (run-to-end step-once prog [fuel 500])
  (let loop ([p prog] [n fuel])
    (match (step-once p)
      ['() p]
      [(cons (list _ p^) _) (if (zero? n) (error 'run-to-end "out of fuel") (loop p^ (sub1 n)))])))

(define (answers prog) ; count answers in the final answer stream
  (let loop ([e (car prog)])
    (match e
      [`((⊤ ,_) + ,rest) (add1 (loop rest))]
      [`(⊤ ,_) 1]
      [_ 0])))

(define-test-suite REGRESSIONS
  (test-case "occurs check follows bindings through the substitution"
    (check-false (term (unify 0 (1 : empty) ((1 (0 : empty))))))
    (check-false (term (unify 0 (1 : empty) ((2 (0 : empty)) (1 (2 : empty))))))
    (check-false (term (unify 0 (0 : empty) ())))
    (check-true  (term (occurs? 0 (1 : empty) ((1 (0 : empty))))))
    (check-false (term (occurs? 0 (1 : empty) ((1 (nat 5))))))
    (check-equal? (term (unify 0 (1 : empty) ((1 (nat 5)))))
                  (term ((0 (1 : empty)) (1 (nat 5))))))

  (test-case "x = (y) ∧ y = (x) has no answers"
    (define-values (p _)
      (parse-prog '((run* (q) (fresh (x y) (== x (list y)) (== y (list x)))))))
    (check-equal? (answers (run-to-end mmk:step-once p)) 0)
    (check-equal? (answers (run-to-end dfs:step-once p)) 0))

  (test-case "succeed and fail parse, are well-formed, and reduce"
    (define-values (p html)
      (parse-prog '((run* (q) (conde [fail] [(== q 1)] [succeed fail])))))
    (check-true (judgment-holds (closed-program? ,p)))
    (check-regexp-match #rx"\\[fail\\]" html)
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

  (test-case "first conjunct is not double-indented"
    (define-values (_ html) (parse-prog '((run* (q) (fresh (a) (== a 1) (== q a))))))
    (define plain (regexp-replace* #rx"\\[\\[/?[a-z0-9]+\\]\\]" html ""))
    (check-regexp-match #rx"\n  \\(== a 1\\)\n  \\(== q a\\)" plain)))

(module+ test
  (require rackunit/text-ui)
  (run-tests REGRESSIONS))
