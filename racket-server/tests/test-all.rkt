#lang racket
(require rackunit rackunit/text-ui)
(require "./test-app.rkt"
         "./test-reification.rkt"
         "./test-syntax-checking.rkt"
         "./test-zipper.rkt"
         "./test-metafunctions.rkt"
         "./test-transpiler.rkt"
         "./test-disequality.rkt"
         "./test-reduction-relations.rkt"
         "./test-regressions.rkt")

(define-test-suite ALL
  APP
  REIFICATION
  SYNTAX-CHECKER
  ZIPPER
  METAFUNCTIONS
  TRANSPILER
  DISEQUALITY
  RED
  REGRESSIONS)

;; `raco test tests/test-all.rkt` (or `racket tests/test-all.rkt`) runs everything
(module+ test
  (unless (zero? (run-tests ALL))
    (exit 1)))

(module+ main
  (exit (if (zero? (run-tests ALL)) 0 1)))
