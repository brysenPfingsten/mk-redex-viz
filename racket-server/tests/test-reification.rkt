#lang racket
(require rackunit
         redex/reduction-semantics
         "../src/definitions.rkt"
         "../src/terms.rkt"
         "../src/reification.rkt"
         "../src/transpiler.rkt"
         (prefix-in mmk: "../src/reduction-relations/reduction-relations.rkt"))

(provide REIFICATION)

;; reified->sexp: reified -> s-expression, e.g. (_.0 (=/= ((_.0 cat))))
(define (term->sexp t)
  (match t
    [(rvar n) (string->symbol (format "_.~a" n))]
    ['empty '()]
    [(list 'sym s) (string->symbol s)]
    [(list 'nat n) n]
    [(? model-pair?) (cons (term->sexp (car t)) (term->sexp (caddr t)))]
    [_ t]))

(define (reified->sexp r)
  (define v (term->sexp (reified-value r)))
  (if (null? (reified-diseqs r))
      v
      (list v (cons '=/= (for/list ([c (reified-diseqs r)])
                           (for/list ([p c]) (map term->sexp p)))))))

;; oracle: sub dis natural -> s-expression
;; Purpose: The answer hosted-minikanren gives for the same constraints.
(define mk-ns
  (let ([ns (make-base-namespace)])
    (parameterize ([current-namespace ns]) (namespace-require 'hosted-minikanren))
    ns))

(define (var-name c) (string->symbol (format "v~a" c)))

(define (term->mk t)
  (match t
    [(? exact-nonnegative-integer?) (var-name t)]
    ['empty ''()]
    [(list 'sym s) `',(string->symbol s)]
    [(list 'nat n) n]
    [(? model-pair?) `(cons ,(term->mk (car t)) ,(term->mk (caddr t)))]
    [_ t]))

(define (all-vars t)
  (cond [(exact-nonnegative-integer? t) (list t)]
        [(model-pair? t) (append (all-vars (car t)) (all-vars (caddr t)))]
        [else '()]))

(define (oracle sub dis n)
  (define vars (remove-duplicates
                (append (range n)
                        (append-map (λ (p) (append (all-vars (car p)) (all-vars (cadr p)))) sub)
                        (append-map (λ (p) (append (all-vars (car p)) (all-vars (cadr p)))) dis))))
  (define out (if (= n 1) (var-name 0) `(list ,@(map var-name (range n)))))
  (define result
    (eval `(run* (out)
             (fresh ,(map var-name vars)
               (== out ,out)
               ,@(for/list ([p sub]) `(== ,(term->mk (car p)) ,(term->mk (cadr p))))
               ,@(for/list ([p dis]) `(=/= ,(term->mk (car p)) ,(term->mk (cadr p))))))
          mk-ns))
  (car result))

(define (normalise s)
  (match s
    [(list v (cons '=/= cs))
     (list v (cons '=/= (sort (map (λ (c) (sort c string<? #:key ~s)) cs) string<? #:key ~s)))]
    [_ s]))

;; states-of: program -> (listof (list sub dis))
;; Purpose: Every state that appears while stepping the program.
(define (states-of prog)
  (define seen (mutable-set))
  (let loop ([p prog] [fuel 400])
    (let collect ([t (car p)])
      (match t
        [(list 'state sub dis _ ...) (set-add! seen (list sub dis))]
        [(? list?) (for-each collect t)]
        [_ (void)]))
    (match (mmk:step-once p)
      [(cons (list _ p^) _) #:when (> fuel 0) (loop p^ (sub1 fuel))]
      [_ (void)]))
  (set->list seen))

(define PROGRAMS
  '(((defrel (appendo l s out)
       (conde [(== l '()) (== s out)]
              [(fresh (a d res) (== l (cons a d)) (== out (cons a res)) (appendo d s res))]))
     (run* (q r) (appendo q r '(a b c))))
    ((defrel (membero x l)
       (fresh (a d)
         (== l (cons a d))
         (conde [(== a x)] [(=/= a x) (membero x d)])))
     (run* (q) (fresh (y z) (== q (list y z)) (=/= y 'cat) (membero 'dog (list y z 'dog)))))
    ((run* (q) (fresh (x y) (=/= (cons x y) q) (== q (cons 1 y)))))
    ((run* (q) (fresh (a b) (== q `(,a . ,b)) (=/= a "str") (=/= b #t))))))

(define-test-suite REIFICATION
  (test-case "reification of hand-written states"
    (check-equal? (reified->sexp (reify '((0 (sym "cat"))) '() 1)) 'cat)
    (check-equal? (reified->sexp (reify '((0 ((sym "a") : 1))) '() 1)) '(a . _.0))
    (check-equal? (reified->sexp (reify '() '((0 (sym "cat"))) 1)) '(_.0 (=/= ((_.0 cat)))))
    (check-equal? (reified->sexp (reify '() '(((sym "cat") 0)) 1)) '(_.0 (=/= ((_.0 cat)))))
    (check-equal? (reified->sexp (reify '((1 (0 : empty))) '() 1)) '_.0)
    (check-equal? (reified->sexp (reify '((0 (1 : empty))) '() 2)) '((_.0) _.0))
    (check-equal? (reified->sexp (reify '((0 (nat 1)) (1 #t)) '() 2)) '(1 #t))
    (check-equal? (reified->sexp (reify '((0 ("hi" : (#f : empty)))) '() 1)) '("hi" #f))
    (check-equal? (reified->sexp (reify '() '((5 (sym "bear"))) 1)) '_.0)
    (check-equal? (reified->sexp (reify '((0 (sym "cat"))) '((0 (sym "dog"))) 1)) 'cat))

  (test-case "agrees with hosted-minikanren on every state of several programs"
    (for* ([src PROGRAMS]
           [p (in-value (let-values ([(p _) (parse-prog src)]) p))]
           [n (in-value (length (cadr (car (car p)))))]
           [st (states-of p)])
      (match-define (list sub dis) st)
      (check-equal? (normalise (reified->sexp (reify sub dis n)))
                    (normalise (oracle sub dis n))
                    (format "sub=~s dis=~s" sub dis))))

  (test-case "JSON encoding keeps improper tails"
    (check-equal? (reified->jsexpr (reify '((0 ((sym "a") : 1))) '() 1))
                  (hasheq 'value (hasheq 'k "list"
                                         'items (list (hasheq 'k "sym" 'v "a"))
                                         'tail (hasheq 'k "rvar" 'v 0))
                          'diseqs '()))))

(module+ test
  (require rackunit/text-ui)
  (run-tests REIFICATION))
