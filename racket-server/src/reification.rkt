#lang racket/base
;; Reifies a state's query variables the way miniKanren's run* prints them.
(require racket/match
         racket/list
         redex/reduction-semantics
         (only-in "definitions.rkt" unify)
         "terms.rkt")

(provide reify
         reified->jsexpr
         walk*
         (struct-out reified))

;; value  : term, with rvar structs in place of fresh logic variables
;; diseqs : (listof (listof (list term term))), one inner list per =/= constraint
(struct reified (value diseqs) #:transparent)

(define (lvar? t) (exact-nonnegative-integer? t))

(define (walk t sub)
  (if (lvar? t)
      (match (assv t sub)
        [(list _ v) (walk v sub)]
        [#f t])
      t))

(define (walk* t sub)
  (define v (walk t sub))
  (if (model-pair? v)
      (list (walk* (car v) sub) ': (walk* (caddr v) sub))
      v))

;; Logic variables of a (walked) term, left to right, without duplicates.
(define (term-vars t [acc '()])
  (cond
    [(lvar? t) (if (memv t acc) acc (append acc (list t)))]
    [(model-pair? t) (term-vars (caddr t) (term-vars (car t) acc))]
    [else acc]))

;; Replace logic variables by the reified names in `names` (an assv list).
(define (rename t names)
  (cond
    [(lvar? t) (rvar (cdr (assv t names)))]
    [(model-pair? t) (list (rename (car t) names) ': (rename (caddr t) names))]
    [else t]))

;; The bindings `unify` would add to `sub` to make t1 and t2 equal:
;;   'never  if they can never be equal (the constraint is satisfied for good),
;;   '()     if they are already equal (the constraint is violated),
;;   a list of (var term) pairs otherwise.
(define (diseq-extension t1 t2 sub)
  (define sub^ (term (unify ,(walk t1 sub) ,(walk t2 sub) ,sub)))
  (if (not sub^)
      'never
      (take sub^ (- (length sub^) (length sub)))))

;; reify : sub dis natural -> reified
;; n is the number of query variables (logic variables 0 .. n-1). Disequalities
;; that can never be violated, or that mention variables outside the answer,
;; are dropped, as are constraints subsumed by others.
(define (reify sub dis n)
  (define query (if (= n 1)
                    (walk* 0 sub)
                    (for/foldr ([acc 'empty]) ([i (in-range n)])
                      (list (walk* i sub) ': acc))))
  (define vars (term-vars query))
  (define names (for/list ([v vars] [i (in-naturals)]) (cons v i)))

  (define constraints
    (for*/list ([d dis]
                [ext (in-value (diseq-extension (car d) (cadr d) sub))]
                #:unless (eq? ext 'never)
                #:unless (null? ext)
                [pairs (in-value (for/list ([p ext])
                                   (list (walk* (car p) sub) (walk* (cadr p) sub))))]
                #:when (for/and ([p pairs])
                         (for/and ([v (term-vars (cadr p) (term-vars (car p)))])
                           (memv v vars))))
      (sort-pairs (for/list ([p pairs]) (list (rename (car p) names) (rename (cadr p) names))))))

  (reified (rename query names) (remove-subsumed (remove-duplicates constraints))))

;; Order the pairs within a constraint deterministically.
(define (sort-pairs pairs)
  (sort pairs string<? #:key (λ (p) (format "~s" p)) #:cache-keys? #t))

;; Drop any constraint that is a strict superset of another (it is implied).
(define (remove-subsumed cs)
  (for/list ([c cs]
             #:unless (for/or ([c2 cs])
                        (and (not (equal? c c2))
                             (for/and ([p c2]) (member p c)))))
    c))

(define (reified->jsexpr r)
  (hasheq 'value (term->jsexpr (reified-value r))
          'diseqs (for/list ([c (reified-diseqs r)])
                    (for/list ([p c])
                      (list (term->jsexpr (car p)) (term->jsexpr (cadr p)))))))
