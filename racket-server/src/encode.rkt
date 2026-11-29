#lang racket/base
(require racket/match
         racket/list
         "terms.rkt"
         "reification.rkt")

(provide make-encoder
         tree-diff
         num-query-vars
         query-var-names)

;; make-encoder : natural -> (e -> jsexpr)
;; Purpose: Encodes search trees as JSON for n query variables. Results are
;;          memoized on subterm identity, so re-encoding a tree that shares
;;          structure with an already encoded one only visits the new parts.
(define (make-encoder n)
  (define trees (make-weak-hasheq))
  (define states (make-weak-hasheq))

  (define (state->json σ)
    (hash-ref! states σ
               (λ ()
                 (match-define (list 'state sub dis c trail o) σ)
                 (hasheq 'id o
                         'sub (for/list ([b sub])
                                (list (term->jsexpr (car b)) (term->jsexpr (cadr b))))
                         'dis (for/list ([d dis])
                                (list (term->jsexpr (car d)) (term->jsexpr (cadr d))))
                         'trail (for/list ([u trail])
                                  (match-define (list l '=? r id) u)
                                  (hasheq 'id id 'left (term->jsexpr l) 'right (term->jsexpr r)))
                         'answer (reified->jsexpr (reify sub dis n))))))

  (define (with-state node σ)
    (define node^ (hash-set node 'state (state->json σ)))
    (match* (node σ)
      [((hash-table ('type "Fresh")) (list 'state _ _ c _ _))
       (hash-set node^ 'binds (for/list ([v (in-list (hash-ref node 'vars))] [i (in-naturals c)])
                                (list i v)))]
      [(_ _) node^]))

  (define (encode e)
    (hash-ref! trees e (λ () (encode* e))))

  (define (encode* e)
    (match e
      ['() (hasheq 'type "Empty")]
      [(list (list '⊤ σ) '+ '()) (with-state (hasheq 'type "Answer") σ)]
      [(list (list '⊤ σ) '+ s) (with-state (hasheq 'type "Answer" 'children (list (encode s))) σ)]
      [(list '∂ s maybe-σ) (hash-set* (encode s) 'partial #t 'hasAnswer (and maybe-σ #t))]
      [(list 'proceed (list goal σ))
       (with-state (hasheq 'type "Proceed" 'goal (goal->json goal)) σ)]
      [(list 'delay s) (hasheq 'type "Delay" 'children (list (encode s)))]
      [(list s1 '<-+ s2) (hasheq 'type "<-+" 'children (list (encode s1) (encode s2)))]
      [(list s1 '+-> s2) (hasheq 'type "+->" 'children (list (encode s1) (encode s2)))]
      [(list s '× g) (hasheq 'type "Conjunction" 'children (list (encode s) (goal->json g)))]
      [(list g (and σ (list 'state _ ...))) (with-state (goal->json g) σ)]))

  encode)

;; goal->json : g -> jsexpr
(define (goal->json g)
  (match g
    ['⊤ (hasheq 'type "Succeed")]
    ['⊥ (hasheq 'type "Fail")]
    [(list t1 '=? t2 o) (hasheq 'type "Unify" 'id o 'left (term->jsexpr t1) 'right (term->jsexpr t2))]
    [(list t1 '!= t2 o) (hasheq 'type "Disequality" 'id o 'left (term->jsexpr t1) 'right (term->jsexpr t2))]
    [(list g1 '∨ g2 o) (hasheq 'type "Goal-Disj" 'id o 'children (list (goal->json g1) (goal->json g2)))]
    [(list g1 '∧ g2 o) (hasheq 'type "Goal-Conj" 'id o 'children (list (goal->json g1) (goal->json g2)))]
    [(list '∃ xs g o) (hasheq 'type "Fresh" 'id o
                              'vars (map extract-name xs)
                              'children (list (goal->json g)))]
    [(list r ts ... o) (hasheq 'type "Rel-Call" 'id o
                               'rel (extract-name r)
                               'args (map term->jsexpr ts))]))

;; tree-diff : jsexpr jsexpr -> (listof (list (listof natural) jsexpr))
;; Purpose: The smallest set of (child-index path, replacement node) patches
;;          that turn the old encoded tree into the new one.
(define (tree-diff old new [path '()])
  (cond
    [(eq? old new) '()]
    [(and (hash? old) (hash? new)
          (= (length (hash-ref old 'children '())) (length (hash-ref new 'children '())))
          (equal? (hash-remove old 'children) (hash-remove new 'children)))
     (append* (for/list ([o (in-list (hash-ref old 'children '()))]
                         [n (in-list (hash-ref new 'children '()))]
                         [i (in-naturals)])
                (tree-diff o n (cons i path))))]
    [else (list (list (reverse path) new))]))

;; num-query-vars : p -> natural
;; Purpose: The number of variables the program's run introduces.
(define (num-query-vars prog)
  (length (query-var-names prog)))

;; query-var-names : p -> (listof string)
(define (query-var-names prog)
  (match prog
    [(list (list (list '∃ xs _ _) _) _) (map extract-name xs)]
    [_ (error 'query-var-names "program does not start with a run: ~e" prog)]))
