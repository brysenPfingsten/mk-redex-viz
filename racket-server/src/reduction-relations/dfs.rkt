#lang racket
(require redex
         redex/reduction-semantics
         rackunit
         redex/pict)
(check-redundancy #t)

(provide dfs step-once)
(require "../definitions.rkt" "../judgment-forms.rkt")

;; Term -> [Listof [List String Term]]
(define (step-once prog)
  (apply-reduction-relation/tag-with-names dfs (term ,prog)))

(define dfs
  (reduction-relation L
                      #:domain (side-condition (name prog p) (judgment-holds (closed-program? prog)))

                      [--> ((in-hole Ex ((r_1 t ... o) σ))
                            ((r_0 (x_0 ...) g_0) ... (r_1 (x_1 ...) g_1) (r_2 (x_2 ...) g_2) ...))
                           ((in-hole Ex ((substitute g_1 (x_1 t) ...) σ))
                            ((r_0 (x_0 ...) g_0) ... (r_1 (x_1 ...) g_1) (r_2 (x_2 ...) g_2) ...))
                           "Invoke Relation Call"]

                      [--> ((in-hole Ev ((⊤ σ) <-+ s)) Γ)
                        ((in-hole Ev ((⊤ σ) + s)) Γ)
                        "Promote Answer"]

                      [--> (e_1 Γ)
                                    (e_2 Γ)
                        (side-condition (not (null? (apply-reduction-relation red-tree (term e_1)))))
                                    (where e_2 ,(car (apply-reduction-relation red-tree (term e_1))))
                        (computed-name (caar (apply-reduction-relation/tag-with-names red-tree (term e_1))))]))

(define red-tree
  (reduction-relation L
                      #:domain e
                      [==> (⊥ σ)
                           ()
                           "Fail"]

                      [==> ((g_1 ∨ g_2 _) (state sub dis c trail o))
                           ((g_1 (state sub dis c trail o)) <-+ (g_2 (state sub dis c trail ,(symbol->string (gensym)))))
                           "Distribute State Over Disjunction"]

                      [==> ((g_1 ∧ g_2 _) σ)
                           ((g_1 σ) × g_2)
                           "Distribute State Over Conjunction"]

                      [==> (((⊤ σ) <-+ s) × g)
                           (((⊤ σ) × g) <-+ (s × g))
                           "Distribute Disjunction Answer Over Conjunction"]

                      [==> (((⊤ σ) <-+ s) <-+ s_2)
                           ((⊤ σ) <-+ (s <-+ s_2))
                           "Reassociate Disjunctions"]

                      [==> ((⊤ σ) × g)
                           (g σ)
                           "Bring Success State To Second Conjunct"]

                      [==> (() × g)
                           ()
                           "Prune Failed Conjuncts"]

                      [==> (() <-+ s)
                           s
                           "Prune Disjunction Failure"]

                      [==> ((∃ (x ...) g _) (state sub dis c trail o))
                           ((substitute g ,@(term (fresh-sub c x ...)))
                                        (state sub dis ,(+ (length (term (fresh-sub c x ...))) (term c)) trail o))
                           "Substitute Fresh Variables"]

                      [==> ((t_1 =? t_2 _) (state sub _ _ _ _))
                           ()
                           (where #f (unify (walk t_1 sub) (walk t_2 sub) sub))
                           "Unification Fails"]

                      [==> ((t_1 =? t_2 o) (state sub dis c ((t_3 =? t_4 o_1) ...) o_2))
                           (⊤ (state sub_1 dis c ((t_3 =? t_4 o_1) ... (t_1 =? t_2 o)) o_2))
                           (where sub_1 (unify (walk t_1 sub) (walk t_2 sub) sub))
                           (where #f (invalid? sub_1 dis))
                           "Unification Succeeds Disequalities Not Violated"]

                      [==> ((t_1 =? t_2 o) (state sub dis c ((t_3 =? t_4 o_1) ...) o_2))
                           ()
                           (where sub_1 (unify (walk t_1 sub) (walk t_2 sub) sub))
                           (where #t (invalid? sub_1 dis))
                           "Unification Succeeds But Disequality Violated"]

                      [==> ((t_1 != t_2 o) (state sub dis c trail o_2))
                           (⊤ (state sub dis_1 c trail o_2))
                           (where dis_1 ((t_1 t_2) ,@(term dis)))
                           (where #f (invalid? sub dis_1))
                           "Disequality Not Violated"]

                      [==> ((t_1 != t_2 o) (state sub dis c trail o_2))
                           ()
                           (where dis_1 ((t_1 t_2) ,@(term dis)))
                           (where #t (invalid? sub dis_1))
                           "Disequality Violated"]

                      with [(--> (in-hole Ex a) (in-hole Ex b))
                            (==> a b)]
					  ))

