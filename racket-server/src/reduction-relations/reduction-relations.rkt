#lang racket
(require redex/reduction-semantics)
(check-redundancy #t)

(provide red step-once red-tree)
(require "../definitions.rkt" "../judgment-forms.rkt")

;; Term -> [Listof [List String Term]]
(define (step-once prog)
  (apply-reduction-relation/tag-with-names red (term ,prog)))

(define red
  (reduction-relation L

                      [--> ((in-hole Ex (proceed ((r_1 t ... o) σ)))
                            ((r_0 (x_0 ...) g_0) ... (r_1 (x_1 ...) g_1) (r_2 (x_2 ...) g_2) ...))
                           ((in-hole Ex ((substitute g_1 (x_1 t) ...) σ))
                            ((r_0 (x_0 ...) g_0) ... (r_1 (x_1 ...) g_1) (r_2 (x_2 ...) g_2) ...))
                           "Substitute Relation Body And Proceed"]

                      [--> ((in-hole Ev (delay s)) Γ)
                           ((in-hole Ev s) Γ)
                           "Invoke Delay"]

                      [--> (e_1 Γ)
                           (e_2 Γ)
                           (where ((string_1 e_2) _ ...) ,(apply-reduction-relation/tag-with-names red-tree (term e_1)))
                           (computed-name (term string_1))]))

(define red-tree
  (reduction-relation L
                      #:domain e
                      [==> (⊥ σ)
                           ()
                           "Fail"]

                      [==> ((g_1 ∨ g_2 o_g) (state sub dis c trail o))
                           ((g_1 (state sub dis c trail o)) <-+ (g_2 (state sub dis c trail ,(symbol->string (gensym)))) o_g)
                           "Distribute State Over Disjunction"]

                      [==> ((g_1 ∧ g_2 o) σ)
                           ((g_1 σ) × g_2 o)
                           "Distribute State Over Conjunction"]

                      [==> (((⊤ σ) <-+ s o_d) × g o_c)
                           (((⊤ σ) × g o_c) <-+ (s × g o_c) o_d)
                           "Distribute Left Disjunction Answer Over Conjunction"]

                      [==> ((s +-> (⊤ σ) o_d) × g o_c)
                           ((s × g o_c) +-> ((⊤ σ) × g o_c) o_d)
                           "Distribute Right Disjunction Answer Over Conjunction"]

                      [==> (s_2 +-> ((⊤ σ) <-+ s o_1) o_2)
                           ((⊤ σ) <-+ (s_2 +-> s o_2) o_1)
                           "Reassociate Right-Left Disjunction"]

                      [==> (s_2 +-> (s +-> (⊤ σ) o_1) o_2)
                           ((s_2 +-> s o_2) +-> (⊤ σ) o_1)
                           "Reassociate Right-Right Disjunction"]

                      [==> (((⊤ σ) <-+ s o_1) <-+ s_2 o_2)
                           ((⊤ σ) <-+ (s <-+ s_2 o_2) o_1)
                           "Reassociate Left-Left Disjunction"]

                      [==> ((s +-> (⊤ σ) o_1) <-+ s_2 o_2)
                           ((s <-+ s_2 o_2) +-> (⊤ σ) o_1)
                           "Reassociate Left-Right Disjunction"]

                      [==> ((⊤ σ) × g _)
                           (g σ)
                           "Bring Success State To Second Conjunct"]

                      [==> (() × g _)
                           ()
                           "Prune Failed Conjuncts"]

                      [==> (() <-+ s _)
                           s
                           "Prune Left Disjunction Failure"]

                      [==> (s +-> () _)
                           s
                           "Prune Right Disjunction Failure"]

                      [--> (in-hole Ev ((⊤ σ) <-+ s _))
                           (in-hole Ev ((⊤ σ) + s))
                           "Promote Left Answer"]

                      [--> (in-hole Ev (s +-> (⊤ σ) _))
                           (in-hole Ev ((⊤ σ) + s))
                           "Promote Right Answer"]

                      [==> ((∃ (x ...) g _) (state sub dis c trail o))
                           ((substitute g ,@(term (fresh-sub c x ...))) 
                                        (state sub dis (bump c (x ...)) trail o))
                           "Substitute Fresh Variables"]

                      [==> ((r_1 t ... o) σ)
                           (delay (proceed ((r_1 t ... o) σ)))
                           "Relation Call And Add Delay"]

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

                      [==> ((delay s) × g o)
                           (delay (s × g o))
                           "Propagate Delay Through Conjunction"]

                      [==> ((delay s_1) <-+ s_2 o)
                           (delay (s_1 +-> s_2 o))
                           "Propagate Delay Through Left Disjunction And Flip"]

                      [==> (s_2 +-> (delay s_1) o)
                           (delay (s_2 <-+ s_1 o))
                           "Propagate Delay Through Right Disjunction And Flip"]

                      with [(--> (in-hole Ex a) (in-hole Ex b))
                            (==> a b)]
                      ))
