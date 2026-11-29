#lang racket/base
;; JSON encoding of model terms:
;;
;;   (sym "cat")          {"k":"sym",  "v":"cat"}
;;   "hi"                 {"k":"str",  "v":"hi"}
;;   (num -2.5)           {"k":"num",  "v":"-2.5"}   ; as Racket prints it
;;   #t                   {"k":"bool", "v":true}
;;   empty                {"k":"nil"}
;;   5   (logic var)      {"k":"lvar", "v":5}
;;   x:a (program var)    {"k":"pvar", "v":"a"}
;;   _.0 (reified var)    {"k":"rvar", "v":0}
;;   (a : (b : d))        {"k":"list", "items":[a, b], "tail": d}   ; no "tail" when proper
(require racket/match
         racket/string)

(provide term->jsexpr
         (struct-out rvar)
         extract-name
         model-pair?)

;; A reified variable _.n, produced by reification.
(struct rvar (n) #:transparent)

;; Strip the x:/r: prefix and any «n» freshening suffix Redex adds.
(define (extract-name s)
  (define str (if (symbol? s) (symbol->string s) s))
  (match (regexp-match #rx"^[xr]:([^«]+)" str)
    [(list _ name) name]
    [_ str]))

(define (model-pair? t)
  (and (pair? t) (pair? (cdr t)) (eq? (cadr t) ':) (pair? (cddr t)) (null? (cdddr t))))

(define (term->jsexpr t)
  (match t
    ['empty (hasheq 'k "nil")]
    [(list 'sym (? string? s)) (hasheq 'k "sym" 'v s)]
    [(list 'num (? number? n)) (hasheq 'k "num" 'v (number->string n))]
    [(? string?) (hasheq 'k "str" 'v t)]
    [(? boolean?) (hasheq 'k "bool" 'v t)]
    [(? exact-nonnegative-integer?) (hasheq 'k "lvar" 'v t)]
    [(rvar n) (hasheq 'k "rvar" 'v n)]
    [(? symbol?) (hasheq 'k "pvar" 'v (extract-name t))]
    [(? model-pair?)
     (let loop ([t t] [items '()])
       (cond
         [(model-pair? t) (loop (caddr t) (cons (term->jsexpr (car t)) items))]
         [(eq? t 'empty) (hasheq 'k "list" 'items (reverse items))]
         [else (hasheq 'k "list" 'items (reverse items) 'tail (term->jsexpr t))]))]
    [_ (error 'term->jsexpr "not a term: ~e" t)]))
