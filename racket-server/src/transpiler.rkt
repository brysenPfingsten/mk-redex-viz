#lang racket
(require redex/reduction-semantics)

(provide parse-program
         parse-prog
         read-program
         normalize-newlines)

;-----------------Structures-------------------
(struct prog (relations query) #:transparent)
(struct fresh (vars goal) #:transparent)
(struct conde (clauses) #:transparent)
(struct conj (g1 g2) #:transparent)
(struct unify (t1 t2) #:transparent)
(struct diseq (t1 t2) #:transparent)
(struct succeed () #:transparent)
(struct fail () #:transparent)
(struct relcall (name terms) #:transparent)
(struct nil () #:transparent)
(struct konst (k) #:transparent)
(struct kons (a d) #:transparent)
(struct var (v) #:transparent)
(struct relname (name) #:transparent)
(struct defrel (name lop goal) #:transparent)
(struct run (n q goal) #:transparent)
;-----------------------------------------------

;; A source span as 0-based [start, end) character offsets into the program text.
(struct span (start end) #:transparent)

;; The span of each parsed goal, keyed by the goal struct itself.
(define current-spans (make-parameter #f))

;; located : goal syntax-or-span -> goal
;; Purpose: Records where in the source text a goal came from.
(define (located g where)
  (define s
    (if (span? where)
        where
        (and (syntax-position where) (syntax-span where)
             (span (sub1 (syntax-position where))
                   (+ (sub1 (syntax-position where)) (syntax-span where))))))
  (when (and s (current-spans)) (hash-set! (current-spans) g s))
  g)

(define (span-of g) (and (current-spans) (hash-ref (current-spans) g #f)))

;; map/fold : (T A -> (values R A)) (listof T) A -> (values (listof R) A)
;; Purpose: Like map, but threads an accumulator through each call.
(define (map/fold f lst init)
  (let loop ([lst lst] [acc '()] [state init])
    (if (null? lst)
        (values (reverse acc) state)
        (let-values ([(v s1) (f (car lst) state)])
          (loop (cdr lst) (cons v acc) s1)))))

;; konst->term : konst -> term
(define (konst->term const)
  (match const
    [(konst s) #:when (symbol? s) `(sym ,(symbol->string s))]
    [(konst s) #:when (string? s) s]
    [(konst b) #:when (boolean? b) b]
    [(konst n) #:when (number? n) `(num ,n)]))

;; transpile : AST natural (string span -> void) -> (values model-term natural)
;; Purpose: Compiles the AST into the model's language, numbering goals in
;;          traversal order and reporting each goal id with its source span.
(define (transpile expr count tag!)
  (define (next prefix count)
    (define id (string-append prefix (number->string count)))
    (define s (span-of expr))
    (when s (tag! id s))
    (values id (add1 count)))
  (define (each xs count) (map/fold (λ (x c) (transpile x c tag!)) xs count))
  (match expr
    [(prog rels q)
     (define-values (trs count1) (each rels count))
     (define-values (tq count2) (transpile q count1 tag!))
     (values `(,tq ,trs) count2)]

    [(fresh vars goal)
     (define-values (id count1) (next "f" count))
     (define-values (tgoal count2) (transpile goal count1 tag!))
     (values `(∃ ,(map term->model vars) ,tgoal ,id) count2)]

    [(conde clauses)
     (define-values (id count1) (next "d" count))
     (define-values (tclauses count2) (each clauses count1))
     (values (if (null? tclauses)
                 (term ⊥)
                 (foldr (λ (c rest) `(,c ∨ ,rest ,id)) (last tclauses) (drop-right tclauses 1)))
             count2)]

    [(conj g1 g2)
     (define-values (id count1) (next "c" count))
     (define-values (tg1 count2) (transpile g1 count1 tag!))
     (define-values (tg2 count3) (transpile g2 count2 tag!))
     (values `(,tg1 ∧ ,tg2 ,id) count3)]

    [(unify t1 t2)
     (define-values (id count1) (next "u" count))
     (values `(,(term->model t1) =? ,(term->model t2) ,id) count1)]

    [(diseq t1 t2)
     (define-values (id count1) (next "u" count))
     (values `(,(term->model t1) != ,(term->model t2) ,id) count1)]

    [(succeed) (values (term ⊤) count)]
    [(fail)    (values (term ⊥) count)]

    [(relcall name terms)
     (define-values (id count1) (next "r" count))
     (values `(,(term->model name) ,@(map term->model terms) ,id) count1)]

    [(defrel name lop goal)
     (define-values (tgoal count1) (transpile goal count tag!))
     (values `(,(term->model name) ,(map term->model lop) ,tgoal) count1)]

    [(run n qs goal)
     (define-values (id count1) (next "f" count))
     (define-values (tg count2) (transpile goal count1 tag!))
     (values `((∃ ,(map term->model qs) ,tg ,id) (state () () 0 () "s")) count2)]))

;; term->model : term-AST -> model term
(define (term->model t)
  (match t
    [(nil) (term empty)]
    [(konst _) (konst->term t)]
    [(kons a d) `(,(term->model a) : ,(term->model d))]
    [(? var? x) (string->symbol (string-append "x:" (symbol->string (var-v x))))]
    [(relname name) (string->symbol (string-append "r:" (symbol->string name)))]))

;; form-head : syntax -> (or symbol #f)
(define (form-head stx)
  (define parts (syntax->list stx))
  (and parts (pair? parts) (symbol? (syntax-e (car parts))) (syntax-e (car parts))))

;; bad : string syntax -> !
;; Purpose: Raises a syntax error located at the offending form.
(define (bad what stx)
  (raise (exn:fail:syntax (format "Expected ~a, but got: ~s" what (syntax->datum stx))
                          (current-continuation-marks)
                          (list stx))))

;; normalize-newlines : string -> string
(define (normalize-newlines text) (string-replace text "\r\n" "\n"))

(define (parse-run stx)
  (define parts (or (syntax->list stx) (bad "a run form" stx)))
  (define r
    (match (map syntax->datum parts)
      [`(run ,n (,q ..1) . ,_)
       (run n (map var q) (conj-goals (map parse-goal (cdddr parts))))]
      [`(run* (,q ..1) . ,_)
       (run +inf.0 (map var q) (conj-goals (map parse-goal (cddr parts))))]
      [_ (bad "(run n (q ...) goal ...) or (run* (q ...) goal ...)" stx)]))
  (located r stx))

(define (parse-relation-def stx)
  (define parts (or (syntax->list stx) (bad "a defrel form" stx)))
  (match (map syntax->datum parts)
    [`(defrel (,r . ,params) . ,_)
     (defrel (relname r) (map var params) (conj-goals (map parse-goal (cddr parts))))]
    [_ (bad "(defrel (name arg ...) goal ...)" stx)]))

;; parse-goal : syntax -> goal
;; Forms: fresh conde == =/= succeed fail and relation calls
(define (parse-goal stx)
  (define parts (syntax->list stx))
  (define g
    (match (syntax->datum stx)
      [`(fresh ,vars . ,_) (fresh (map var vars) (conj-goals (map parse-goal (cddr parts))))]
      [`(conde . ,_) (conde (map parse-clause (cdr parts)))]
      [`(== ,t1 ,t2) (unify (parse-term t1) (parse-term t2))]
      [`(=/= ,t1 ,t2) (diseq (parse-term t1) (parse-term t2))]
      ['succeed (succeed)]
      ['fail (fail)]
      [`(,(? symbol? r) . ,terms) (relcall (relname r) (map parse-term terms))]
      [_ (bad "a goal" stx)]))
  (located g stx))

(define (parse-clause stx)
  (conj-goals (map parse-goal (or (syntax->list stx) (bad "a conde clause" stx)))))

;; conj-goals : (listof goal) -> goal
;; Purpose: Left-associates the goals into conjunctions, each spanning the
;;          source of its conjuncts; an empty body is `succeed`.
(define (conj-goals goals)
  (if (null? goals)
      (succeed)
      (for/fold ([acc (car goals)]) ([g (cdr goals)])
        (define a (span-of acc))
        (define b (span-of g))
        (located (conj acc g) (and a b (span (span-start a) (span-end b)))))))

(define (primitive-value? v)
  (or (symbol? v) (string? v) (boolean? v) (number? v)))

(define (parse-term-within-quote t)
  (match t
    [(cons a d) (kons (parse-term-within-quote a) (parse-term-within-quote d))]
    [(? primitive-value? k) (konst k)]
    ['() (nil)]))

(define (parse-term-within-qquote t)
  (match t
    [(list 'unquote expr) (parse-term expr)]
    [(cons a d) (kons (parse-term-within-qquote a) (parse-term-within-qquote d))]
    [(? primitive-value? k) (konst k)]
    ['() (nil)]))

(define (parse-term t)
  (match t
    [`(quote ,subterm) (parse-term-within-quote subterm)]
    [`(quasiquote ,expr) (parse-term-within-qquote expr)]
    [`(cons ,ta ,td) (kons (parse-term ta) (parse-term td))]
    [`(list . ,args) (foldr kons (nil) (map parse-term args))]
    [(? symbol? s) (var s)]
    [(? primitive-value? k) (konst k)]))

;; read-program : string -> (listof syntax)
;; Purpose: Reads the program with source locations, as 0-based character
;;          offsets into the text with Windows line endings normalized.
(define (read-program text)
  (define in (open-input-string (normalize-newlines text)))
  (port-count-lines! in)
  (parameterize ([read-accept-reader #f] [read-accept-lang #f])
    (let loop ()
      (define stx (read-syntax 'program in))
      (if (eof-object? stx) '() (cons stx (loop))))))

;; insert-tags : string (listof (list string span)) -> string
;; Purpose: Wraps each tagged span of the text in [[id]]...[[/id]], nesting
;;          tags that share an endpoint by their extent.
(define (insert-tags text tags)
  (define events
    (append*
     (for/list ([t tags] [order (in-naturals)])
       (match-define (list id (span s e)) t)
       (list (list s 1 (- s e) order (format "[[~a]]" id))
             (list e 0 (- e s) (- order) (format "[[/~a]]" id))))))
  (define sorted
    (sort events
          (λ (a b)
            (for/first ([x a] [y b] #:unless (equal? x y)) (< x y)))
          #:key (λ (ev) (take ev 4))))
  (define out (open-output-string))
  (for/fold ([pos 0]) ([ev sorted])
    (write-string text out pos (first ev))
    (write-string (last ev) out)
    (first ev))
  (write-string text out (if (null? sorted) 0 (first (last sorted))))
  (get-output-string out))

;; parse-program : string -> (values p string)
;; Purpose: Translates the relation definitions and run query of a miniKanren
;;          program into the model's language, and returns the source text
;;          unchanged except for [[id]]...[[/id]] tags around each goal.
(define (parse-program text0)
  (define text (normalize-newlines text0))
  (define forms (read-program text))
  (define-values (defrels runs)
    (partition (λ (stx) (eq? (form-head stx) 'defrel))
               (for/list ([stx forms])
                 (unless (memq (form-head stx) '(defrel run run*))
                   (bad "a defrel, run, or run* form" stx))
                 stx)))
  (when (null? runs)
    (error "Program must contain a run or run* query"))
  (parameterize ([current-spans (make-hasheq)])
    (define ast (prog (map parse-relation-def defrels) (parse-run (last runs))))
    (define tags '())
    (define-values (model _)
      (transpile ast 0 (λ (id s) (set! tags (cons (list id s) tags)))))
    (values model (insert-tags text (reverse tags)))))

;; parse-prog : (listof s-expression) -> (values p string)
;; Purpose: parse-program for a program given as data, printed one form per line.
(define (parse-prog forms)
  (parse-program (string-join (map (λ (f) (format "~s" f)) forms) "\n\n")))

(module+ test
  (require rackunit)

  (define-values (model-prog tagged)
    (parse-prog '((run* (q) (fresh () (== 'dog1 'cat) (== 'bear1 lion))))))

  (check-equal?
   model-prog
   '(((∃ (x:q)
         (∃ ()
            (((sym "dog1") =? (sym "cat") "u3") ∧ ((sym "bear1") =? x:lion "u4") "c2")
            "f1")
         "f0")
      (state () () 0 () "s"))
     ()))

  (check-equal?
   tagged
   "[[f0]](run* (q) [[f1]](fresh () [[c2]][[u3]](== (quote dog1) (quote cat))[[/u3]] [[u4]](== (quote bear1) lion)[[/u4]][[/c2]])[[/f1]])[[/f0]]")

  (define src "; appendo\n(defrel (appendo l s out)\n  (conde\n    [(== l '()) (== s out)]\n    [(fresh (a d res)\n       (== `(,a . ,d) l) ; head\n       (appendo d s res))]))\n\n(run* (q) (appendo '(1) (list 2) q))\n")
  (define-values (_ t) (parse-program src))
  (check-equal? (regexp-replace* #rx"\\[\\[/?[a-z0-9]+\\]\\]" t "") src)
  (check-regexp-match #rx"\\[\\[u[0-9]+\\]\\]\\(== `\\(,a \\. ,d\\) l\\)\\[\\[/u[0-9]+\\]\\] ; head" t))
