#lang racket

(require redex/reduction-semantics
         "judgment-forms.rkt"
         "transpiler.rkt")
(provide check-well-formed check-syntax-capture-error)

;; Prog -> String
;; Purpose: Checks if the given program satisfies the closed-program? judgment.
;; Returns: Empty string if well-formed, else error message.
(define (check-well-formed model-prog)
  (if (judgment-holds (closed-program? ,model-prog))
      ""
      (error "Program is not well formed!")))

;; A namespace with hosted-minikanren instantiated once, to attach to each check.
(define minikanren-ns
  (let ([ns (make-base-namespace)])
    (parameterize ([current-namespace ns])
      (namespace-require 'hosted-minikanren))
    ns))

;; String -> Syntax or Error
;; Purpose: Expands the program against hosted-minikanren so its static errors
;;          are raised with source locations in the program text.
(define (check-syntax-capture-error program-str)
  (define forms (read-program program-str))
  (define ns (make-base-namespace))
  (namespace-attach-module minikanren-ns 'hosted-minikanren ns)
  (parameterize ([current-namespace ns])
    (expand (datum->syntax #f
                           `(module syntax-checker racket/base
                              (require hosted-minikanren)
                              ,@forms)))))
