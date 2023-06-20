#lang racket

;; the module implements desugaring

(provide ;; desugar 'and' and 'or' expressions into if expressions
         (contract-out [shrink (-> @program? @program?)]))

(require "ast.rkt")

;; shrink-expression : expression -> expression

;; desugar primitive 'and' and 'or' expressions into corresponding if
;; expressions

(define non-shrinkable?
  (disjoin @variable? @integer? @boolean?))

(define (shrink-expression expr)
  (match expr
    [(? non-shrinkable? non-shrinkable)
     non-shrinkable]
    [(@begin es)
     (@begin (map shrink-expression es))]
    [(@while cnd body)
     (@while (shrink-expression cnd) (shrink-expression body))]
    [(@set! var rhs)
     (@set! var (shrink-expression rhs))]
    [(@primitive 'and (list e1 e2))
     (@if (shrink-expression e1)
          (shrink-expression e2)
          (@boolean #f))]
    [(@primitive 'or (list e1 e2))
     (@if (shrink-expression e1)
          (@boolean #t)
          (shrink-expression e2))]
    [(@primitive op args)
     (@primitive op (map shrink-expression args))]
    [(@if cnd thn els)
     (@if (shrink-expression cnd)
          (shrink-expression thn)
          (shrink-expression els))]
    [(@let var rhs body)
     (@let var
           (shrink-expression rhs)
           (shrink-expression body))]))

(define (shrink program)
  (match program
    [(@program info body)
     (@program info (shrink-expression body))]))
