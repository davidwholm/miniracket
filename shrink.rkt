#lang racket

;; the module implements desugaring

(provide ;; desugar 'and' and 'or' expressions into if expressions
         (contract-out [shrink (-> @program? @program?)]))

(require "ast.rkt")

;; desugar primitive 'and' and 'or' expressions into corresponding if
;; expressions

(define (shrink* expr)
  (match expr
    [(and (or (@variable _)
              (@integer _)
              (@boolean _))
          non-shrinkable)
     non-shrinkable]
    [(@begin effs body)
     (@begin (map shrink* effs) (shrink* body))]
    [(@while cnd body)
     (@while (shrink* cnd) (shrink* body))]
    [(@set! var rhs)
     (@set! var (shrink* rhs))]
    [(@primitive 'and (list e1 e2))
     (@if (shrink* e1)
          (shrink* e2)
          (@boolean #f))]
    [(@primitive 'or (list e1 e2))
     (@if (shrink* e1)
          (@boolean #t)
          (shrink* e2))]
    [(@primitive op args)
     (@primitive op (map shrink* args))]
    [(@if cnd thn els)
     (@if (shrink* cnd)
          (shrink* thn)
          (shrink* els))]
    [(@let var rhs body)
     (@let var
           (shrink* rhs)
           (shrink* body))]))

(define (shrink program)
  (match program
    [(@program info body)
     (@program info (shrink* body))]))
