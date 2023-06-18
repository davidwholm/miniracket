#lang racket

;; the module implements desugaring

(provide ;; desugar 'and' and 'or' expressions into if expressions
         (contract-out [shrink (-> @program? @program?)]))

(require "ast.rkt")

;; shrink-expr : expression -> expression

;; desugar primitive 'and' and 'or' expressions into corresponding if
;; expressions

(define non-shrinkable?
  (disjoin @variable? @integer? @boolean?))

(define (shrink-expr expr)
  (match expr
    [(? non-shrinkable?) expr]
    [(@primitive 'and (list e1 e2))
     (define shrunk-e1 (shrink-expr e1))
     (define shrunk-e2 (shrink-expr e2))
     (@if shrunk-e1 shrunk-e2 (@boolean #f))]
    [(@primitive 'or (list e1 e2))
     (define shrunk-e1 (shrink-expr e1))
     (define shrunk-e2 (shrink-expr e2))
     (@if shrunk-e1 (@boolean #t) shrunk-e2)]
    [(@primitive op args)
     (define shrunk-args (map shrink-expr args))
     (@primitive op shrunk-args)]
    [(@if cnd thn els)
     (define shrunk-cnd (shrink-expr cnd))
     (define shrunk-thn (shrink-expr thn))
     (define shrunk-els (shrink-expr els))
     (@if shrunk-cnd shrunk-thn shrunk-els)]
    [(@let var rhs body)
     (define shrunk-rhs (shrink-expr rhs))
     (define shrunk-body (shrink-expr body))
     (@let var shrunk-rhs shrunk-body)]))

(define (shrink program)
  (match program
    [(@program info body) (@program info (shrink-expr body))]))
