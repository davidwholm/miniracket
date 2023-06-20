#lang racket

;; the module implements uniquification of l-var programs;
;; uniquification entails replacing all variable names with unique
;; variable names to make scoping explicit

(provide ;; uniquifies all variables present in the body of the
         ;; program
         (contract-out [uniquify (-> @program? @program?)]))

(require "ast.rkt")

;; uniquify-expression : expression -> (dict symbol symbol) -> expression

;; takes an expression and an environment mapping original variable
;; names to their new unique name, and replace all occurrences in the
;; expression with the new name

(define non-uniquifiable?
  (disjoin @integer? @boolean? @void?))

(define (uniquify-expression expr env)
  (match expr
    [(? non-uniquifiable? non-uniquifable)
     non-uniquifable]
    [(@set! var rhs)
     (@set! (dict-ref env var) (uniquify-expression rhs env))]
    [(@begin es)
     (@begin (map (curryr uniquify-expression env) es))]
    [(@while cnd body)
     (@while (uniquify-expression cnd env)
             (uniquify-expression body env))]
    [(@variable x)
     (@variable (dict-ref env x))]
    [(@primitive op args)
     (@primitive op (map (curryr uniquify-expression env) args))]
    [(@if cnd thn els)
     (@if (uniquify-expression cnd env)
          (uniquify-expression thn env)
          (uniquify-expression els env))]
    [(@let var rhs body)
     (define unique-var (gensym var))
     (@let unique-var
           (uniquify-expression rhs env)
           (uniquify-expression body (dict-set env var unique-var)))]))

(define (uniquify program)
  (match program
    [(@program info body)
     (@program info (uniquify-expression body empty))]))
