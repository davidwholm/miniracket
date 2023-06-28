#lang racket

;; the module implements uniquification of l-var programs;
;; uniquification entails replacing all variable names with unique
;; variable names to make scoping explicit

(provide ;; uniquifies all variables present in the body of the
         ;; program
         (contract-out [uniquify (-> @program? @program?)]))

(require "ast.rkt")

;; takes an expression and an environment mapping original variable
;; names to their new unique name, and replace all occurrences in the
;; expression with the new name

(define (uniquify* expr env)
  (match expr
    [(and (or (@integer _)
              (@boolean _)
              (@void))
          non-uniquifable)
     non-uniquifable]
    [(@set! var rhs)
     (@set! (dict-ref env var) (uniquify* rhs env))]
    [(@begin effs body)
     (@begin (map (curryr uniquify* env) effs) (uniquify* body env))]
    [(@while cnd body)
     (@while (uniquify* cnd env)
             (uniquify* body env))]
    [(@variable x)
     (@variable (dict-ref env x))]
    [(@primitive op args)
     (@primitive op (map (curryr uniquify* env) args))]
    [(@if cnd thn els)
     (@if (uniquify* cnd env)
          (uniquify* thn env)
          (uniquify* els env))]
    [(@let var rhs body)
     (define unique-var (gensym var))
     (@let unique-var
           (uniquify* rhs env)
           (uniquify* body (dict-set env var unique-var)))]))

(define (uniquify program)
  (match program
    [(@program info body)
     (@program info (uniquify* body empty))]))
