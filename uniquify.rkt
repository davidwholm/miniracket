#lang racket

;; the module implements uniquification of l-var programs;
;; uniquification entails replacing all variable names with unique
;; variable names to make scoping explicit

(provide ;; uniquifies all variables present in the body of the
         ;; program
         (contract-out [uniquify (-> @program? @program?)]))

(require "ast.rkt")

;; uniquify* : (dict symbol symbol) -> expression -> expression

;; take an environment mapping original variable names to their new
;; unique name, and replace all occurrences in the expression with the
;; new name

(define non-uniquifiable?
  (disjoin @integer? @boolean?))

(define ((uniquify* env) expr)
  (match expr
    [(? non-uniquifiable?) expr]
    [(@variable x)
     (define uniquified (dict-ref env x))
     (@variable uniquified)]
    [(@primitive op args)
     (define uniquified-args (map (uniquify* env) args))
     (@primitive op uniquified-args)]
    [(@if cnd thn els)
     (define uniquified-cnd ((uniquify* env) cnd))
     (define uniquified-thn ((uniquify* env) thn))
     (define uniquified-els ((uniquify* env) els))
     (@if uniquified-cnd uniquified-thn uniquified-els)]
    [(@let var rhs body)
     (define unique-var (gensym var))
     (define uniquified-rhs ((uniquify* env) rhs))
     (define uniquified-body ((uniquify* (dict-set env var unique-var)) body))
     (@let unique-var uniquified-rhs uniquified-body)]))

(define (uniquify program)
  (match program
    [(@program info body) (@program info ((uniquify* empty) body))]))
