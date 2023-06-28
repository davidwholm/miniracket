#lang racket

;; the module implements the conversion of reads from mutable
;; variables (variables occuring on the left hand side of a set! form)
;; to a special form, going from (@variable x) to (get!  (@variable
;; x))

(provide (contract-out
          ;; replaces all variables as expressions with a 'get!' form
          ;; if the variable is mutated
          [uncover-get! (-> @program? @program?)]))

(require "ast.rkt")

;; given an expression, return the set of variables that occur in the
;; left hand side of a set!

(define (collect-set! e)
  (match e
    [(or (@variable _)
         (@boolean _)
         (@integer _)
         (@void))
     (set)]
    [(@set! var rhs)
     (set-union (set var) (collect-set! rhs))]
    [(@let _ rhs body)
     (set-union (collect-set! rhs)
                (collect-set! body))]
    [(@if cnd thn els)
     (set-union (collect-set! cnd)
                (collect-set! thn)
                (collect-set! els))]
    [(@while cnd body)
     (set-union (collect-set! cnd)
                (collect-set! body))]
    [(@primitive _ args)
     (if (empty? args)
         (set)
         (apply set-union (map collect-set! args)))]
    [(@begin effs body)
     (apply set-union (collect-set! body) (map collect-set! effs))]))

;; given a set of mutated variables and an expression, replace all
;; variables that are members of said set with a get! form instead

(define (mark-set! vars e)
  (match e
    [(and (or (@integer _)
              (@boolean _)
              (@void))
          non-markable)
     non-markable]
    [(@variable x)
     (if (set-member? vars x) (@get! x) (@variable x))]
    [(@set! var rhs)
     (@set! var (mark-set! vars rhs))]
    [(@if cnd thn els)
     (@if (mark-set! vars cnd)
          (mark-set! vars thn)
          (mark-set! vars els))]
    [(@let var rhs body)
     (@let var
           (mark-set! vars rhs)
           (mark-set! vars body))]
    [(@primitive op args)
     (@primitive op (map (curry mark-set! vars) args))]
    [(@while cnd body)
     (@while (mark-set! vars cnd)
             (mark-set! vars body))]
    [(@begin effs body)
     (@begin (map (curry mark-set! vars) effs) (mark-set! vars body))]))

(define (uncover-get! program)
  (match program
    [(@program info body)
     (define set!-vars (collect-set! body))
     (@program (dict-set info 'set!-vars set!-vars)
               (mark-set! set!-vars body))]))
