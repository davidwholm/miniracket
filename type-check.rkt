#lang racket

;; the module implements the type checker that verifies the typing soundness of a l-var program

;; type checks the program and returns it with any modification the type checker sees fit
(provide (contract-out [type-check (-> @program? @program?)]))

(require "ast.rkt")

;; the result of calling type-check-expr; consists of the modified expression (optimizations),
;; the type of the expression, and any local variables discovered during type checking mapped to their types

(struct typed (modified type locals) #:transparent)

;; the function type, with a list of parameter types, and the return type

(struct function-type (parameters return) #:transparent)

;; the types of primitive operations

(define primitive-types
  `((+ . ,(function-type '(Int Int) 'Int))
    (- . ,(function-type '(Int Int) 'Int))
    (read . ,(function-type empty 'Int))
    (< . ,(function-type '(Int Int) 'Bool))
    (<= . ,(function-type '(Int Int) 'Bool))
    (> . ,(function-type '(Int Int) 'Bool))
    (>= . ,(function-type '(Int Int) 'Bool))
    (not . ,(function-type '(Bool) 'Bool))))

;; check whether the actual type is equal to the expected one, and if
;; not raise an error

(define (check-type-equal? actual expected)
  (unless (equal? actual expected)
    (raise-user-error 'type-check "expected form of type '~a' but got '~a'" expected actual)))

;; iterate over the list of expressions and collect the modified
;; expressions and corresponding types

(define (type-check*/many exprs env)
  (for/fold ([typed* (typed empty empty empty)]
             #:result (struct-copy typed typed*
                                   [modified (reverse (typed-modified typed*))]
                                   [type (reverse (typed-type typed*))]
                                   [locals (reverse (typed-locals typed*))]))
            ([expr exprs])
    (match-define (typed modified type locals) (type-check* expr env))
    (match-define (typed m t l) typed*)
    (struct-copy typed typed*
                 [modified (cons modified m)]
                 [type (cons type t)]
                 [locals (append locals l)])))

;; type-check-expr : expr -> env -> typed

;; type check an expression in the context of an environment, and
;; return a typed structure that contains the possibly modified
;; expression, its type and any types of local variables if present

(define (type-check* expr env)
  (match expr
    [(@variable x)
     (typed (@variable x) (dict-ref env x) empty)]
    [(@begin effs body)
     (match-define (typed modified-effs _ effs-locals) (type-check*/many effs env))
     (match-define (typed modified-body body-type body-locals) (type-check* body env))
     (typed (@begin modified-effs modified-body)
            body-type
            (append effs-locals body-locals))]
    [(@get! var)
     (typed (@get! var)
            (dict-ref env var)
            empty)]
    [(@while cnd body)
     (match-define (typed modified-cnd cnd-type cnd-locals) (type-check* cnd env))
     (match-define (typed modified-body _ body-locals) (type-check* body env))
     (check-type-equal? cnd-type 'Bool)
     (typed (@while modified-cnd modified-body)
            'Void
            (append cnd-locals body-locals))]
    [(@set! var rhs)
     (match-define (typed modified-rhs _ rhs-locals) (type-check* rhs env))
     (typed (@set! var modified-rhs)
            'Void
            rhs-locals)]
    [(@void)
     (typed (@void) 'Void empty)]
    [(@integer n) (typed (@integer n) 'Int empty)]
    [(@boolean b) (typed (@boolean b) 'Bool empty)]
    [(@let var rhs body)
     (match-define (typed modified-rhs rhs-type rhs-locals) (type-check* rhs env))
     (match-define (typed modified-body body-type body-locals)
       (type-check* body (dict-set env var rhs-type)))
     (typed (@let var modified-rhs modified-body)
            body-type
            (dict-set (append rhs-locals body-locals) var rhs-type))]
    [(@if cnd thn els)
     (match-define (typed modified-cnd cnd-type cnd-locals) (type-check* cnd env))
     (match-define (typed modified-thn thn-type thn-locals) (type-check* thn env))
     (match-define (typed modified-els els-type els-locals) (type-check* els env))
     (check-type-equal? cnd-type 'Bool)
     (check-type-equal? thn-type els-type)
     (typed (@if modified-cnd modified-thn modified-els)
            els-type
            (append cnd-locals thn-locals els-locals))]
    [(@primitive 'eq? (list e1 e2))
     (match-define (typed modified-e1 e1-type e1-locals) (type-check* e1 env))
     (match-define (typed modified-e2 e2-type e2-locals) (type-check* e2 env))
     (check-type-equal? e1-type e2-type)
     (typed (@primitive 'eq? (list modified-e1 modified-e2)) 'Bool (append e1-locals e2-locals))]
    [(@primitive op args)
     (match-define (typed modified-args arg-types arg-locals) (type-check*/many args env))
     (match-define (function-type expected-types return-type) (dict-ref primitive-types op))
     (for ([actual-type arg-types] [expected-type expected-types])
       (check-type-equal? actual-type expected-type))
     (typed (@primitive op modified-args) return-type arg-locals)]))

;; type-check : program -> program

(define (type-check program)
  (match program
    [(@program info body)
     (match-define (typed modified-body _ body-locals) (type-check* body empty))
     (@program (dict-set info 'locals-types body-locals) modified-body)]))
