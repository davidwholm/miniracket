#lang racket

;; the module implements the type checker that verifies the typing soundness of a l-var program

;; type checks the program and returns it with any modification the type checker sees fit
(provide (contract-out [type-check (-> @program? @program?)]))

(require "ast.rkt")

;; typed : expr -> symbol -> (dictof symbol symbol) -> typed

;; the result of calling type-check-expr; consists of the modified expression (optimizations),
;; the type of the expression, and any local variables discovered during type checking mapped to their types

(struct typed (modified type locals) #:transparent)

;; function-type : (listof symbol) -> symbol -> function-type

;; the function type, with a list of parameter types, and the return type

(struct function-type (parameters return) #:transparent)

;; primitive-types : dictof symbol function-type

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

;; check-type-equal? : symbol -> symbol -> (or void error)

;; check whether the actual type is equal to the expected one, and if
;; not raise an error

(define (check-type-equal? actual expected)
  (unless (equal? actual expected)
    (raise-user-error 'type-check "expected form of type '~a' but got '~a'" expected actual)))

;; collect-modified/types : (listof expr) -> env -> (values (listof expr) (listof symbol))

;; iterate over the list of expressions and collect the modified
;; expressions and corresponding types

(define (type-check-expressions exprs env)
  (for/fold ([typed* (typed empty empty empty)]
             #:result (struct-copy typed typed*
                                   [modified (reverse (typed-modified typed*))]
                                   [type (reverse (typed-type typed*))]
                                   [locals (reverse (typed-locals typed*))]))
            ([expr exprs])
    (match-define (typed modified type locals) (type-check-expression expr env))
    (match-define (typed m t l) typed*)
    (struct-copy typed typed*
                 [modified (cons modified m)]
                 [type (cons type t)]
                 [locals (append locals l)])))

;; type-check-expr : expr -> env -> typed

;; type check an expression in the context of an environment, and
;; return a typed structure that contains the possibly modified
;; expression, its type and any types of local variables if present

(define (type-check-expression expr env)
  (match expr
    [(@variable x)
     (typed (@variable x) (dict-ref env x) empty)]
    [(@begin es)
     (match-define (typed modified-es es-types es-locals) (type-check-expressions es env))
     (typed (@begin modified-es)
            (if (empty? es-types) 'Void (last es-types))
            es-locals)]
    [(@get! var)
     (typed (@get! var)
            (dict-ref env var)
            empty)]
    [(@while cnd body)
     (match-define (typed modified-cnd cnd-type cnd-locals) (type-check-expression cnd env))
     (match-define (typed modified-body body-type body-locals) (type-check-expression body env))
     (check-type-equal? cnd-type 'Bool)
     (typed (@while modified-cnd modified-body)
            'Void
            (append cnd-locals body-locals))]
    [(@set! var rhs)
     (match-define (typed modified-rhs rhs-type rhs-locals) (type-check-expression rhs env))
     (typed (@set! var modified-rhs)
            'Void
            rhs-locals)]
    [(@void)
     (typed (@void) 'Void empty)]
    [(@integer n) (typed (@integer n) 'Int empty)]
    [(@boolean b) (typed (@boolean b) 'Bool empty)]
    [(@let var rhs body)
     (match-define (typed modified-rhs rhs-type rhs-locals) (type-check-expression rhs env))
     (match-define (typed modified-body body-type body-locals)
       (type-check-expression body (dict-set env var rhs-type)))
     (typed (@let var modified-rhs modified-body)
            body-type
            (dict-set (append rhs-locals body-locals) var rhs-type))]
    [(@if cnd thn els)
     (match-define (typed modified-cnd cnd-type cnd-locals) (type-check-expression cnd env))
     (match-define (typed modified-thn thn-type thn-locals) (type-check-expression thn env))
     (match-define (typed modified-els els-type els-locals) (type-check-expression els env))
     (check-type-equal? cnd-type 'Bool)
     (check-type-equal? thn-type els-type)
     (typed (@if modified-cnd modified-thn modified-els)
            els-type
            (append cnd-locals thn-locals els-locals))]
    [(@primitive 'eq? (list e1 e2))
     (match-define (typed modified-e1 e1-type e1-locals) (type-check-expression e1 env))
     (match-define (typed modified-e2 e2-type e2-locals) (type-check-expression e2 env))
     (check-type-equal? e1-type e2-type)
     (typed (@primitive 'eq? (list modified-e1 modified-e2)) 'Bool (append e1-locals e2-locals))]
    [(@primitive op args)
     (match-define (typed modified-args arg-types arg-locals) (type-check-expressions args env))
     (match-define (function-type expected-types return-type) (dict-ref primitive-types op))
     (for ([actual-type arg-types] [expected-type expected-types])
       (check-type-equal? actual-type expected-type))
     (typed (@primitive op modified-args) return-type arg-locals)]))

;; type-check : program -> program

(define (type-check program)
  (match program
    [(@program info body)
     (match-define (typed modified-body body-type body-locals) (type-check-expression body empty))
     (@program (dict-set info 'locals-types body-locals)
               modified-body)]))
