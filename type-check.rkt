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
  `((+ . ,(function-type '(Int Int) 'Int)) (- . ,(function-type '(Int Int) 'Int))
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
    (error 'type-check (format "expected type ~a but got ~a" expected actual))))

;; collect-modified/types : (listof expr) -> env -> (values (listof expr) (listof symbol))

;; iterate over the list of expressions and collect the modified
;; expressions and corresponding types

(define (collect-modified/types exprs env)
  (for/fold ([m empty] [t empty] #:result (values (reverse m) (reverse t))) ([expr exprs])
    (match-define (typed modified type locals) ((type-check-expr env) expr))
    (values (cons modified m) (cons type t))))

;; type-check-expr : env -> expr -> typed

;; type check an expression in the context of an environment, and
;; return a typed structure that contains the possibly modified
;; expression, its type and any types of local variables if present

(define ((type-check-expr env) expr)
  (match expr
    [(@variable x)
     (define type (dict-ref env x #f))
     (if type
         (typed (@variable x) type empty)
         (error 'type-check
                (format "the variable '~a' is unbound in the current typing environment" x)))]
    [(@integer n) (typed (@integer n) 'Int empty)]
    [(@boolean b) (typed (@boolean b) 'Bool empty)]
    [(@let var rhs body)
     (match-define (typed modified-rhs rhs-type rhs-locals) ((type-check-expr env) rhs))
     (match-define (typed modified-body body-type body-locals)
       ((type-check-expr (dict-set env var rhs-type)) body))
     (typed (@let var modified-rhs modified-body)
            body-type
            (dict-set (append rhs-locals body-locals) var rhs-type))]
    [(@if cnd thn els)
     (match-define (typed modified-cnd cnd-type cnd-locals) ((type-check-expr env) cnd))
     (match-define (typed modified-thn thn-type thn-locals) ((type-check-expr env) thn))
     (match-define (typed modified-els els-type els-locals) ((type-check-expr env) els))
     (check-type-equal? cnd-type 'Bool)
     (check-type-equal? thn-type els-type)
     (typed (@if modified-cnd modified-thn modified-els)
            els-type
            (append cnd-locals thn-locals els-locals))]
    [(@primitive 'eq? (list e1 e2))
     (match-define (typed modified-e1 e1-type e1-locals) ((type-check-expr env) e1))
     (match-define (typed modified-e2 e2-type e2-locals) ((type-check-expr env) e2))
     (check-type-equal? e1-type e2-type)
     (typed (@primitive 'eq? (list modified-e1 modified-e2)) 'Bool (append e1-locals e2-locals))]
    [(@primitive op args)
     (define-values (modified-args arg-types) (collect-modified/types args env))
     (match-define (function-type expected-types return-type) (dict-ref primitive-types op))
     (for ([actual-type arg-types] [expected-type expected-types])
       (check-type-equal? actual-type expected-type))
     (typed (@primitive op modified-args) return-type empty)]))

;; type-check : program -> program

(define (type-check program)
  (match program
    [(@program info body)
     (match-define (typed modified-body body-type body-locals) ((type-check-expr empty) body))
     (@program (dict-set info 'locals-types body-locals) modified-body)]))

(module+ test
  (require rackunit)

  (test-case "Type checking a @variable without binding raises an error"
    (check-exn exn:fail? (lambda () ((type-check-expr empty) (@variable 'x)))))

  (test-case "Type checking a @variable with binding results in itself and its type"
    (check-match ((type-check-expr (dict-set empty 'x 'Int)) (@variable 'x))
                 (typed (@variable 'x) 'Int (== empty))))

  (test-case "Type checking a @primitive addition with integer operands returns itself with the 'Int type"
    (define @primitive-node (@primitive '+ (list (@integer 23) (@integer 10))))
    (check-match ((type-check-expr empty) @primitive-node) (typed @primitive-node 'Int (== empty))))

  (test-case "Type checking a @let binding the variable 'x to an integer and a primitive addition as its body returns itself with the 'Int type"
    (define @primitive-node (@primitive '+ (list (@variable 'x) (@integer 10))))
    (define @let-node (@let 'x (@integer 23) @primitive-node))
    (check-match ((type-check-expr empty) @let-node) (typed @let-node 'Int '((x . Int))))))
