#lang racket

;; the module implements the removal of complex operands in l programs

;; this results in a l-program in monadic normal form

;; arguments in @primitive nodes that are complex (not @integer or
;; @variable nodes) are lifted into the right-hand side of a @let node
;; assigned to temporary variables

(provide ;; removes all complex operands and replaces them with
         ;; temporary variables in the body of the program
         (contract-out [remove-complex-operands (-> @program? @program?)]))

(require "ast.rkt")

;; iterate a list of expressions and collect the corresponding atomic
;; expressions and any generated temporary variables with their
;; accompanying complex expression

(define (collect-atoms/temporaries exprs)
  (for/fold ([atoms empty]
             [temporaries empty]
             #:result (values (reverse atoms) (reverse temporaries)))
            ([expr (in-list exprs)])
    (define-values (atom^ temporaries^) (simplify expr))
    (values (cons atom^ atoms) (append temporaries^ temporaries))))

;; simplify an expression into an atomic expression, generating
;; necessary temporary variables mapped to any corresponding complex
;; expression

(define (simplify expr)
  (match expr
    [(and (or (@integer _)
              (@variable _)
              (@boolean _)
              (@void))
          simple)
     (values simple empty)]
    [(@get! var)
     (define tmp (gensym 'tmp))
     (values (@variable tmp) (dict-set empty tmp (@variable var)))]
    [(@set! var rhs)
     (define tmp (gensym 'tmp))
     (values (@variable tmp) (dict-set empty tmp (@set! var (remove-complex-operands* rhs))))]
    [(@while cnd body)
     (define tmp (gensym 'tmp))
     (values (@variable tmp) (dict-set empty tmp (@while (remove-complex-operands* cnd)
                                                         (remove-complex-operands* body))))]
    [(@begin effs body)
     (define tmp (gensym 'tmp))
     (values (@variable tmp) (dict-set empty tmp (@begin (map remove-complex-operands* effs)
                                                         (remove-complex-operands* body))))]
    [(@primitive op args)
     (define tmp (gensym 'tmp))
     (define-values (simplified-args temporaries) (collect-atoms/temporaries args))
     (values (@variable tmp) (dict-set temporaries tmp (@primitive op simplified-args)))]
    [(@if cnd thn els)
     (define tmp (gensym 'tmp))
     (values (@variable tmp)
             (dict-set empty tmp (@if (remove-complex-operands* cnd)
                                      (remove-complex-operands* thn)
                                      (remove-complex-operands* els))))]
    [(@let var rhs body)
     (define tmp (gensym 'tmp))
     (values (@variable tmp)
             (dict-set empty tmp (@let var
                                       (remove-complex-operands* rhs)
                                       (remove-complex-operands* body))))]))

;; take an expression and return it with any complex operands removed

(define (remove-complex-operands* expr)
  (match expr
    [(and (or (@integer _)
              (@variable _)
              (@boolean _)
              (@void))
          simple)
     simple]
    [(@get! var)
     (@get! var)]
    [(@set! var rhs)
     (@set! var (remove-complex-operands* rhs))]
    [(@if cnd thn els)
     (@if (remove-complex-operands* cnd)
          (remove-complex-operands* thn)
          (remove-complex-operands* els))]
    [(@begin effs body)
     (@begin (map remove-complex-operands* effs) (remove-complex-operands* body))]
    [(@while cnd body)
     (@while (remove-complex-operands* cnd)
             (remove-complex-operands* body))]
    [(@let var rhs body)
     (@let var
           (remove-complex-operands* rhs)
           (remove-complex-operands* body))]
    [(@primitive op args)
     (define-values (simplified-args temporaries) (collect-atoms/temporaries args))
     (for/fold ([expr/lifted-temporaries (@primitive op simplified-args)])
               ([(temporary complex) (in-dict temporaries)])
       (@let temporary complex expr/lifted-temporaries))]))

(define (remove-complex-operands program)
  (match program
    [(@program info body)     
     (@program info (remove-complex-operands* body))]))
