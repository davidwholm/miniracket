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

;; collect-atoms/temporaries : (list expression) -> (values (list atom) (dict symbol complex))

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

;; simple? : expression -> boolean

;; determine whether the given expression is already simplified

(define simple?
  (disjoin @integer? @variable? @boolean? @void?))

;; simplify : expression -> (values atom (dict symbol complex))

;; simplify an expression into an atomic expression, generating
;; necessary temporary variables mapped to any corresponding complex
;; expression

(define (simplify expr)
  (match expr
    [(? simple?) (values expr empty)]
    [(@get! var)
     (define tmp (gensym 'tmp))
     (values (@variable tmp) (dict-set empty tmp (@variable var)))]
    [(@set! var rhs)
     (define tmp (gensym 'tmp))
     (values (@variable tmp) (dict-set empty tmp (@set! var (remove-complex rhs))))]
    [(@while cnd body)
     (define tmp (gensym 'tmp))
     (values (@variable tmp) (dict-set empty tmp (@while (remove-complex cnd)
                                                         (remove-complex body))))]
    [(@begin es)
     (define tmp (gensym 'tmp))
     (values (@variable tmp) (dict-set empty tmp (@begin (map remove-complex es))))]
    [(@primitive op args)
     (define tmp (gensym 'tmp))
     (define-values (simplified-args temporaries) (collect-atoms/temporaries args))
     (values (@variable tmp) (dict-set temporaries tmp (@primitive op simplified-args)))]
    [(@if cnd thn els)
     (define tmp (gensym 'tmp))
     (values (@variable tmp)
             (dict-set empty tmp (@if (remove-complex cnd)
                                      (remove-complex thn)
                                      (remove-complex els))))]
    [(@let var rhs body)
     (define tmp (gensym 'tmp))
     (values (@variable tmp)
             (dict-set empty tmp (@let var
                                       (remove-complex rhs)
                                       (remove-complex body))))]))

;; remove-complex-operands* : expression -> expression

;; take an expression and return it with any complex operands removed

(define (remove-complex expr)
  (match expr
    [(? simple? simple)
     simple]
    [(@get! var)
     (@get! var)]
    [(@set! var rhs)
     (@set! var (remove-complex rhs))]
    [(@if cnd thn els)
     (@if (remove-complex cnd)
          (remove-complex thn)
          (remove-complex els))]
    [(@begin es)
     (@begin (map remove-complex es))]
    [(@while cnd body)
     (@while (remove-complex cnd)
             (remove-complex body))]
    [(@let var rhs body)
     (@let var
           (remove-complex rhs)
           (remove-complex body))]
    [(@primitive op args)
     (define-values (simplified-args temporaries) (collect-atoms/temporaries args))
     (for/fold ([expr/lifted-temporaries (@primitive op simplified-args)])
               ([(temporary complex) (in-dict temporaries)])
       (@let temporary complex expr/lifted-temporaries))]))

(define (remove-complex-operands program)
  (match program
    [(@program info body)     
     (@program info
               (remove-complex body))]))
