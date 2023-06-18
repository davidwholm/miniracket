#lang racket

;; the module implements the removal of complex operands in l-var
;; programs

;; this results in a l-var program in monadic normal form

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
  (disjoin @integer? @variable? @boolean?))

;; simplify : expression -> (values atom (dict symbol complex))

;; simplify an expression into an atomic expression, generating
;; necessary temporary variables mapped to any corresponding complex
;; expression

(define (simplify expr)
  (match expr
    [(? simple?) (values expr empty)]
    [(@primitive op args)
     (define tmp (gensym 'tmp))
     (define-values (simplified-args temporaries) (collect-atoms/temporaries args))
     (define complex (@primitive op simplified-args))
     (values (@variable tmp) (dict-set temporaries tmp complex))]
    [(@if cnd thn els)
     (define tmp (gensym 'tmp))
     (define simplified-cnd (remove-complex-operands* cnd))
     (define simplified-thn (remove-complex-operands* thn))
     (define simplified-els (remove-complex-operands* els))
     (define complex (@if simplified-cnd simplified-thn simplified-els))
     (values (@variable tmp) (dict-set empty tmp complex))]
    [(@let var rhs body)
     (define tmp (gensym 'tmp))
     (define simplified-rhs (remove-complex-operands* rhs))
     (define simplified-body (remove-complex-operands* body))
     (define complex (@let var simplified-rhs simplified-body))
     (values (@variable tmp) (dict-set empty tmp complex))]))

;; remove-complex-operands* : expression -> expression

;; take an expression and return it with any complex operands removed

(define (remove-complex-operands* expr)
  (match expr
    [(? simple?) expr]
    [(@if cnd thn els)
     (define simplified-cnd (remove-complex-operands* cnd))
     (define simplified-thn (remove-complex-operands* thn))
     (define simplified-els (remove-complex-operands* els))
     (@if simplified-cnd simplified-thn simplified-els)]
    [(@let var rhs body)
     (define simplified-rhs (remove-complex-operands* rhs))
     (define simplified-body (remove-complex-operands* body))
     (@let var simplified-rhs simplified-body)]
    [(@primitive op args)
     (define-values (simplified-args temporaries) (collect-atoms/temporaries args))
     (define simplified (@primitive op simplified-args))
     (for/fold ([expr/lifted-temporaries simplified])
               ([(temporary complex) (in-dict temporaries)])
       (@let temporary complex expr/lifted-temporaries))]))

(define (remove-complex-operands program)
  (match program
    [(@program info body) (@program info (remove-complex-operands* body))]))
