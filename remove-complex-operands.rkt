#lang racket

;; the module implements the removal of complex operands in l-var
;; programs

;; this results in a l-var program in monadic normal form

;; arguments in @primitive nodes that are complex (not @integer or
;; @variable nodes) are lifted into the right-hand side of a @let node
;; assigned to temporary variables


(provide (contract-out
          ;; removes all complex operands and replaces them with
          ;; temporary variables in the body of the program
          [remove-complex-operands (-> @program? @program?)]))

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

;; simplify : expression -> (values atom (dict symbol complex))

;; simplify an expression into an atomic expression, generating
;; necessary temporary variables mapped to any corresponding complex
;; expression

(define (simplify expr)
  (match expr
    [(or (@integer _) (@variable _) (@boolean _)) (values expr empty)]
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
    [(or (@integer _) (@variable _) (@boolean _)) expr]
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
     (for/fold ([expr/lifted-temporaries (@primitive op simplified-args)])
               ([(temporary complex) (in-dict temporaries)])
       (@let temporary complex expr/lifted-temporaries))]))

(define (remove-complex-operands program)
  (match program
    [(@program info body) (@program info (remove-complex-operands* body))]))

(module+ test
  (require rackunit)

  (test-case "Removing complex operands in an @integer node is the identity function"
    (check-equal? (remove-complex-operands* (@integer 10)) (@integer 10)))
  (test-case "Removing complex operands in a @variable node is the identity function"
    (check-equal? (remove-complex-operands* (@variable 'x)) (@variable 'x)))
  (test-case "Removing complex operands in a @let node with no complex operands in any interior node is the identity function"
    (define @let-node (@let 'x (@integer 10) (@primitive '+ (list (@variable 'x) (@integer 10)))))

    (check-equal? (remove-complex-operands* @let-node) @let-node))
  (test-case "Removing complex operands in a @primitive node with no complex operands is the identity function"
    (define @primitive-node (@primitive '+ (list (@integer 10) (@variable 'x))))
    (check-equal? (remove-complex-operands* @primitive-node) @primitive-node))
  (test-case "Removing complex operands in a @primitive node with a @let node as an operand generates an additional @let with a temporary variable"
    (define @primitive-node
      (@primitive '+ (list (@let 'x (@integer 10) (@variable 'x)) (@integer 10))))
    (check-match (remove-complex-operands* @primitive-node)
                 (@let tmp
                       (@let 'x (@integer 10) (@variable 'x))
                       (@primitive '+ (list (@variable tmp) (@integer 10)))))))
