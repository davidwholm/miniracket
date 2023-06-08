#lang racket

;; the module implements the flattening of the l-var abstract syntax
;; tree into a linear sequence of c-var statements

(provide (contract-out
          ;; flattens the body of program into a sequence of c-var statements
          [explicate-control (-> @program? @program?)]))

(require "ast.rkt")

(define (explicate-assign var rhs cont)
  (match rhs
    [(or (@variable _)
         (@integer _)
         (@primitive _ _))
     (define assign (@assignment (@variable var) rhs))
     (@sequence assign cont)]
    [(@let var^ rhs^ body^)
     (define cont^ (explicate-assign var body^ cont))
     (explicate-assign var^ rhs^ cont^)]))

(define (explicate-tail expr)
  (match expr
    [(or (@variable _)
         (@integer _)
         (@primitive _ _))
     (@return expr)]
    [(@let var rhs body)
     (define cont (explicate-tail body))
     (explicate-assign var rhs cont)]))

(define (explicate-control program)
  (match program
    ((@program info body)
     (@program info (explicate-tail body)))))

(module+ test
  (require rackunit)

  (test-case "Explicating control of an @integer node in tail position returns it"
             (check-equal? (explicate-tail (@integer 10))
                           (@return (@integer 10))))

  (test-case "Explicating control of a @variable node in tail position returns it"
             (check-equal? (explicate-tail (@variable 'x))
                           (@return (@variable 'x))))

  (test-case "Explicating control of a @primitive node in tail position returns it"
             (define @primitive-node (@primitive '+ (list (@integer 10)
                                                          (@variable 'x))))
             (check-equal? (explicate-tail @primitive-node)
                           (@return @primitive-node)))

  (test-case "Explicating control of an @integer node in assignment position assigns it"
             (check-equal? (explicate-assign 'x (@integer 10) (@return (@variable 'x)))
                           (@sequence (@assignment (@variable 'x) (@integer 10))
                                      (@return (@variable 'x)))))

  (test-case "Explicating control of a @variable node in assignment position assigns it"
             (check-equal? (explicate-assign 'x (@variable 'y) (@return (@variable 'x)))
                           (@sequence (@assignment (@variable 'x) (@variable 'y))
                                      (@return (@variable 'x)))))

  (test-case "Explicating control of a @primitive node in assignment position assigns it"
             (define @primitive-node (@primitive '+ (list (@integer 10)
                                                          (@integer 20))))
             (check-equal? (explicate-assign 'x @primitive-node (@return (@variable 'x)))
                           (@sequence (@assignment (@variable 'x)
                                                   @primitive-node)
                                      (@return (@variable 'x))))))
