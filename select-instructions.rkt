#lang racket

;; the module implements the selection of instructions from a given
;; sequence of c-var statement

(provide (contract-out
          ;; selects corresponding instructions for the c-var statements
          [select-instructions (-> @program? @program?)]))

(require "ast.rkt"
         (for-syntax syntax/parse))

(define (select-operand operand)
  (match operand
    [(@integer n)
     (@immediate n)]
    [(@variable x)
     (@variable x)]))

(define-match-expander location
  (syntax-parser
    [(_ pattern ...)
     #'(and (or (@register _)
                (@variable _))
            pattern ...)]))

(define-match-expander operand
  (syntax-parser
    [(_ pattern ...)
     #'(and (or (@variable _)
                (@integer _))
            pattern ...)]))

(define (select-stmt stmt)
  (match stmt
    ;; x = y | x = 23
    [(@assignment (location dst)
                  (operand op))
     (define src (select-operand op))
     (list (@instruction 'movq (list src dst)))]
    ;; x = read()
    [(@assignment (location dst)
                  (@primitive 'read empty))
     (list (@call 'read_int 0)
           (@instruction 'movq (list (@register 'rax) dst)))]
    ;; x = x + a | x = a + x
    [(@assignment (location dst)
                  (@primitive '+ (or (list dst op)
                                     (list op dst))))
     (define op^ (select-operand op))
     (list (@instruction 'addq (list op^ dst)))]
    ;; x = a + b
    [(@assignment (location dst)
                  (@primitive '+ (list op1 op2)))
     (define op1^ (select-operand op1))
     (define op2^ (select-operand op2))
     (list (@instruction 'movq (list op1^ dst))
           (@instruction 'addq (list op2^ dst)))]
    ;; x = x - a
    [(@assignment (location dst)
                  (@primitive '- (list dst op)))
     (define op^ (select-operand op))
     (list (@instruction 'subq (list op^ dst)))]
    ;; x = a - b
    [(@assignment (location dst)
                  (@primitive '- (list op1 op2)))
     (define op1^ (select-operand op1))
     (define op2^ (select-operand op2))
     (list (@instruction 'movq (list op1^ dst))
           (@instruction 'subq (list op2^ dst)))]))

(define (select-tail tail)
  (match tail
    [(@sequence stmt tail)
     (append (select-stmt stmt)
             (select-tail tail))]
    [(@return val)
     (define assign-val-to-rax (select-stmt
                                (@assignment (@register 'rax)
                                             val)))
     (append assign-val-to-rax (list (@jump 'conclusion)))]))

(define (select-instructions program)
  (match program
    [(@program info body)
     (@program info (flatten (select-tail body)))]))

(module+ test
  (require rackunit)

  (test-case "Selecting instructions for a simple @return of a @variable node generates a move into rax followed by a jump to the conclusion"
    (define @return-node (@return (@variable 'x)))
    (check-equal? (select-tail @return-node)
                  (list (@instruction 'movq (list (@variable 'x) (@register 'rax)))
                        (@jump 'conclusion))))

  (test-case "Selecting instructions for a simple @return of a @integer node generates a move into rax followed by a jump to the conclusion"
    (define @return-node (@return (@integer 23)))
    (check-equal? (select-tail @return-node)
                  (list (@instruction 'movq (list (@immediate 23) (@register 'rax)))
                        (@jump 'conclusion))))

  (test-case "Selecting instructions for a @sequence of assigning a @primitive read call to a @variable node and then returning it generates a @call, a move into the @variable, a move from the @variable into rax, followed by a jump to the conclusion"
    (define @sequence-node (@sequence (@assignment (@variable 'x)
                                                   (@primitive 'read empty))
                                      (@return (@variable 'x))))
    (check-equal? (select-tail @sequence-node)
                  (list (@call 'read_int 0)
                        (@instruction 'movq (list (@register 'rax) (@variable 'x)))
                        (@instruction 'movq (list (@variable 'x) (@register 'rax)))
                        (@jump 'conclusion)))))
