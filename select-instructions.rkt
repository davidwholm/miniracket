#lang racket

;; the module implements the selection of instructions from a given
;; sequence of c-var statement

;; selects corresponding instructions for the c-var statements
(provide (contract-out [select-instructions (-> @program? @program?)]))

(require "ast.rkt"
         "location.rkt"
         (for-syntax syntax/parse))

(define-match-expander operand
  (syntax-parser
    [(_ pattern ...)
     #'(and (or (@variable _) (@integer _))
            (app select-operand pattern ...))]))

(define (select-operand operand)
  (match operand
    [(@integer n) (@immediate n)]
    [(@boolean b) (@immediate (if b 1 0))]
    [(@variable x) (@variable x)]))

(define (select-conditional conditional)
  (match-define (@if cmp (@goto thn) (@goto els)) conditional)
  (match cmp
    [(@primitive (comparator cc)
                 (list (operand op1)
                       (operand op2)))
     (list (@instruction 'cmpq (list op2 op1))
           (@jumpif cc thn)
           (@jump els))]))

(define-match-expander comparator
  (syntax-parser
    [(_ pattern ...)
     #'(and (or 'eq? '< '<= '> '>=)
            (app (lambda (cmp)
                   (dict-ref cmp->cc cmp))
                 pattern ...))]))

(define cmp->cc
  '((< . l)
    (<= . le)
    (> . g)
    (>= . ge)
    (eq? . e)))

(define (select-stmt stmt)
  (match-define (@assignment (location dst) value) stmt)
  (match value
    ;; x = not x
    [(@primitive 'not (list (location dst)))
     (list (@instruction 'xorq (list (@immediate 1) dst)))]
    ;; x = not y
    [(@primitive 'not (list (operand op)))
     (list (@instruction 'movq (list op dst))
           (@instruction 'xorq (list (@immediate 1) dst)))]
    ;; x = y | x = 23
    [(operand op)
     (list (@instruction 'movq (list op dst)))]
    ;; x = - x
    [(@primitive '- (list (location dst)))
     (list (@instruction 'negq (list dst)))]
    ;; x = - y
    [(@primitive '- (list (operand op)))
     (list (@instruction 'movq (list op dst)) (@instruction 'negq (list dst)))]
    ;; x = read()
    [(@primitive 'read empty)
     (list (@call 'read_int 0) (@instruction 'movq (list (@register 'rax) dst)))]
    ;; x = x + a | x = a + x
    [(@primitive '+ (or (list (location dst) (operand op))
                        (list (operand op) (location dst))))
     (list (@instruction 'addq (list op dst)))]
    ;; x = a + b
    [(@primitive '+ (list (operand op1) (operand op2)))
     (list (@instruction 'movq (list op1 dst)) (@instruction 'addq (list op2 dst)))]
    ;; x = x - a
    [(@primitive '- (list (location dst) (operand op)))
     (list (@instruction 'subq (list op dst)))]
    ;; x = a - b
    [(@primitive '- (list (operand op1) (operand op2)))
     (list (@instruction 'movq (list op1 dst)) (@instruction 'subq (list op2 dst)))]
    [(@primitive (comparator cc) (list (operand op1) (operand op2)))
     (list (@instruction 'cmpq (list op2 op1))
           (@instruction 'set (list cc (@byteregister 'al)))
           (@instruction 'movzbq (list (@byteregister 'al) dst)))]))

(define (select-tail tail)
  (match tail
    [(@if cnd thn els)
     (select-conditional tail)]
    [(@sequence stmt tail) (append (select-stmt stmt) (select-tail tail))]
    [(@return val)
     (define assign-val-to-rax (select-stmt (@assignment (@register 'rax) val)))
     (append assign-val-to-rax (list (@jump 'conclusion)))]))

(define (select-instructions program)
  (match program
    [(@program info blocks)
     (define blocks/selected-instructions (for/fold ([blocks/selected empty])
                                                    ([(label tail) (in-dict blocks)])
                                            (define tail/selected-instructions (flatten (select-tail tail)))
                                            (dict-set blocks/selected label tail/selected-instructions)))
     (@program info blocks/selected-instructions)]))

#;(module+ test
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
    (define @sequence-node
      (@sequence (@assignment (@variable 'x) (@primitive 'read empty)) (@return (@variable 'x))))
    (check-equal? (select-tail @sequence-node)
                  (list (@call 'read_int 0)
                        (@instruction 'movq (list (@register 'rax) (@variable 'x)))
                        (@instruction 'movq (list (@variable 'x) (@register 'rax)))
                        (@jump 'conclusion)))))
