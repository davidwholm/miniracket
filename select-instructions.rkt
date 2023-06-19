#lang racket

;; the module implements the selection of instructions from a given
;; sequence of c-var statement

(provide (contract-out
          ;; selects corresponding instructions for the c-var statements
          [select-instructions (-> @program? @program?)]))

(require "ast.rkt"
         "basic-block.rkt"
         "location.rkt"
         (for-syntax syntax/parse))

(define operand?
  (disjoin @variable? @integer?))

(define-match-expander operand
  (syntax-parser
    [(_ pattern ...)
     #'(? operand? (app select-operand pattern ...))]))

(define (select-operand operand)
  (match operand
    [(@integer n) (@immediate n)]
    [(@boolean b) (@immediate (if b 1 0))]
    [(@variable x) (@variable x)]))

(define (select-conditional conditional)
  (match-define (@if cmp (@goto thn) (@goto els)) conditional)
  (match cmp
    [(operand op)
     (select-conditional (@if (@primitive 'eq? (list op (@integer 1)))
                              (@goto thn)
                              (@goto els)))]
    [(@primitive (comparator cc) (list (operand op1) (operand op2)))
     (list (@instruction 'cmpq (list op2 op1))
           (@jumpif cc thn)
           (@jump els))]))

(define (comparator? op)
  (member op '(eq? < <= > >=)))

(define-match-expander comparator
  (syntax-parser
    [(_ pattern ...)
     #'(? comparator? (app select-cc pattern ...))]))

(define cmp->cc
  '((< . l)
    (<= . le)
    (> . g)
    (>= . ge)
    (eq? . e)))

(define (select-cc comparator)
  (dict-ref cmp->cc comparator))

(define (select-stmt stmt)
  (match-define (@assignment (location dst) value) stmt)
  (match value
    [(@primitive 'not (list (== dst))) ; x = not x
     (list (@instruction 'xorq (list (@immediate 1) dst)))]
    [(@primitive 'not (list (operand op))) ; x = not y
     (list (@instruction 'movq (list op dst))
           (@instruction 'xorq (list (@immediate 1) dst)))]
    [(operand op) ; x = y | x = 23
     (list (@instruction 'movq (list op dst)))] 
    [(@primitive '- (list (== dst))) ; x = - x
     (list (@instruction 'negq (list dst)))]
    [(@primitive '- (list (operand op))) ; x = - y
     (list (@instruction 'movq (list op dst))
           (@instruction 'negq (list dst)))]
    [(@primitive 'read empty) ; x = read()
     (list (@call 'read_int 0)
           (@instruction 'movq (list (@register 'rax) dst)))]
    [(@primitive '+ (or (list (== dst) (operand op)) ; x = x + a | x = a + x
                        (list (operand op) (== dst))))
     (list (@instruction 'addq (list op dst)))]
    [(@primitive '+ (list (operand op1) (operand op2))) ; x = a + b
     (list (@instruction 'movq (list op1 dst))
           (@instruction 'addq (list op2 dst)))]
    [(@primitive '- (list (== dst) (operand op))) ; x = x - a
     (list (@instruction 'subq (list op dst)))]
    [(@primitive '- (list (operand op1) (operand op2))) ; x = a - b
     (list (@instruction 'movq (list op1 dst))
           (@instruction 'subq (list op2 dst)))]
    [(@primitive (comparator cc) (list (operand op1) (operand op2))) ;; x = a < b
     (list (@instruction 'cmpq (list op2 op1))
           (@set cc (@register 'al))
           (@instruction 'movzbq (list (@register 'al) dst)))]))

(define (select-tail tail conclusion-label)
  (match tail
    [(? @if?)
     (select-conditional tail)]
    [(@sequence stmt tail)
     (define stmt/selected (select-stmt stmt))
     (define tail/selected (select-tail tail conclusion-label))
     (append stmt/selected tail/selected)]
    [(@return val)
     (define assign-to-rax (select-stmt (@assignment (@register 'rax) val)))
     (define jump-to-conclusion (list (@jump conclusion-label)))
     (append assign-to-rax jump-to-conclusion)]
    [non-processable non-processable]))

(define (select-instructions-in-blocks blocks conclusion-label)
  (for/fold ([blocks/selected empty])
            ([(label block) (in-dict blocks)])
    (match block
      [(basic-block info tail)
       (define tail/selected-instructions (select-tail tail conclusion-label))
       (dict-set blocks/selected label (basic-block info
                                                    tail/selected-instructions))])))

(define (select-instructions program)
  (match program
    [(@program info blocks)
     (define conclusion-label (dict-ref info 'conclusion))
     (define blocks^ (select-instructions-in-blocks blocks conclusion-label))
     (@program info blocks^)]))
