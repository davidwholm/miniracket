#lang racket

;; the module implements the selection of instructions from a given
;; sequence of c-var statement

(provide (contract-out
          ;; selects corresponding instructions for the c-var statements
          [select-instructions (-> @program? @program?)]))

(require "ast.rkt"
         "basic-block.rkt")

(define (select-operand operand)
  (match operand
    [(@void) (@immediate 0)]
    [(@integer n) (@immediate n)]
    [(@boolean b) (@immediate (if b 1 0))]
    [(@variable x) (@variable x)]))

(define (select-conditional conditional)
  (match-define (@if cmp (@goto thn) (@goto els)) conditional)
  (match cmp
    [(or (@integer _)
         (@boolean _)
         (@variable _))
     (select-conditional (@if (@primitive 'eq? (list cmp (@integer 1)))
                              (@goto thn)
                              (@goto els)))]
    [(@primitive cc (list op1 op2))
     (list (@instruction 'cmpq (list (select-operand op2) (select-operand op1)))
           (@jumpif (select-cc cc) thn)
           (@jump els))]))

(define cmp->cc
  '((< . l)
    (<= . le)
    (> . g)
    (>= . ge)
    (eq? . e)))

(define (select-cc comparator)
  (dict-ref cmp->cc comparator))

(define (select-assign dst value)
  (match value
    [(@primitive 'not (list (== dst))) ; x = not x
     (list (@instruction 'xorq (list (@immediate 1) dst)))]
    [(@primitive 'not (list op)) ; x = not y
     (list (@instruction 'movq (list (select-operand op) dst))
           (@instruction 'xorq (list (@immediate 1) dst)))]
    [(and op (or (@integer _)
                 (@variable _)
                 (@boolean _)
                 (@void))) ; x = y | x = 23
     (list (@instruction 'movq (list (select-operand op) dst)))] 
    [(@primitive '- (list (== dst))) ; x = - x
     (list (@instruction 'negq (list dst)))]
    [(@primitive '- (list op)) ; x = - y
     (list (@instruction 'movq (list (select-operand op) dst))
           (@instruction 'negq (list dst)))]
    [(@primitive 'read _) ; x = read()
     (list (@call 'read_int 0)
           (@instruction 'movq (list (@register 'rax) dst)))]
    [(@primitive '+ (or (list (== dst) op) ; x = x + a | x = a + x
                        (list op (== dst))))
     (list (@instruction 'addq (list (select-operand op) dst)))]
    [(@primitive '+ (list op1 op2)) ; x = a + b
     (list (@instruction 'movq (list (select-operand op1) dst))
           (@instruction 'addq (list (select-operand op2) dst)))]
    [(@primitive '- (list (== dst) op)) ; x = x - a
     (list (@instruction 'subq (list (select-operand op) dst)))]
    [(@primitive '- (list op1 op2)) ; x = a - b
     (list (@instruction 'movq (list (select-operand op1) dst))
           (@instruction 'subq (list (select-operand op2) dst)))]
    [(@primitive cc (list op1 op2)) ;; x = a < b
     (list (@instruction 'cmpq (list (select-operand op2) (select-operand op1)))
           (@set (select-cc cc) (@register 'al))
           (@instruction 'movzbq (list (@register 'al) dst)))]))

(define (select-stmt stmt)
  (match stmt
    [(@assignment dst value)
     (select-assign dst value)]
    [(@primitive 'read _)
     (list (@call 'read_int 0))]))

(define (select-tail tail conclusion-label)
  (match tail
    [(@if _ _ _)
     (select-conditional tail)]
    [(@sequence stmt tail)
     (append (select-stmt stmt)
             (select-tail tail conclusion-label))]
    [(@return val)
     (append (select-stmt (@assignment (@register 'rax) val))
             (list (@jump conclusion-label)))]
    [(@goto label)
     (list (@jump label))]
    [(== empty) empty]))

(define (select-instructions-in-blocks blocks conclusion-label)
  (for/fold ([blocks/selected empty])
            ([(label block) (in-dict blocks)])
    (match block
      [(basic-block info tail)
       (dict-set blocks/selected
                 label
                 (basic-block info (select-tail tail conclusion-label)))])))

(define (select-instructions program)
  (match program
    [(@program info blocks)
     (@program info (select-instructions-in-blocks blocks
                                                   (dict-ref info 'conclusion)))]))
