#lang racket

;; the module implements some utilities for working with locations
;; (registers, variables) and computing reads and writes occuring in
;; instructions

(provide location
         expanded-byteregister
         callee-saved-registers
         (contract-out
          ;; computes the set of locations an instruction reads from
          [read-set (-> (or/c @jump?
                              @jumpif?
                              @instruction?
                              @set?
                              @call?)
                        (set/c (or/c @variable? @register?)))]
          ;; computes the set of locations an instruction writes to
          [write-set (-> (or/c @jump?
                               @jumpif?
                               @instruction?
                               @set?
                               @call?)
                         (set/c (or/c @variable? @register?)))]))

(require "ast.rkt"
         (for-syntax syntax/parse))

(define location?
  (disjoin @register? @variable?))

(define-match-expander location
  (syntax-parser
    [(_ pattern ...) #'(? location? pattern ...)]))

(define (expand-byteregister bytereg)
  (match-define (@register name) bytereg)
  (match name
    [(or 'al 'ah) (@register 'rax)]))

(define-match-expander expanded-byteregister
  (syntax-parser
    [(_ pattern ...)
     #'(? @register? (app expand-byteregister pattern ...))]))

;; list of callee saved registers, that is, registers that the callee
;; has the responsibility of stashing away if being used

;; callee-saved-registers : (listof register)
(define callee-saved-registers
  (for/list ([register '(rsp rbp rbx r12 r13 r14 r15)])
    (@register register)))

;; list of caller saved registers, that is, registers that the caller
;; has to stash away if being used

;; caller-saved-registers : (listof register)
(define caller-saved-registers
  (for/list ([register '(rax rcx rdx rsi rdi r8 r9 r10 r11)])
    (@register register)))

;; list of argument passing registers, that is, registers used at call
;; sites to put arguments in

;; argument-passing-registers : (listof register)
(define argument-passing-registers
  (for/list ([register '(rdi rsi rdx rcx r8 r9)])
    (@register register)))

;; compute the list of locations an instruction reads from

;; read-set : instruction -> (listof (or variable register))

(define (read-set instruction)
  (match instruction
    [(or (@instruction 'movq (list (location read) _))
         (@instruction 'movzbq (list (expanded-byteregister read) _)))
     (set read)]
    [(@instruction 'cmpq (list (location read-a)
                               (location read-b)))
     (set read-a read-b)]
    [(@instruction 'cmpq (or (list (location read)
                                   _)
                             (list _
                                   (location read))))
     (set read)]
    [(@instruction 'negq (list (location read)))
     (set read)]
    [(@instruction (or 'addq 'subq)
                   (list (location read-a)
                         (location read-b)))
     (set read-a read-b)]
    [(@instruction (or 'addq 'subq) (list _ (location read)))
     (set read)]
    [(@call label arity)
     (list->set (take argument-passing-registers arity))]
    [instruction/no-reads
     (set)]))

;; compute the list of locations an instruction writes to

;; write-set : instruction -> (listof (or register variable))
(define (write-set instruction)
  (match instruction
    [(@instruction (or 'movzbq 'movq 'addq 'subq) (list _ (location written)))
     (set written)]
    [(@instruction 'cmpq (list _ _))
     (set (@register 'rax))]
    [(@set cc byteregister)
     (set (expand-byteregister byteregister))]
    [(@instruction 'negq (list (location written)))
     (set written)]
    [(@call label arity)
     (list->set caller-saved-registers)]
    [instruction/no-writes
     (set)]))
