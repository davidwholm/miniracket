#lang racket

;; the module implements some utilities for working with locations
;; (registers, variables) and computing reads and writes occuring in
;; instructions

(provide callee-saved-registers
         expand-byteregister
         (contract-out
          ;; computes the set of locations an instruction reads from
          [read-set (-> any/c
                        (set/c (or/c @variable? @register?)))]
          ;; computes the set of locations an instruction writes to
          [write-set (-> any/c
                         (set/c (or/c @variable? @register?)))]))

(require "ast.rkt")

(define (expand-byteregister bytereg)
  (match-define (@register name) bytereg)
  (match name
    [(or 'al 'ah) (@register 'rax)]))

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
    [(@instruction 'movq (list (and (or (@register _)
                                        (@variable _))
                                    read)
                               _))
     (set read)]
    [(or 
      (@instruction 'movzbq (list read _)))
     (set (expand-byteregister read))]
    [(@instruction 'cmpq (list (and (or (@register _)
                                        (@variable _))
                                    read-a)
                               (and (or (@register _)
                                        (@variable _))
                                    read-b)))
     (set read-a read-b)]
    [(@instruction 'cmpq (or (list (and (or (@register _)
                                            (@variable _))
                                        read)
                                   _)
                             (list _
                                   (and (or (@register _)
                                            (@variable _))
                                        read))))
     (set read)]
    [(@instruction 'negq (list (and (or (@register _)
                                        (@variable _))
                                    read)))
     (set read)]
    [(@instruction (or 'addq 'subq)
                   (list (and (or (@register _)
                                  (@variable _))
                              read-a)
                         (and (or (@register _)
                                  (@variable _))
                              read-b)))
     (set read-a read-b)]
    [(@instruction (or 'addq 'subq) (list _ (and (or (@register _)
                                                     (@variable _))
                                                 read)))
     (set read)]
    [(@call _ arity)
     (list->set (take argument-passing-registers arity))]
    [_
     (set)]))

;; compute the list of locations an instruction writes to

;; write-set : instruction -> (listof (or register variable))
(define (write-set instruction)
  (match instruction
    [(@instruction (or 'movzbq 'movq 'addq 'subq)
                   (list _ (and (or (@register _)
                                    (@variable _))
                                written)))
     (set written)]
    [(@instruction 'cmpq (list _ _))
     (set (@register 'rax))]
    [(@set! _ written)
     (set written)]
    [(@set _ reg)
     (set (expand-byteregister reg))]
    [(@instruction 'negq (list (and (or (@register _)
                                        (@variable _))
                                    written)))
     (set written)]
    [(@call _ _)
     (list->set caller-saved-registers)]
    [_
     (set)]))
