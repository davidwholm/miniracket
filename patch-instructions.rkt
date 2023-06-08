#lang racket

;; the module implements any instructions that are invalid and need
;; patching before being valid X86

(provide (contract-out
          ;; patches all invalid instructions in the program; that
          ;; means at most one memory reference in an instruction, and
          ;; immediates with a value of at most 2^16 when in the same
          ;; instruction as a memory reference
          [patch-instructions (-> @program? @program?)]))

(require "ast.rkt")

;; patch-instruction : instruction -> (listof instruction)
(define (patch-instruction instruction)
  (match instruction
    [(or (@instruction op (list (and op1 (@dereference _ _))
                                (and op2 (@dereference _ _))))
         (@instruction op (list (and op1 (@immediate (? (lambda (n)
                                                          (> n (expt 2 16))))))
                                (and op2 (@dereference _ _)))))
     (list (@instruction 'movq (list op1 (@register 'rax)))
           (@instruction op (list (@register 'rax) op2)))]
    [ok-instruction (list ok-instruction)]))

(define (patch-instructions program)
  (match program
    [(@program info body)
     (@program info (flatten (map patch-instruction body)))]))
