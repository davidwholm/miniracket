#lang racket

;; the module implements any instructions that are invalid and need
;; patching before being valid X86

(provide ;; patches all invalid instructions in the program; that
         ;; means at most one memory reference in an instruction, and
         ;; immediates with a value of at most 2^16 when in the same
         ;; instruction as a memory reference
         (contract-out [patch-instructions (-> @program? @program?)]))

(require "ast.rkt")


(define immediate-limit (expt 2 16))

(define (immediate-too-large? n)
  (> n immediate-limit))

;; patch-instruction : instruction -> (listof instruction)
(define (patch-instruction instruction)
  (match instruction
    [(or (@instruction op (list (and op1 (@dereference _ _))
                                (and op2 (@dereference _ _))))
         (@instruction op
                       (list (and op1 (@immediate (? immediate-too-large?)))
                             (and op2 (@dereference _ _)))))
     (list (@instruction 'movq (list op1 (@register 'rax)))
           (@instruction op (list (@register 'rax) op2)))]
    [ok-instruction (list ok-instruction)]))

(define (patch-instructions program)
  (match program
    [(@program info body) (@program info (flatten (map patch-instruction body)))]))
